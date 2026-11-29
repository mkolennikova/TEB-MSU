import os
import glob
import numpy as np
from pathlib import Path
from tqdm import tqdm
import matplotlib.pyplot as plt
import matplotlib.dates as mdates
import pandas as pd
import f90nml


def shortwave_parts(total, centres, lat, lon):
    """Split global horizontal irradiance using Erbs et al. (1982).

    `total` gives interval-mean irradiance in W/m², one value per UTC
    midpoint in the datetime array `centres`. `lat` and `lon` are in degrees
    north and east. Return two NumPy arrays in W/m², first the direct beam
    projected onto a horizontal surface, then the diffuse component.
    Solar geometry is evaluated at the interval midpoint. The low-sun
    rule assigns all positive irradiance to the diffuse term when the
    horizontal extraterrestrial reference does not exceed 50 W/m².
    """
    total = np.maximum(np.asarray(total, dtype=float), 0.0)
    times = pd.DatetimeIndex(centres)
    day = times.dayofyear.to_numpy(dtype=float)
    solar_hour = times.hour.to_numpy() + times.minute.to_numpy() / 60.0 + lon / 15.0
    hour_angle = np.radians(15.0 * (solar_hour - 12.0))
    declination = np.radians(23.45) * np.sin(2 * np.pi * (284.0 + day) / 365.0)
    latitude = np.radians(float(lat))
    cos_zenith = (np.sin(latitude) * np.sin(declination)
                  + np.cos(latitude) * np.cos(declination) * np.cos(hour_angle))
    normal_irradiance = 1361.0 * (1.0 + 0.033 * np.cos(2 * np.pi * day / 365.0))
    extraterrestrial = normal_irradiance * np.maximum(cos_zenith, 0.0)

    # At a low sun or in twilight the clearness index is unreliable. Assign
    # all observed shortwave to diffuse radiation when the reference is ≤50 W/m².
    clearness = np.where(extraterrestrial > 50.0, total / np.maximum(extraterrestrial, 1.0), 0.0)
    fraction = np.ones_like(clearness)
    low = clearness <= 0.22
    mid = (clearness > 0.22) & (clearness <= 0.80)
    fraction[low] = 1.0 - 0.09 * clearness[low]
    k = clearness[mid]
    fraction[mid] = 0.9511 - 0.1604 * k + 4.388 * k**2 - 16.638 * k**3 + 12.336 * k**4
    fraction[clearness > 0.80] = 0.165
    diffuse = np.clip(total * fraction, 0.0, total)
    return total - diffuse, diffuse


def to_forcing_nodes(instantaneous, interval_means, start, end, *, step,
                     interval_label, index_name=None):
    """Assemble a regularly spaced UTC time series at the offline TEB nodes.

    `instantaneous` holds values already at the nodes, or is None when all
    inputs are interval means. `interval_means` holds rates or means in model
    units, with one record per `step` and labels at the interval `start`,
    `center` or `end`. Use timezone-naive UTC DatetimeIndexes in both frames.
    `start` and `end` are inclusive node times, with the same spacing as the
    input intervals. Supply a mean before the first node and after the last.

    At each node, the returned DataFrame keeps instantaneous values and
    centres interval means by averaging the adjacent intervals. `Forc_RAIN`
    and `Forc_SNOW` are held over the interval starting at the node. When
    winds are interval means, supply their vector components for averaging
    and derive speed and direction from the returned components.
    """
    start, end = pd.Timestamp(start), pd.Timestamp(end)
    step = pd.Timedelta(step)
    if (pd.isna(step) or step <= pd.Timedelta(0) or pd.isna(start) or pd.isna(end)
            or start.tz is not None or end.tz is not None or end <= start
            or (end - start) % step):
        raise ValueError('Use increasing timezone-naive UTC boundaries on the forcing grid.')
    offsets = {'start': pd.Timedelta(0), 'center': step / 2, 'end': step}
    if interval_label not in offsets:
        raise ValueError('An interval label must be start, center or end.')
    for frame in (interval_means, instantaneous):
        if frame is None:
            continue
        index = frame.index
        if (not isinstance(index, pd.DatetimeIndex) or index.tz is not None or index.hasnans
                or not index.is_monotonic_increasing or not index.is_unique):
            raise ValueError('Expected increasing, unique UTC timestamps without a timezone suffix.')
        if not frame.columns.is_unique:
            raise ValueError('Forcing fields must have unique names.')
    if instantaneous is not None and not instantaneous.columns.intersection(interval_means.columns).empty:
        raise ValueError('Supply each forcing field as instantaneous values or interval means.')

    nodes = pd.date_range(start, end, freq=step, name=index_name)
    intervals = interval_means.set_axis(interval_means.index - offsets[interval_label])
    required = nodes.insert(0, start - step)
    window = intervals.loc[required[0]:required[-1]]
    if not window.index.equals(required):
        raise ValueError(f'Expected complete {step} intervals from {start - step} to {end + step} UTC.')
    if not np.isfinite(window.to_numpy()).all():
        raise ValueError('Forcing interval means must be finite.')
    current = window.loc[nodes].set_axis(nodes)
    centred = current.columns.difference(['Forc_RAIN', 'Forc_SNOW'], sort=False)
    previous = window.loc[nodes - step, centred].set_axis(nodes)
    current[centred] = (previous + current[centred]) / 2

    if instantaneous is None:
        return current
    point_values = instantaneous.loc[start:end]
    if not point_values.index.equals(nodes):
        raise ValueError(f'Expected complete {step} forcing nodes from {start} to {end} UTC.')
    point_values = point_values.set_axis(nodes)
    if not np.isfinite(point_values.to_numpy()).all():
        raise ValueError('Instantaneous forcing values must be finite.')
    return pd.concat([point_values, current], axis=1)


def write_forcing(df4point, save_dir, *, fmt='%.5f', quiet=False):
    """Write prepared TEB forcing columns as ASCII, with one value per line."""
    folder = Path(save_dir)
    folder.mkdir(parents=True, exist_ok=True)
    for var in tqdm(df4point.columns, desc='Saving forcing variables', disable=quiet):
        if 'Forc_' in var:
            np.savetxt(folder / (var + '.txt'), df4point[var].to_numpy(), fmt=fmt)


def read_forcing(namelist_path, forcing_path=None, drop_last=True):
    """
    Read the ASCII atmospheric forcing (Forc_*.txt) used by a TEB run.

    Column names are the file names without extension ('Forc_TA', 'Forc_WIND', ...),
    i.e. the same convention as write_forcing() and plot_forcing_mpl().

    The time index is built so that the forcing can be overlaid on the model output
    (see output_utils.read_output): forcing record i is the left boundary of the
    forcing interval of the model step i, and the model state written for that step
    is time-stamped with the end of the interval. Record i is therefore labelled with
    the time t0 + i * forc_step, where t0 is the start date stored in the namelist
    (teb_year / teb_month / teb_day).

    The same forcing values are also written by the model to the output file
    TEB_output.csv (columns ``Forc_*``, see output_utils.read_output); read_forcing()
    is still useful for the forcing directory itself (e.g. to inspect the forcing
    without a run) and for old results.

    Parameters
    ----------
    namelist_path : str
        Path to the forcing namelist (the 'tebforcing' group with forcing_path,
        start date, nsteps and forc_step - as written by prepare_namelist()).
    forcing_path : str, optional
        Directory with the Forc_*.txt files. If None, the 'forcing_path' entry of the
        namelist is used (relative paths are also looked up relative to the namelist
        directory and to the repository root).
    drop_last : bool, optional
        If True (default), the last forcing record is dropped, so that the DataFrame has
        nsteps - 1 rows - one row per model output step. The last record is only used by
        the model to interpolate the final forcing interval.

    Returns
    -------
    pandas.DataFrame
        Forcing data indexed by time (datetime index).
    """
    nml = f90nml.read(namelist_path)['tebforcing']

    # ---- Locate the directory with the Forc_*.txt files ----------------------
    if forcing_path is not None:
        candidates = [Path(forcing_path)]
    else:
        namelist_dir = Path(namelist_path).parent
        raw_path = Path(nml['forcing_path'])
        candidates = [raw_path]
        if not raw_path.is_absolute():
            candidates.append(namelist_dir / raw_path)
            candidates.append(namelist_dir.parent / raw_path)

    forcing_dir = next((c for c in candidates if c.is_dir()), None)
    if forcing_dir is None:
        raise FileNotFoundError('Forcing directory not found. Tried: '
                                + ', '.join(str(c) for c in candidates))

    # ---- Read the forcing files ---------------------------------------------
    file_paths = sorted(glob.glob(os.path.join(str(forcing_dir), 'Forc_*.txt')))
    if not file_paths:
        raise FileNotFoundError(f'No Forc_*.txt files found in {forcing_dir}')

    forcing_df = pd.DataFrame()
    for file_path in file_paths:
        var_name = os.path.basename(file_path).split('.')[0]
        try:
            var_data = pd.read_csv(file_path, header=None)
        except pd.errors.EmptyDataError:
            print(f'{file_path} is empty, skipping')
            continue
        forcing_df[var_name] = var_data.iloc[:, 0]

    # ---- Time index (aligned with the model output, see read_output) ---------
    nsteps = int(nml['nsteps'])
    n_rows = nsteps - 1 if drop_last else nsteps
    forcing_df = forcing_df.iloc[:n_rows].copy()

    forc_step = float(nml['forc_step'])
    # record i is the left boundary of the interval of the model step i, while the
    # model output written for that step is time-stamped with the end of the interval
    # (t0 + forc_step, t0 + 2*forc_step, ...)
    start = pd.Timestamp(int(nml['teb_year']), int(nml['teb_month']),
                         int(nml['teb_day'])) + pd.Timedelta(seconds=forc_step)
    forcing_df.index = pd.date_range(start, periods=len(forcing_df),
                                     freq=pd.Timedelta(seconds=forc_step))

    return forcing_df

def plot_forcing_mpl(df, title=None, save_path=None, figsize=(14, 10), resample='auto'):
    """
    Plot forcing variables from ERA5.

    Parameters
    ----------
    df : pandas.DataFrame
        DataFrame from prepare() function, indexed by time.
    title : str, optional
        Title for the entire figure.
    save_path : str, optional
        If provided, saves the figure to this path.
    figsize : tuple, optional
        Figure size (width, height) in inches. Default (14, 10).
    resample : str, optional
        Resampling rule for temporal aggregation (e.g., 'D' for daily, 'M' for monthly, 'Y' for yearly).
        If 'auto', automatically selects based on number of points.
        If None, original time frequency is used.
    """
    # Ensure time index is datetime
    if not isinstance(df.index, pd.DatetimeIndex):
        df.index = pd.to_datetime(df.index)

    # Automatic resampling based on number of points
    if resample == 'auto':
        n = len(df)
        if n > 10000:
            resample = 'M'
            print(f"Auto-resampling to monthly (number of points: {n})")
        elif n > 2000:
            resample = 'D'
            print(f"Auto-resampling to daily (number of points: {n})")
        else:
            resample = None
            print(f"No resampling (number of points: {n})")
    # Apply resampling if requested
    if resample is not None:
        df_plot = df.resample(resample).mean()
        if title:
            title = f"{title} (resampled to {resample})"
    else:
        df_plot = df

    # Create figure and subplots (4 rows)
    fig, axes = plt.subplots(4, 1, figsize=figsize, sharex=True)
    fig.subplots_adjust(hspace=0.3)

    # 1. Pressure
    ax = axes[0]
    ax.plot(df_plot.index, df_plot['Forc_PS'] / 100, color='black', linewidth=1.5)
    ax.set_ylabel('Pressure (hPa)')
    ax.grid(True, linestyle='--', alpha=0.6)
    ax.set_title('Surface Pressure')

    # 2. Radiation (direct, diffuse, longwave)
    ax = axes[1]
    ax.plot(df_plot.index, df_plot['Forc_DIR_SW'], label='Direct SW', color='orange', linewidth=1.5)
    ax.plot(df_plot.index, df_plot['Forc_SCA_SW'], label='Diffuse SW', color='gold', linewidth=1.5)
    ax.plot(df_plot.index, df_plot['Forc_LW'], label='LW', color='red', linewidth=1.5)
    ax.set_ylabel('Radiation (W/m²)')
    ax.legend(loc='best')
    ax.grid(True, linestyle='--', alpha=0.6)
    ax.set_title('Radiation Components')

    # 3. Temperature and specific humidity (twinx)
    ax = axes[2]
    color1 = 'tab:red'
    ax.set_xlabel('')
    ax.set_ylabel('Temperature (°C)', color=color1)
    ax.plot(df_plot.index, df_plot['Forc_TA'] - 273.15, color=color1, linewidth=1.5)
    ax.tick_params(axis='y', labelcolor=color1)
    ax.grid(True, linestyle='--', alpha=0.3)

    ax2 = ax.twinx()
    color2 = 'tab:blue'
    ax2.set_ylabel('Specific humidity (kg/kg)', color=color2)
    ax2.plot(df_plot.index, df_plot['Forc_QA'], color=color2, linewidth=1.5)
    ax2.tick_params(axis='y', labelcolor=color2)
    ax2.grid(False)
    ax.set_title('Temperature and Humidity')

    # 4. Precipitation (rain and snow bars)
    ax = axes[3]
    rain_positive = df_plot['Forc_RAIN'].clip(lower=0)
    snow_positive = df_plot['Forc_SNOW'].clip(lower=0)

    # Bar width (auto)
    if len(df_plot) > 1:
        width = (df_plot.index[1] - df_plot.index[0]).total_seconds() / 3600 / 24 * 0.8
    else:
        width = 0.8

    ax.bar(df_plot.index, rain_positive, width=width, label='Rain', color='green', alpha=0.7)
    ax.bar(df_plot.index, snow_positive, width=width, label='Snow', color='blue', alpha=0.7, bottom=rain_positive)
    ax.set_ylabel('Precipitation (mm/s)')
    ax.legend(loc='best')
    ax.grid(True, linestyle='--', alpha=0.3)
    ax.set_title('Precipitation (rain + snow)')

    # Format x-axis for all subplots
    for ax in axes:
        ax.xaxis.set_major_formatter(mdates.DateFormatter('%Y-%m-%d'))
        ax.xaxis.set_major_locator(mdates.AutoDateLocator())
        ax.tick_params(axis='x', rotation=45)

    # Overall title
    if title:
        fig.suptitle(title, fontsize=16, y=1.02)

    plt.tight_layout()

    if save_path:
        plt.savefig(save_path, dpi=150, bbox_inches='tight')
        print(f"Plot saved to {save_path}")

    plt.show()
    return fig, axes


def prepare_namelist(
    lon,
    lat,
    hlev,
    df,
    forcing_path='forcing_txt/',
    output_dir='.',
    filename='namelist_forcing.nml'):
    """
    Create TEB namelist from forcing DataFrame using f90nml.

    Parameters
    ----------
    lon, lat, hlev : float
        Coordinates and height level for the TEB point.
    df : pandas.DataFrame
        DataFrame from prepare_df() with forcing variables, indexed by time.
    forcing_path : str, optional
        Path to directory containing Forc_*.txt files (as used in namelist).
    output_dir : str, optional
        Directory where namelist will be saved.
    filename : str, optional
        Name of the namelist file.
    
    Returns
    -------
    str
        Path to the created namelist file.
    """
    # Ensure datetime index
    if not isinstance(df.index, pd.DatetimeIndex):
        df.index = pd.to_datetime(df.index)

    # Extract parameters from DataFrame
    start_date = df.index[0]
    nsteps = len(df)
    forc_step = (df.index[1] - df.index[0]).total_seconds() if len(df) > 1 else 1800.0

    # Date components
    # NB: teb_year / teb_month / teb_day / teb_hour / teb_min are INTEGER namelist
    # items in the driver (src_dev/src_offline/run_teb_offline.F90), so they must be written
    # as integers: a real value (e.g. 'teb_hour = 0.0') makes the namelist READ
    # fail (IOSTAT /= 0) and every entry that follows it (teb_min, teb_month,
    # teb_year) silently keeps the driver default (2004/2!) - the model then runs
    # with the wrong date. The forcing time step is a whole number of seconds, so
    # the hour/minute of the start date are integers anyway.
    teb_year = int(start_date.year)
    teb_month = int(start_date.month)
    teb_day = int(start_date.day)
    teb_hour = int(start_date.hour)
    teb_min = int(start_date.minute)
    if start_date.second != 0 or start_date.microsecond != 0:
        print(f'⚠️  start date {start_date} has sub-minute components: they are not '
              f'represented in the TEB namelist (integer teb_hour / teb_min)')

    # Ensure forcing_path ends with a slash
    if not forcing_path.endswith('/'):
        forcing_path += '/'

    # Build namelist dictionary
    nml = {
        'tebforcing': {
            'forcing_path': forcing_path,
            'lon_teb': float(lon),
            'lat_teb': float(lat),
            'hlev_teb': float(hlev),
            'teb_year': teb_year,
            'teb_month': teb_month,
            'teb_day': teb_day,
            'teb_hour': teb_hour,
            'teb_min': teb_min,
            'nsteps': int(nsteps),
            'forc_step': float(forc_step),
        }
    }

    # Write namelist file
    os.makedirs(output_dir, exist_ok=True)
    out_file = os.path.join(output_dir, filename)
    f90nml.write(nml, out_file, force=True)
