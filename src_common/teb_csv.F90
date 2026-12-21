!SFX_LIC TEB/SURFEX interfaces are distributed under the CeCILL-C licence.
!!****  *TEB_CSV*
!!
!!    PURPOSE
!!    -------
!     Write TEB time series and layer profiles in both source trees.
!     The caller owns the units, output schedule and column count per file.
!     Each main time series builds its header with the first sample.
!
!!    MODIFICATIONS
!!    -------------
!!      TEB-MSU development
!!      12/2026 -- mvarentsov
!!        Share CSV timestamps, numeric columns and material profile output.
!!        Build each main header once and check row widths before writing.
!!        Share solar and forcing columns with meteorological wind direction.
!!        Suppress direction below the forcing wind threshold.
!-------------------------------------------------------------------------------
MODULE TEB_CSV
IMPLICIT NONE
PRIVATE
PUBLIC :: CSV_TIMESTAMP, CSV_BEGIN, CSV_ADD, CSV_WRITE, CSV_APPEND, WRITE_MATERIAL_PROFILE
PUBLIC :: CSV_ADD_SOLAR, CSV_ADD_FORCING

CHARACTER, PARAMETER, PUBLIC        :: CSV_SEPARATOR = ';'  ! Time series field separator
CHARACTER(LEN=*), PARAMETER, PUBLIC :: CSV_MATERIAL_HEADER = &
  'block;cell;surface;layer;depth;hcap;hcon'

! Scratch space for one sample, reusable across files, blocks and cells.
TYPE, PUBLIC :: CSV_ROW_t
  CHARACTER(LEN=8192) :: header   ! Labels starting with time, defined only for the first sample
  CHARACTER(LEN=8192) :: line     ! Timestamp and formatted numeric fields
  INTEGER             :: nused    ! Occupied characters in line
  INTEGER             :: ncol     ! Number of numeric fields, excluding time
  LOGICAL             :: lheader  ! True when this file still needs its header
END TYPE CSV_ROW_t

! Pair each label with its data source. The separate-buffer form remains
! available to callers that also need the individual labels in an array.
INTERFACE CSV_ADD
  MODULE PROCEDURE CSV_ADD_ROW, CSV_ADD_FIELDS
END INTERFACE CSV_ADD

CONTAINS

!-------------------------------------------------------------------------------
PURE FUNCTION CSV_TIMESTAMP(year, month, day, seconds) RESULT(stamp)
! Use the updated date and seconds since midnight, including at a day change.
! Drop fractional seconds using the same conversions as the offline drivers.
!
INTEGER, INTENT(IN) :: year     ! UTC year of the output sample
INTEGER, INTENT(IN) :: month    ! Calendar month (1 to 12)
INTEGER, INTENT(IN) :: day      ! Day of the month (1 to 31)
REAL, INTENT(IN)    :: seconds  ! Elapsed time since midnight UTC (s)
CHARACTER(LEN=19)   :: stamp    ! First field, YYYY-MM-DD hh:mm:ss

WRITE(stamp,'(I4.4,"-",I2.2,"-",I2.2," ",I2.2,":",I2.2,":",I2.2)') &
  year, month, day, INT(seconds/3600.), INT(MOD(seconds,3600.)/60.), &
  INT(MOD(seconds,60.))
END FUNCTION CSV_TIMESTAMP

!-------------------------------------------------------------------------------
SUBROUTINE CSV_BEGIN(row, stamp, expected_ncol)
! Start a sample using the column count of the destination file.
!
TYPE(CSV_ROW_t), INTENT(OUT) :: row            ! Empty numeric part, time field already set
CHARACTER(LEN=*), INTENT(IN) :: stamp          ! UTC timestamp from CSV_TIMESTAMP
INTEGER, INTENT(IN)          :: expected_ncol  ! Zero for a new file, otherwise its numeric field count

row%ncol = 0
row%lheader = expected_ncol == 0
IF (row%lheader) row%header = 'time'
row%nused = LEN_TRIM(stamp)
IF (row%nused > LEN(row%line)) ERROR STOP 'CSV_BEGIN: timestamp too long'
row%line = stamp
END SUBROUTINE CSV_BEGIN

!-------------------------------------------------------------------------------
SUBROUTINE CSV_ADD_ROW(row, name, value)
! Skip all label processing once the header has been written.
!
TYPE(CSV_ROW_t), INTENT(INOUT) :: row    ! Existing fields followed by this column
CHARACTER(LEN=*), INTENT(IN)   :: name   ! Column label without separators
REAL, INTENT(IN)               :: value  ! Diagnostic in the caller's output units

IF (row%lheader) CALL CSV_APPEND_NAME(row%header, name)
CALL CSV_PUT_REAL(row%line, row%nused, value)
row%ncol = row%ncol + 1
END SUBROUTINE CSV_ADD_ROW

!-------------------------------------------------------------------------------
SUBROUTINE CSV_ADD_SOLAR(row, zenith, azimuth, pi)
! Convert the model solar angles to degrees for the main time series.
!
TYPE(CSV_ROW_t), INTENT(INOUT) :: row      ! Append three angles after the model diagnostics
REAL, INTENT(IN)               :: zenith   ! Solar zenith angle (rad)
REAL, INTENT(IN)               :: azimuth  ! Solar azimuth clockwise from north (rad)
REAL, INTENT(IN)               :: pi       ! Model value of pi

CALL CSV_ADD(row, 'SOLAR_ZENITH', zenith * 180. / pi)
CALL CSV_ADD(row, 'SOLAR_ELEV',   90. - zenith * 180. / pi)
CALL CSV_ADD(row, 'SOLAR_AZIM',   MOD(azimuth * 180. / pi + 360., 360.))
END SUBROUTINE CSV_ADD_SOLAR

!-------------------------------------------------------------------------------
SUBROUTINE CSV_ADD_FORCING(row, t, qv, u, v, ps, rho, rain, snow, lw, swdir, swdif, pi, undef)
! Append the atmospheric inputs used at the last substep of the interval.
! Diagnose speed and direction from the same components written to the CSV.
!
!* 0.1 Arguments
TYPE(CSV_ROW_t), INTENT(INOUT) :: row    ! Append fourteen forcing fields after the solar angles
REAL, INTENT(IN)               :: t      ! Air temperature at forcing height (K)
REAL, INTENT(IN)               :: qv     ! Specific humidity at forcing height (kg/kg)
REAL, INTENT(IN)               :: u      ! Eastward wind component (m/s)
REAL, INTENT(IN)               :: v      ! Northward wind component (m/s)
REAL, INTENT(IN)               :: ps     ! Pressure supplied by the host (Pa)
REAL, INTENT(IN)               :: rho    ! Air density at forcing height (kg/m3)
REAL, INTENT(IN)               :: rain   ! Rain rate supplied in PRR_CON (kg/m2/s)
REAL, INTENT(IN)               :: snow   ! Snow rate supplied in PRS_CON (kg/m2/s)
REAL, INTENT(IN)               :: lw     ! Downward longwave irradiance (W/m2)
REAL, INTENT(IN)               :: swdir  ! Direct shortwave irradiance (W/m2)
REAL, INTENT(IN)               :: swdif  ! Diffuse shortwave irradiance (W/m2)
REAL, INTENT(IN)               :: pi     ! Model value of pi
REAL, INTENT(IN)               :: undef  ! Model missing value for direction in calm air
!
!* 0.2 Local variables
REAL, PARAMETER :: XVMIN_FORC = 0.1  ! Same calm threshold as both column drivers (m/s)
REAL :: wind      ! Wind speed (m/s)
REAL :: wind_dir  ! Direction from which the wind blows, clockwise from north (degrees)

!* 1. Report the input speed even when the model suppresses direction.
wind = SQRT(u**2 + v**2)
IF (wind < XVMIN_FORC) THEN
  wind_dir = undef
ELSE
  wind_dir = MODULO(180. + ATAN2(u, v)*180./pi, 360.)
END IF

!* 2. Keep the same field order for all hosts.
CALL CSV_ADD(row, 'Forc_TA',     t)
CALL CSV_ADD(row, 'Forc_QA',     qv*rho)
CALL CSV_ADD(row, 'Forc_QV',     qv)
CALL CSV_ADD(row, 'Forc_U',      u)
CALL CSV_ADD(row, 'Forc_V',      v)
CALL CSV_ADD(row, 'Forc_WIND',   wind)
CALL CSV_ADD(row, 'Forc_DIR',    wind_dir)
CALL CSV_ADD(row, 'Forc_PS',     ps)
CALL CSV_ADD(row, 'Forc_RHOA',   rho)
CALL CSV_ADD(row, 'Forc_RAIN',   rain)
CALL CSV_ADD(row, 'Forc_SNOW',   snow)
CALL CSV_ADD(row, 'Forc_LW',     lw)
CALL CSV_ADD(row, 'Forc_DIR_SW', swdir)
CALL CSV_ADD(row, 'Forc_SCA_SW', swdif)
END SUBROUTINE CSV_ADD_FORCING

!-------------------------------------------------------------------------------
SUBROUTINE CSV_WRITE(unit, row, expected_ncol)
! Write the first header immediately before its data. Reject a changed
! column count before writing an inconsistent record to this file.
!
INTEGER, INTENT(IN)         :: unit           ! Open formatted output unit
TYPE(CSV_ROW_t), INTENT(IN) :: row            ! Complete sample from CSV_BEGIN and CSV_ADD
INTEGER, INTENT(INOUT)      :: expected_ncol  ! Zero on open, fixed by the first sample until close

IF (row%lheader .NEQV. (expected_ncol == 0)) ERROR STOP 'CSV_WRITE: inconsistent header state'
IF (row%ncol == 0) ERROR STOP 'CSV_WRITE: no numeric columns'
IF (row%lheader) THEN
  WRITE(unit,'(A)') TRIM(row%header)
  expected_ncol = row%ncol
ELSE IF (row%ncol /= expected_ncol) THEN
  WRITE(*,*) 'ERROR CSV_WRITE: unit ', unit, ' expected ', expected_ncol, ' numeric columns, got ', row%ncol
  STOP 1
END IF
WRITE(unit,'(A)') row%line(:row%nused)
END SUBROUTINE CSV_WRITE

!-------------------------------------------------------------------------------
SUBROUTINE CSV_APPEND(line, value)
! A caller supplying a plain string has no saved position in the buffer.
!
CHARACTER(LEN=*), INTENT(INOUT) :: line   ! Existing fields followed by the new value
REAL, INTENT(IN)                :: value  ! Diagnostic in the caller's output units
INTEGER                         :: last   ! Last occupied character in line

last = LEN_TRIM(line)
CALL CSV_PUT_REAL(line, last, value)
END SUBROUTINE CSV_APPEND

!-------------------------------------------------------------------------------
SUBROUTINE CSV_PUT_REAL(line, last, value)
! Retain list-directed precision. Only touch the new field in the
! blank-padded buffer and fail before a field would be truncated.
!
CHARACTER(LEN=*), INTENT(INOUT) :: line   ! Existing fields followed by the new value
INTEGER, INTENT(INOUT)          :: last   ! Last occupied character before and after the append
REAL, INTENT(IN)                :: value  ! Diagnostic in the caller's output units
CHARACTER(LEN=64)               :: buf    ! Formatted value at model precision
INTEGER                         :: next   ! Position of the final digit or symbol

WRITE(buf,*) value
buf = ADJUSTL(buf)
next = last + 1 + LEN_TRIM(buf)
IF (next > LEN(line)) THEN
  WRITE(*,*) 'ERROR: output line is too long, increase the size of out_line'
  STOP 1
END IF
line(last+1:last+1) = CSV_SEPARATOR
line(last+2:next) = buf(:LEN_TRIM(buf))
last = next
END SUBROUTINE CSV_PUT_REAL

!-------------------------------------------------------------------------------
SUBROUTINE CSV_APPEND_NAME(header, name)
! Check the full label length before modifying the header.
!
CHARACTER(LEN=*), INTENT(INOUT) :: header  ! Existing labels followed by the new label
CHARACTER(LEN=*), INTENT(IN)    :: name    ! Label without separators
INTEGER                         :: last    ! Last occupied character in header

last = LEN_TRIM(header)
IF (last + 1 + LEN_TRIM(name) > LEN(header)) THEN
  WRITE(*,*) 'ERROR: header line is too long, increase the size of hdr_line'
  STOP 1
END IF
header(last+1:last+1) = CSV_SEPARATOR
header(last+2:) = TRIM(name)
END SUBROUTINE CSV_APPEND_NAME

!-------------------------------------------------------------------------------
SUBROUTINE CSV_ADD_FIELDS(header, line, ncol, names, name, value)
! Add the name and value together so that optional columns stay in order.
! The caller supplies the initial time field and writes the header once.
!
CHARACTER(LEN=*), INTENT(INOUT) :: header    ! Column labels starting with time
CHARACTER(LEN=*), INTENT(INOUT) :: line      ! Corresponding data row starting with the timestamp
INTEGER, INTENT(INOUT)          :: ncol      ! Numeric column count, incremented on each call
CHARACTER(LEN=*), INTENT(INOUT) :: names(:)  ! Labels in output order, new label at ncol
CHARACTER(LEN=*), INTENT(IN)    :: name      ! Label of the appended column
REAL, INTENT(IN)                :: value     ! Diagnostic in the caller's output units

IF (ncol >= SIZE(names)) THEN
  WRITE(*,*) 'ERROR CSV_ADD: too many output columns: ', ncol + 1, &
             ' > SIZE(names) = ', SIZE(names)
  STOP 1
END IF
CALL CSV_APPEND_NAME(header, name)
ncol = ncol + 1
names(ncol) = name
CALL CSV_APPEND(line, value)
END SUBROUTINE CSV_ADD_FIELDS

!-------------------------------------------------------------------------------
SUBROUTINE WRITE_MATERIAL_PROFILE(unit, block, cell, surface, d, hcap, hcon)
! Write one row per model layer in the order specified by CSV_MATERIAL_HEADER.
! The fixed scientific format preserves the precision of the material inputs.
!
INTEGER, INTENT(IN)          :: unit     ! Open materials.csv output unit
INTEGER, INTENT(IN)          :: block    ! Block number (1-based)
INTEGER, INTENT(IN)          :: cell     ! Original cell ID within the block (1-based)
CHARACTER(LEN=*), INTENT(IN) :: surface  ! Roof (rf), road (rd), wall (wl) or floor (fl)
REAL, INTENT(IN)             :: d(:)     ! Thickness of each layer (m)
REAL, INTENT(IN)             :: hcap(:)  ! Volumetric heat capacity per layer (J/m3/K)
REAL, INTENT(IN)             :: hcon(:)  ! Thermal conductivity per layer (W/m/K)
INTEGER                      :: layer    ! Layer index in all three profiles (1-based)

DO layer = 1, SIZE(d)
  WRITE(unit,'(I0,";",I0,";",A,";",I0,3(";",ES26.17E3))') &
    block, cell, surface, layer, d(layer), hcap(layer), hcon(layer)
END DO
END SUBROUTINE WRITE_MATERIAL_PROFILE

END MODULE TEB_CSV
