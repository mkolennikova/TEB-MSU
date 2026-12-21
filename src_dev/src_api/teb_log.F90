!SFX_LIC Copyright 1994-2014 CNRS, Meteo-France and Universite Paul Sabatier
!SFX_LIC This is part of the SURFEX software governed by the CeCILL-C licence
!!    MODIFICATIONS
!!    -------------
!!      TEB-MSU development
!!      10/2026 -- mvarentsov
!!        Create centralized table-driven diagnostics and host-selectable output
!!        filters, separate from the physical routines.
!!      11/2026 -- mvarentsov
!!        Retain logical cell identities across offline storage permutations.
!!        Reset log configuration when the public API releases its resources.
!!        Log the town roughness, displacement height and stability correction.
!!        Export pedestrian shade MRT and sunlit width at 1.1 m.
!!        Export canyon UTCI in degC and the equivalent 10 m wind.
!!      12/2026 -- mvarentsov
!!        Share CSV column and timestamp formatting with the offline drivers.
!!        Build a header on the first sample and track columns per file.
!!------------------------------------------------------------------------------
!     ###################
      MODULE TEB_LOG
!     ###################
!!
!!****  *TEB_LOG* - the per-cell text output of TEB (CSV)
!!
!!    PURPOSE
!!    -------
!!    One CSV file per selected (block, cell) pair, the pair number is part of
!!    the file name (<prefix>_b<block>_c<cell>.csv). The host passes the path
!!    prefix and the output cadence (in model calls) once in TEB_LOG_INIT.
!!
!!    Console: the module itself prints only errors and the one-off list of the
!!    columns it writes. The informational output of the model (e.g. the
!!    configuration dump of CALL_DRIVER) is enabled by the host through
!!    TEB_LOG_SET_VERBOSE and is printed once per run (see section 0.1).
!
USE MODD_DIAG_MISC_TEB_n, ONLY : DIAG_MISC_TEB_t
USE MODD_TEB_FORCING_n, ONLY : TEB_FORCING_t
USE MODD_CSTS,      ONLY : XPI
USE MODD_SURF_PAR,       ONLY : XUNDEF
USE MODD_TEB_n,          ONLY : TEB_t
USE MODD_BEM_n,          ONLY : BEM_t
USE MODD_TEB_OPTION_n,   ONLY : TEB_OPTIONS_t
USE TEB_CSV,             ONLY : CSV_ROW_t, CSV_BEGIN, CSV_ADD, CSV_WRITE, CSV_APPEND, &
                                CSV_TIMESTAMP, out_sep => CSV_SEPARATOR
!
IMPLICIT NONE
! Keep the existing CSV helpers and separator available through TEB_LOG.
PUBLIC :: CSV_ADD, CSV_APPEND, out_sep
PRIVATE :: CSV_ROW_t, CSV_BEGIN, CSV_WRITE, CSV_TIMESTAMP, TEB_LOG_DIAGNOSTICS, TEB_LOG_LABELS
!
!*       0.   MODULE DATA
!             -----------
CHARACTER(LEN=256), SAVE :: CTEB_LOG_PREFIX = ''  ! path prefix of the CSV files
INTEGER, SAVE :: NTEB_LOG_CADENCE = 0             ! calls per output row (host policy)
INTEGER, SAVE :: NTEB_LOG_NSUB     = 0            ! calls since the last row
INTEGER, SAVE, ALLOCATABLE :: TEB_LOG_BLOCK(:)    ! selected blocks
INTEGER, SAVE, ALLOCATABLE :: TEB_LOG_POINT(:)    ! selected cells
INTEGER, SAVE, ALLOCATABLE :: TEB_LOG_POINT_IDS(:) ! stable IDs of current host block
INTEGER, SAVE :: NTEB_LOG_ID_BLOCK = 0
INTEGER, SAVE, ALLOCATABLE :: TEB_LOG_UNITS(:)    ! one unit per selected pair
INTEGER, SAVE, ALLOCATABLE :: NTEB_LOG_COLS(:)    ! numeric columns per file (0 new, -1 time only)
LOGICAL, SAVE, PRIVATE :: LTEB_LOG_EMITTED = .FALSE.  ! column list printed for this run
LOGICAL, SAVE, PRIVATE :: LTEB_LOG_WIND_FROM = .FALSE.
!
!*       0.1  CONSOLE POLICY
!             --------------
!* TEB writes to the console only for errors and for the one-off line that
!* documents the CSV columns it produces. Everything else (banner, namelists,
!* progress, final summary) is the output of the host. An informational block
!* built from the model configuration (the parameter dump of CALL_DRIVER) is
!* printed only if the host asks for it with TEB_LOG_SET_VERBOSE, and at most
!* once per run: the block sits in the per-cell loop and would otherwise be
!* repeated at every model call.
LOGICAL, SAVE :: LTEB_LOG_VERBOSE  = .FALSE.  ! host enabled the informational output
LOGICAL, SAVE :: LTEB_LOG_CFG_DONE = .FALSE.  ! configuration dump already printed
!
CONTAINS
!
!> The offline host may permute storage while retaining each column's identity.
!! Coupled hosts which do not set a map retain the existing index-based routing.
SUBROUTINE TEB_LOG_SET_POINT_IDS(KBLOCK, KIDS)
INTEGER, INTENT(IN) :: KBLOCK, KIDS(:)
NTEB_LOG_ID_BLOCK = KBLOCK
TEB_LOG_POINT_IDS = KIDS
END SUBROUTINE TEB_LOG_SET_POINT_IDS
!
SUBROUTINE TEB_LOG_INIT (CPATH_PREFIX, KCADENCE, KRC, LWIND_FROM)
!
CHARACTER(LEN=*), INTENT(IN)  :: CPATH_PREFIX  ! files: <prefix>_b<B>_c<C>.csv
INTEGER,          INTENT(IN)  :: KCADENCE      ! model calls per output row
INTEGER,          INTENT(OUT) :: KRC           ! status (0 = ok)
LOGICAL, OPTIONAL, INTENT(IN) :: LWIND_FROM    ! report wind-from azimuth
!
CTEB_LOG_PREFIX   = CPATH_PREFIX
NTEB_LOG_CADENCE  = MAX(KCADENCE, 1)
NTEB_LOG_NSUB     = 0
LTEB_LOG_CFG_DONE = .FALSE.      ! a new run prints its configuration once more
LTEB_LOG_WIND_FROM = .FALSE.
IF (PRESENT(LWIND_FROM)) LTEB_LOG_WIND_FROM = LWIND_FROM
KRC               = 0
!
END SUBROUTINE TEB_LOG_INIT
!
SUBROUTINE TEB_LOG_SET_VERBOSE (LVERBOSE)
!
!* Console policy of the host: .TRUE. allows the informational blocks of TEB
!* (a configuration dump, printed at most once per run), .FALSE. keeps the model
!* silent. Errors and the column list are not affected.
!
LOGICAL, INTENT(IN) :: LVERBOSE
!
LTEB_LOG_VERBOSE = LVERBOSE
!
END SUBROUTINE TEB_LOG_SET_VERBOSE
!
LOGICAL FUNCTION TEB_LOG_VERBOSE_FIRST ()
!
!* .TRUE. only if the host enabled the informational output and this is the first
!* call of the run. Blocks that sit in the per-cell loop of CALL_DRIVER use it, so
!* that they are printed once instead of once per cell and per model call.
!
TEB_LOG_VERBOSE_FIRST = LTEB_LOG_VERBOSE .AND. (.NOT. LTEB_LOG_CFG_DONE)
IF (TEB_LOG_VERBOSE_FIRST) LTEB_LOG_CFG_DONE = .TRUE.
!
END FUNCTION TEB_LOG_VERBOSE_FIRST
!
SUBROUTINE TEB_LOG_SET_FILTER (KBLOCK, KPOINT)
!
!* Empty lists mean no files at all (the default of the coupled model).
!
INTEGER, DIMENSION(:), INTENT(IN) :: KBLOCK
INTEGER, DIMENSION(:), INTENT(IN) :: KPOINT
CHARACTER(LEN=16)  :: CB, CC
CHARACTER(LEN=512) :: CFILE
INTEGER :: J, U, IERR
!
!* Idempotent: the host calls this at every model call; the files are created
!* once and kept open until the selection changes (or the run ends).
!
IF (ALLOCATED(TEB_LOG_BLOCK)) THEN
  IF (SIZE(TEB_LOG_BLOCK) == SIZE(KBLOCK) .AND. SIZE(TEB_LOG_POINT) == SIZE(KPOINT)) THEN
    IF (ALL(TEB_LOG_BLOCK == KBLOCK) .AND. ALL(TEB_LOG_POINT == KPOINT)) RETURN
  END IF
END IF
!
IF (ALLOCATED(TEB_LOG_UNITS)) THEN
  DO J = 1, SIZE(TEB_LOG_UNITS)
    IF (TEB_LOG_UNITS(J) /= -1) CLOSE(TEB_LOG_UNITS(J))
  END DO
END IF
IF (ALLOCATED(TEB_LOG_BLOCK))  DEALLOCATE(TEB_LOG_BLOCK)
IF (ALLOCATED(TEB_LOG_POINT))  DEALLOCATE(TEB_LOG_POINT)
IF (ALLOCATED(TEB_LOG_UNITS))  DEALLOCATE(TEB_LOG_UNITS)
IF (ALLOCATED(NTEB_LOG_COLS))  DEALLOCATE(NTEB_LOG_COLS)
ALLOCATE(TEB_LOG_BLOCK(SIZE(KBLOCK)), TEB_LOG_POINT(SIZE(KPOINT)))
TEB_LOG_BLOCK(:) = KBLOCK(:)
TEB_LOG_POINT(:) = KPOINT(:)
IF (SIZE(KBLOCK) == 0 .OR. SIZE(KBLOCK) /= SIZE(KPOINT)) RETURN
ALLOCATE(TEB_LOG_UNITS(SIZE(KBLOCK)), NTEB_LOG_COLS(SIZE(KBLOCK)))
TEB_LOG_UNITS(:) = -1
NTEB_LOG_COLS(:) = 0
IF (LEN_TRIM(CTEB_LOG_PREFIX) == 0) RETURN
DO J = 1, SIZE(KBLOCK)
  WRITE(CB, '(I0)') KBLOCK(J)
  WRITE(CC, '(I0)') KPOINT(J)
  CFILE = TRIM(CTEB_LOG_PREFIX)//'_b'//TRIM(CB)//'_c'//TRIM(CC)//'.csv'
  OPEN(NEWUNIT=U, FILE=CFILE, STATUS='REPLACE', ACTION='WRITE', IOSTAT=IERR)
  IF (IERR == 0) THEN
    TEB_LOG_UNITS(J) = U
  ELSE
    TEB_LOG_UNITS(J) = -1
    WRITE(*,*) 'ERROR TEB_LOG: cannot open ', TRIM(CFILE), ' IOSTAT=', IERR
    ERROR STOP 'TEB_LOG: output file could not be opened'
  END IF
END DO
!
END SUBROUTINE TEB_LOG_SET_FILTER
!
! The separate header and row interfaces below accept or return plain
! strings. Only these entry points need to recover labels from a header.
INTEGER FUNCTION TEB_LOG_LABELS(CLINE, CNAME) RESULT(KCOLS)
CHARACTER(LEN=*), INTENT(IN)              :: CLINE     ! Time followed by unquoted numeric labels
CHARACTER(LEN=*), OPTIONAL, INTENT(INOUT) :: CNAME(:)  ! Fill the first KCOLS labels if requested
INTEGER                                   :: J         ! Character position in CLINE
INTEGER                                   :: IFIRST    ! First character of the current numeric label

KCOLS = 0
IFIRST = 1
DO J = 1, LEN_TRIM(CLINE)
  IF (CLINE(J:J) /= out_sep) CYCLE
  IF (PRESENT(CNAME)) THEN
    IF (KCOLS > 0) CNAME(KCOLS) = CLINE(IFIRST:J-1)
    IF (KCOLS >= SIZE(CNAME)) ERROR STOP 'TEB_LOG_ROW: too many output columns'
  END IF
  KCOLS = KCOLS + 1
  IFIRST = J + 1
END DO
IF (PRESENT(CNAME) .AND. KCOLS > 0) CNAME(KCOLS) = CLINE(IFIRST:)
END FUNCTION TEB_LOG_LABELS
!
SUBROUTINE TEB_LOG_HEADER (KIBLOCK, KICELL, CLINE)
! Write a supplied header once per selected file.
INTEGER, INTENT(IN)          :: KIBLOCK, KICELL  ! Block and stable cell ID of the file
CHARACTER(LEN=*), INTENT(IN) :: CLINE            ! Header including the time label
INTEGER                      :: J                ! Index in the active file selection
!
IF (.NOT. ALLOCATED(TEB_LOG_UNITS)) RETURN
DO J = 1, SIZE(TEB_LOG_BLOCK)
  IF (TEB_LOG_BLOCK(J) == KIBLOCK .AND. TEB_LOG_POINT(J) == KICELL) THEN
    IF (TEB_LOG_UNITS(J) /= -1 .AND. NTEB_LOG_COLS(J) == 0) THEN
      WRITE(TEB_LOG_UNITS(J),'(A)') TRIM(CLINE)
      NTEB_LOG_COLS(J) = TEB_LOG_LABELS(CLINE)
      ! A caller-supplied single-column header also counts as written.
      IF (NTEB_LOG_COLS(J) == 0) NTEB_LOG_COLS(J) = -1
    END IF
    RETURN
  END IF
END DO
!
END SUBROUTINE TEB_LOG_HEADER
!
SUBROUTINE TEB_LOG_STEP (KIBLOCK, KICELL, CLINE)
! Write an already formatted sample supplied by the caller.
INTEGER, INTENT(IN)          :: KIBLOCK, KICELL  ! Block and stable cell ID of the file
CHARACTER(LEN=*), INTENT(IN) :: CLINE            ! Data row including the timestamp
INTEGER                      :: J                ! Index in the active file selection
!
IF (.NOT. ALLOCATED(TEB_LOG_UNITS)) RETURN
DO J = 1, SIZE(TEB_LOG_BLOCK)
  IF (TEB_LOG_BLOCK(J) == KIBLOCK .AND. TEB_LOG_POINT(J) == KICELL) THEN
    IF (TEB_LOG_UNITS(J) /= -1) WRITE(TEB_LOG_UNITS(J),'(A)') TRIM(CLINE)
    RETURN
  END IF
END DO
!
END SUBROUTINE TEB_LOG_STEP
!
LOGICAL FUNCTION TEB_LOG_AT_CADENCE (KSTEP)
!
! Keep the no-argument counter for existing standalone users of TEB_LOG.
INTEGER, OPTIONAL, INTENT(IN) :: KSTEP
!
IF (PRESENT(KSTEP)) THEN
  TEB_LOG_AT_CADENCE = .FALSE.
  IF (NTEB_LOG_CADENCE > 0) TEB_LOG_AT_CADENCE = MOD(KSTEP+1, NTEB_LOG_CADENCE) == 0
  RETURN
END IF
!
IF (NTEB_LOG_CADENCE > 0) THEN
  NTEB_LOG_NSUB = NTEB_LOG_NSUB + 1
  IF (NTEB_LOG_NSUB >= NTEB_LOG_CADENCE) THEN
    NTEB_LOG_NSUB = 0
    TEB_LOG_AT_CADENCE = .TRUE.
    RETURN
  END IF
END IF
TEB_LOG_AT_CADENCE = .FALSE.
!
END FUNCTION TEB_LOG_AT_CADENCE
!
SUBROUTINE TEB_LOG_FINAL
!
INTEGER :: J
!
IF (ALLOCATED(TEB_LOG_POINT_IDS)) DEALLOCATE(TEB_LOG_POINT_IDS)
NTEB_LOG_ID_BLOCK = 0
IF (ALLOCATED(TEB_LOG_UNITS)) THEN
  DO J = 1, SIZE(TEB_LOG_UNITS)
    IF (TEB_LOG_UNITS(J) /= -1) CLOSE(TEB_LOG_UNITS(J))
  END DO
  DEALLOCATE(TEB_LOG_UNITS)
END IF
IF (ALLOCATED(TEB_LOG_BLOCK)) DEALLOCATE(TEB_LOG_BLOCK)
IF (ALLOCATED(TEB_LOG_POINT)) DEALLOCATE(TEB_LOG_POINT)
IF (ALLOCATED(NTEB_LOG_COLS)) DEALLOCATE(NTEB_LOG_COLS)
CTEB_LOG_PREFIX = ''
NTEB_LOG_CADENCE = 0
NTEB_LOG_NSUB = 0
LTEB_LOG_VERBOSE = .FALSE.
LTEB_LOG_CFG_DONE = .FALSE.
LTEB_LOG_WIND_FROM = .FALSE.
LTEB_LOG_EMITTED = .FALSE.
!
END SUBROUTINE TEB_LOG_FINAL
!
SUBROUTINE TEB_LOG_ROW (DMT, TOPTS, TSTATE, BSTATE, FORC, KICELL, teb_year, teb_month, teb_day, &
                        teb_hour_seconds, t, qv, ps, rho, u, v, prr_con, prs_con, prr_gsp, prs_gsp, &
                        prg_gsp, lwd_s, swdir_s, swdifd_s, CHDR, COUT, KNCOL, CNAME)
! Retain the public diagnostic-only interface for callers with separate
! buffers. The main writer below does not need an array of column names.
!
TYPE(DIAG_MISC_TEB_t), INTENT(INOUT) :: DMT           ! Diagnostics for the active window
TYPE(TEB_OPTIONS_t), INTENT(IN)      :: TOPTS         ! BEM and solar panel selections
TYPE(TEB_t), INTENT(INOUT)           :: TSTATE        ! Surface and canyon state
TYPE(BEM_t), INTENT(INOUT)           :: BSTATE        ! Building state
TYPE(TEB_FORCING_t), INTENT(IN)      :: FORC          ! Forcing at the output time
INTEGER, INTENT(IN)                  :: KICELL        ! One-based position in the window
INTEGER, INTENT(IN)                  :: teb_year      ! UTC year of the output sample
INTEGER, INTENT(IN)                  :: teb_month     ! Calendar month (1 to 12)
INTEGER, INTENT(IN)                  :: teb_day       ! Day of the month
REAL, INTENT(IN)                     :: teb_hour_seconds(:)  ! Seconds since midnight UTC at index 1
! Atmospheric vectors are retained for source compatibility. This entry
! point returns only the time and diagnostics preceding the forcing fields.
REAL, INTENT(IN)                     :: t(:)          ! Air temperature (K)
REAL, INTENT(IN)                     :: qv(:)         ! Specific humidity (kg/kg)
REAL, INTENT(IN)                     :: ps(:)         ! Surface pressure (Pa)
REAL, INTENT(IN)                     :: rho(:)        ! Air density (kg/m3)
REAL, INTENT(IN)                     :: u(:)          ! Zonal wind (m/s)
REAL, INTENT(IN)                     :: v(:)          ! Meridional wind (m/s)
REAL, INTENT(IN)                     :: prr_con(:)    ! Convective rain rate (kg/m2/s)
REAL, INTENT(IN)                     :: prs_con(:)    ! Convective snow rate (kg/m2/s)
REAL, INTENT(IN)                     :: prr_gsp(:)    ! Grid-scale rain rate (kg/m2/s)
REAL, INTENT(IN)                     :: prs_gsp(:)    ! Grid-scale snow rate (kg/m2/s)
REAL, INTENT(IN)                     :: prg_gsp(:)    ! Grid-scale graupel rate (kg/m2/s)
REAL, INTENT(IN)                     :: lwd_s(:)      ! Downward longwave radiation (W/m2)
REAL, INTENT(IN)                     :: swdir_s(:)    ! Direct shortwave radiation (W/m2)
REAL, INTENT(IN)                     :: swdifd_s(:)   ! Diffuse shortwave radiation (W/m2)
CHARACTER(LEN=*), INTENT(INOUT)      :: CHDR          ! Replaced by the diagnostic header
CHARACTER(LEN=*), INTENT(INOUT)      :: COUT          ! Replaced by the corresponding sample
INTEGER, INTENT(INOUT)               :: KNCOL         ! Returned numeric field count
CHARACTER(LEN=*), INTENT(INOUT)      :: CNAME(:)      ! First KNCOL labels replaced in output order
TYPE(CSV_ROW_t)                      :: ROW           ! One diagnostic sample

CALL CSV_BEGIN(ROW, CSV_TIMESTAMP(teb_year, teb_month, teb_day, teb_hour_seconds(1)), 0)
CALL TEB_LOG_DIAGNOSTICS(DMT, TOPTS, TSTATE, BSTATE, FORC, KICELL, ROW)
IF (LEN_TRIM(ROW%header) > LEN(CHDR) .OR. ROW%nused > LEN(COUT)) ERROR STOP 'TEB_LOG_ROW: buffer too short'
CHDR = ROW%header
COUT = ROW%line
KNCOL = TEB_LOG_LABELS(CHDR, CNAME)
END SUBROUTINE TEB_LOG_ROW
!
SUBROUTINE TEB_LOG_DIAGNOSTICS(DMT, TOPTS, TSTATE, BSTATE, FORC, KICELL, ROW)
! Add the diagnostics of the selected cell in file order. Apply the same
! option switches to the first and all subsequent samples.
!
TYPE(DIAG_MISC_TEB_t), INTENT(IN) :: DMT          ! Diagnostics for the active window
TYPE(TEB_OPTIONS_t), INTENT(IN)   :: TOPTS        ! BEM and solar panel selections
TYPE(TEB_t), INTENT(IN)           :: TSTATE       ! Surface and canyon state
TYPE(BEM_t), INTENT(IN)           :: BSTATE       ! Building state
TYPE(TEB_FORCING_t), INTENT(IN)   :: FORC         ! Forcing at the output time
INTEGER, INTENT(IN)               :: KICELL       ! One-based position in the window
TYPE(CSV_ROW_t), INTENT(INOUT)    :: ROW          ! Append diagnostics after the timestamp

CALL CSV_ADD(ROW, 'T_ROOF1', DMT%XTS_ROOF(KICELL))
CALL CSV_ADD(ROW, 'T_CANYON', TSTATE%XT_CANYON(KICELL))
CALL CSV_ADD(ROW, 'T_ROAD1', DMT%XTS_ROAD(KICELL))
CALL CSV_ADD(ROW, 'T_WALLA1', DMT%XTS_WALL_A(KICELL))
CALL CSV_ADD(ROW, 'T_WALLB1', DMT%XTS_WALL_B(KICELL))
!* Width-mean pedestrian MRT, its conditional classes and radiative components.
CALL CSV_ADD(ROW, 'MRT_ROAD',      DMT%XMRT(KICELL))
CALL CSV_ADD(ROW, 'MRT_ROAD_SUN',  DMT%XMRT_SUN(KICELL))
CALL CSV_ADD(ROW, 'MRT_ROAD_SHADE', DMT%XMRT_SHADE(KICELL))
CALL CSV_ADD(ROW, 'SUN_FRAC_PED',   DMT%XSUN_FRAC_PED(KICELL))
CALL CSV_ADD(ROW, 'UTCI_ROAD',       DMT%XUTCI_ROAD(KICELL))
CALL CSV_ADD(ROW, 'UTCI_ROAD_SUN',   DMT%XUTCI_ROAD_SUN(KICELL))
CALL CSV_ADD(ROW, 'UTCI_ROAD_SHADE', DMT%XUTCI_ROAD_SHADE(KICELL))
CALL CSV_ADD(ROW, 'UTCI_WIND_10M',   DMT%XUTCI_WIND_10M(KICELL))
CALL CSV_ADD(ROW, 'SW_DIR_ROAD',   DMT%XSW_DIR_ROAD(KICELL))
CALL CSV_ADD(ROW, 'SW_SKY_ROAD',   DMT%XSW_SKY_ROAD(KICELL))
CALL CSV_ADD(ROW, 'SW_WALL_ROAD',  DMT%XSW_WALL_ROAD(KICELL))
CALL CSV_ADD(ROW, 'SW_TOT_ROAD',   DMT%XSW_TOT_ROAD(KICELL))
CALL CSV_ADD(ROW, 'SUN_FRAC_ROAD', DMT%XSUN_FRAC_ROAD(KICELL))
CALL CSV_ADD(ROW, 'MRT_F_SKY',     DMT%XMRT_F_SKY(KICELL))
CALL CSV_ADD(ROW, 'MRT_F_WALL',    DMT%XMRT_F_WALL(KICELL))
CALL CSV_ADD(ROW, 'MRT_F_ROAD',    DMT%XMRT_F_ROAD(KICELL))
CALL CSV_ADD(ROW, 'MRT_SW_DIR',    DMT%XMRT_SW_DIR(KICELL))
CALL CSV_ADD(ROW, 'MRT_SW_SKY',    DMT%XMRT_SW_SKY(KICELL))
CALL CSV_ADD(ROW, 'MRT_SW_WALL',   DMT%XMRT_SW_WALL(KICELL))
CALL CSV_ADD(ROW, 'MRT_SW_ROAD',   DMT%XMRT_SW_ROAD(KICELL))
CALL CSV_ADD(ROW, 'MRT_LW_SKY',    DMT%XMRT_LW_SKY(KICELL))
CALL CSV_ADD(ROW, 'MRT_LW_WALL',   DMT%XMRT_LW_WALL(KICELL))
CALL CSV_ADD(ROW, 'MRT_LW_ROAD',   DMT%XMRT_LW_ROAD(KICELL))
!* companion of the road values (same body, same formula, no walls)
CALL CSV_ADD(ROW, 'MRT_ROOF',      DMT%XMRT_ROOF(KICELL))
CALL CSV_ADD(ROW, 'SW_DIR_ROOF',   DMT%XSW_DIR_ROOF(KICELL))
CALL CSV_ADD(ROW, 'SW_SKY_ROOF',   DMT%XSW_SKY_ROOF(KICELL))
CALL CSV_ADD(ROW, 'SW_TOT_ROOF',   DMT%XSW_TOT_ROOF(KICELL))
CALL CSV_ADD(ROW, 'TI_BLD', BSTATE%XTI_BLD(KICELL))
CALL CSV_ADD(ROW, 'Q_CANYON', TSTATE%XQ_CANYON(KICELL))
CALL CSV_ADD(ROW, 'P_CANYON', FORC%XPS(KICELL))
CALL CSV_ADD(ROW, 'U_CANYON', DMT%XWIND_CANYON(KICELL))
CALL CSV_ADD(ROW, 'U_CAN_PED', DMT%XU_CAN_PED(KICELL))
CALL CSV_ADD(ROW, 'U_CAN_10M', DMT%XU_CAN_10M(KICELL))
CALL CSV_ADD(ROW, 'H_TOWN', DMT%XH_TOWN(KICELL))
CALL CSV_ADD(ROW, 'LE_TOWN', DMT%XLE_TOWN(KICELL))
CALL CSV_ADD(ROW, 'RN_TOWN', DMT%XRN_TOWN(KICELL))
IF (TOPTS%CBEM == 'BEM') THEN
  CALL CSV_ADD(ROW, 'HVAC_COOL', DMT%XHVAC_COOL(KICELL))
  CALL CSV_ADD(ROW, 'HVAC_HEAT', DMT%XHVAC_HEAT(KICELL))
END IF
IF (TOPTS%LSOLAR_PANEL) THEN
  CALL CSV_ADD(ROW, 'SOLAR_PROD', DMT%XSOLAR_PROD(KICELL))
END IF
CALL CSV_ADD(ROW, 'WIND_TOP', DMT%XWIND_TOP(KICELL))
CALL CSV_ADD(ROW, 'USTAR_TOWN', DMT%XUSTAR_TOWN(KICELL))
CALL CSV_ADD(ROW, 'ALB_TOWN', DMT%XALB_SO(KICELL))
CALL CSV_ADD(ROW, 'EMIS_TOWN', DMT%XEMIS_TOWN(KICELL))
CALL CSV_ADD(ROW, 'Z0_TOWN', DMT%XZ0_TOWN(KICELL))
CALL CSV_ADD(ROW, 'Z0_TOWN_NEUTRAL', DMT%XZ0_TOWN_NEUTRAL(KICELL))
CALL CSV_ADD(ROW, 'Z0_TOWN_S', DMT%XZ0_TOWN_S(KICELL))
CALL CSV_ADD(ROW, 'Z0_TOWN_NEUTRAL_FALLBACK', DMT%XZ0_TOWN_NEUTRAL_FALLBACK(KICELL))
CALL CSV_ADD(ROW, 'ZD_TOWN', DMT%XZD_TOWN(KICELL))
CALL CSV_ADD(ROW, 'ZD_TOWN_NEUTRAL', DMT%XZD_TOWN_NEUTRAL(KICELL))
CALL CSV_ADD(ROW, 'PCD_ROAD_CAN', DMT%CAN%PCD_ROAD(KICELL))
CALL CSV_ADD(ROW, 'PCDN_ROAD_CAN', DMT%CAN%PCDN_ROAD(KICELL))
CALL CSV_ADD(ROW, 'PRI_ROAD_CAN', DMT%CAN%PRI_ROAD(KICELL))
CALL CSV_ADD(ROW, 'ZZ0H_ROAD_CAN', DMT%CAN%ZZ0H_ROAD(KICELL))
CALL CSV_ADD(ROW, 'PAC_ROAD_ATM', DMT%ATM%PAC_ROAD(KICELL))
CALL CSV_ADD(ROW, 'PCH_ROAD_ATM', DMT%ATM%PCH_ROAD(KICELL))
CALL CSV_ADD(ROW, 'PCD_ROAD_ATM', DMT%ATM%PCD_ROAD(KICELL))
CALL CSV_ADD(ROW, 'PCDN_ROAD_ATM', DMT%ATM%PCDN_ROAD(KICELL))
CALL CSV_ADD(ROW, 'PRI_ROAD_ATM', DMT%ATM%PRI_ROAD(KICELL))
CALL CSV_ADD(ROW, 'ZZ0H_ROAD_ATM', DMT%ATM%ZZ0H_ROAD(KICELL))
CALL CSV_ADD(ROW, 'PCDN_GARDEN_CAN', DMT%CAN%PCDN_GARDEN(KICELL))
CALL CSV_ADD(ROW, 'PRI_GARDEN_CAN', DMT%CAN%PRI_GARDEN(KICELL))
CALL CSV_ADD(ROW, 'ZZ0H_GARDEN_CAN', DMT%CAN%ZZ0H_GARDEN(KICELL))
CALL CSV_ADD(ROW, 'PAC_GARDEN_ATM', DMT%ATM%PAC_GARDEN(KICELL))
CALL CSV_ADD(ROW, 'PCDN_GARDEN_ATM', DMT%ATM%PCDN_GARDEN(KICELL))
CALL CSV_ADD(ROW, 'PRI_GARDEN_ATM', DMT%ATM%PRI_GARDEN(KICELL))
CALL CSV_ADD(ROW, 'ZZ0H_GARDEN_ATM', DMT%ATM%ZZ0H_GARDEN(KICELL))
CALL CSV_ADD(ROW, 'PAC_ROAD_CAN', DMT%CAN%PAC_ROAD(KICELL))
CALL CSV_ADD(ROW, 'PCH_ROAD_CAN', DMT%CAN%PCH_ROAD(KICELL))
CALL CSV_ADD(ROW, 'PCD_GARDEN_CAN', DMT%CAN%PCD_GARDEN(KICELL))
CALL CSV_ADD(ROW, 'PCH_GARDEN_CAN', DMT%CAN%PCH_GARDEN(KICELL))
CALL CSV_ADD(ROW, 'PCD_GARDEN_ATM', DMT%ATM%PCD_GARDEN(KICELL))
CALL CSV_ADD(ROW, 'PCH_GARDEN_ATM', DMT%ATM%PCH_GARDEN(KICELL))
CALL CSV_ADD(ROW, 'H_ROAD_CAN', DMT%CAN%PH_ROAD(KICELL))
CALL CSV_ADD(ROW, 'LE_ROAD_CAN', DMT%CAN%PLE_ROAD(KICELL))
CALL CSV_ADD(ROW, 'H_ROAD_ATM', DMT%ATM%PH_ROAD(KICELL))
CALL CSV_ADD(ROW, 'LE_ROAD_ATM', DMT%ATM%PLE_ROAD(KICELL))
CALL CSV_ADD(ROW, 'H_ROAD', DMT%XPH_ROAD(KICELL))
CALL CSV_ADD(ROW, 'LE_ROAD', DMT%XPLE_ROAD(KICELL))
CALL CSV_ADD(ROW, 'PAC_ROAD_WAT', DMT%CAN%PAC_ROAD_WAT(KICELL))
CALL CSV_ADD(ROW, 'PAC_ROAD_ATM_WAT', DMT%ATM%PAC_ROAD_WAT(KICELL))
CALL CSV_ADD(ROW, 'PDN_RD', DMT%XPDN_RD(KICELL))
CALL CSV_ADD(ROW, 'LE_ROAD_WAT', DMT%XLE_ROAD_WAT(KICELL))
CALL CSV_ADD(ROW, 'LE_ROAD_SNOW', DMT%XLE_ROAD_SNOW(KICELL))
CALL CSV_ADD(ROW, 'WS_ROAD', TSTATE%XWS_ROAD(KICELL))
CALL CSV_ADD(ROW, 'AHF_TRAFFIC', DMT%XAHF_TRAFFIC_NOW(KICELL))
CALL CSV_ADD(ROW, 'H_WASTE', DMT%XH_WASTE(KICELL))
CALL CSV_ADD(ROW, 'LE_WASTE', DMT%XLE_WASTE(KICELL))
CALL CSV_ADD(ROW, 'GFLUX_TOWN', DMT%XGFLUX_TOWN(KICELL))
CALL CSV_ADD(ROW, 'T_CAN0', DMT%XPT_CAN0(KICELL))
CALL CSV_ADD(ROW, 'T_CAN1', DMT%XPT_CAN1(KICELL))
CALL CSV_ADD(ROW, 'PHI_CAN1', DMT%XPPHI_CAN1(KICELL))
CALL CSV_ADD(ROW, 'WSNOW_RD', TSTATE%TSNOW_ROAD%WSNOW(1,1))
CALL CSV_ADD(ROW, 'TSNOW_RD', TSTATE%TSNOW_ROAD%T(1,1))
CALL CSV_ADD(ROW, 'PDN_RF', DMT%XPDN_RF(KICELL))
CALL CSV_ADD(ROW, 'LE_ROOF_WAT', DMT%XLE_ROOF_WAT(KICELL))
CALL CSV_ADD(ROW, 'LE_ROOF_SNOW', DMT%XLE_ROOF_SNOW(KICELL))
CALL CSV_ADD(ROW, 'WS_ROOF', TSTATE%XWS_ROOF(KICELL))
CALL CSV_ADD(ROW, 'WSNOW_RF', TSTATE%TSNOW_ROOF%WSNOW(1,1))
CALL CSV_ADD(ROW, 'TS_GARDEN', DMT%XTS_GARDEN(KICELL))
CALL CSV_ADD(ROW, 'RN_GARDEN', DMT%XRN_GARDEN(KICELL))
CALL CSV_ADD(ROW, 'H_GARDEN', DMT%XH_GARDEN(KICELL))
CALL CSV_ADD(ROW, 'LE_GARDEN', DMT%XLE_GARDEN(KICELL))
CALL CSV_ADD(ROW, 'EVAP_GARDEN', DMT%XEVAP_GARDEN(KICELL))
CALL CSV_ADD(ROW, 'QSAT_GARDEN', DMT%XQSAT_GARDEN(KICELL))
CALL CSV_ADD(ROW, 'PHU_GARDEN', DMT%XPHU_GARDEN(KICELL))
CALL CSV_ADD(ROW, 'PAC_GARDEN', DMT%CAN%PAC_GARDEN(KICELL))
CALL CSV_ADD(ROW, 'H_GARDEN_CAN', DMT%CAN%H_GARDEN(KICELL))
CALL CSV_ADD(ROW, 'H_GARDEN_ATM', DMT%ATM%H_GARDEN(KICELL))
CALL CSV_ADD(ROW, 'LE_GARDEN_CAN', DMT%CAN%LE_GARDEN(KICELL))
CALL CSV_ADD(ROW, 'LE_GARDEN_ATM', DMT%ATM%LE_GARDEN(KICELL))
CALL CSV_ADD(ROW, 'TS_GREENROOF', DMT%XTS_GREENROOF(KICELL))
CALL CSV_ADD(ROW, 'RN_GREENROOF', DMT%XRN_GREENROOF(KICELL))
CALL CSV_ADD(ROW, 'H_GREENROOF', DMT%XH_GREENROOF(KICELL))
CALL CSV_ADD(ROW, 'LE_GREENROOF', DMT%XLE_GREENROOF(KICELL))
CALL CSV_ADD(ROW, 'EVAP_GREENROOF', DMT%XEVAP_GREENROOF(KICELL))
CALL CSV_ADD(ROW, 'QSAT_GREENROOF', DMT%XQSAT_GREENROOF(KICELL))
CALL CSV_ADD(ROW, 'PHU_GREENROOF', DMT%XPHU_GREENROOF(KICELL))
CALL CSV_ADD(ROW, 'PAC_GREENROOF', DMT%XPAC_GREENROOF(KICELL))
CALL CSV_ADD(ROW, 'PAC_GREENROOF_ATM', DMT%XPAC_GREENROOF_ATM(KICELL))
CALL CSV_ADD(ROW, 'PCD_GREENROOF_ATM', DMT%XPCD_GREENROOF_ATM(KICELL))
CALL CSV_ADD(ROW, 'PCDN_GREENROOF_ATM', DMT%XPCDN_GREENROOF_ATM(KICELL))
CALL CSV_ADD(ROW, 'PCH_GREENROOF_ATM', DMT%XPCH_GREENROOF_ATM(KICELL))
CALL CSV_ADD(ROW, 'PRI_GREENROOF_ATM', DMT%XPRI_GREENROOF_ATM(KICELL))
CALL CSV_ADD(ROW, 'ZZ0H_GREENROOF_ATM', DMT%XZZ0H_GREENROOF_ATM(KICELL))
!
END SUBROUTINE TEB_LOG_DIAGNOSTICS
!
SUBROUTINE TEB_LOG_EMIT (KIBLOCK, DMT, TOPTS, TSTATE, BSTATE, FORC, teb_year, teb_month, teb_day, &
                         teb_hour_seconds, t, qv, ps, rho, u, v, prr_con, prs_con, prr_gsp, prs_gsp, &
                         prg_gsp, lwd_s, swdir_s, swdifd_s, KHOST_CELL)
! Write one complete sample per matching file. Each file acquires its
! own column count when the first sample reaches the output cadence.
!
!* 0.1 Arguments
INTEGER, INTENT(IN)                  :: KIBLOCK       ! Host block number
INTEGER, OPTIONAL, INTENT(IN)        :: KHOST_CELL    ! Host position, omitted for a full window
TYPE(DIAG_MISC_TEB_t), INTENT(INOUT) :: DMT           ! Diagnostics for the active window
TYPE(TEB_OPTIONS_t), INTENT(IN)      :: TOPTS         ! BEM and solar panel selections
TYPE(TEB_t), INTENT(INOUT)           :: TSTATE        ! Surface and canyon state
TYPE(BEM_t), INTENT(INOUT)           :: BSTATE        ! Building state
TYPE(TEB_FORCING_t), INTENT(IN)      :: FORC          ! Forcing at the output time
INTEGER, INTENT(IN)                  :: teb_year      ! UTC year of the output sample
INTEGER, INTENT(IN)                  :: teb_month     ! Calendar month (1 to 12)
INTEGER, INTENT(IN)                  :: teb_day       ! Day of the month
REAL, INTENT(IN)                     :: teb_hour_seconds(:)  ! Seconds since midnight UTC at index 1
! Forcing for this column is at index 1. The offline drivers pass all
! rain and snow through PRR_CON and PRS_CON. The three grid-scale inputs
! remain in the public interface and do not enter these CSV fields.
REAL, INTENT(IN)                     :: t(:)          ! Air temperature (K)
REAL, INTENT(IN)                     :: qv(:)         ! Specific humidity (kg/kg)
REAL, INTENT(IN)                     :: ps(:)         ! Surface pressure (Pa)
REAL, INTENT(IN)                     :: rho(:)        ! Air density (kg/m3)
REAL, INTENT(IN)                     :: u(:)          ! Zonal wind (m/s)
REAL, INTENT(IN)                     :: v(:)          ! Meridional wind (m/s)
REAL, INTENT(IN)                     :: prr_con(:)    ! Convective rain rate (kg/m2/s)
REAL, INTENT(IN)                     :: prs_con(:)    ! Convective snow rate (kg/m2/s)
REAL, INTENT(IN)                     :: prr_gsp(:)    ! Grid-scale rain rate (kg/m2/s)
REAL, INTENT(IN)                     :: prs_gsp(:)    ! Grid-scale snow rate (kg/m2/s)
REAL, INTENT(IN)                     :: prg_gsp(:)    ! Grid-scale graupel rate (kg/m2/s)
REAL, INTENT(IN)                     :: lwd_s(:)      ! Downward longwave radiation (W/m2)
REAL, INTENT(IN)                     :: swdir_s(:)    ! Direct shortwave radiation (W/m2)
REAL, INTENT(IN)                     :: swdifd_s(:)   ! Diffuse shortwave radiation (W/m2)
!
!* 0.2 Local variables
TYPE(CSV_ROW_t) :: ROW          ! Scratch space reused across selected files
INTEGER         :: J            ! File slot in the block and point filter
INTEGER         :: KDATA_CELL   ! Index in the active model window
INTEGER         :: KFILE_CELL   ! Stable cell ID after any host permutation
REAL            :: ZFORC_WIND   ! Wind speed (m/s)
REAL            :: ZFORC_DIR    ! Selected wind azimuth (degrees) or XUNDEF
!
!* 1. Match the host cell to a file before accessing the model arrays.
IF (.NOT. ALLOCATED(TEB_LOG_UNITS)) RETURN
DO J = 1, SIZE(TEB_LOG_BLOCK)
  IF (TEB_LOG_BLOCK(J) /= KIBLOCK .OR. TEB_LOG_UNITS(J) == -1) CYCLE
  KDATA_CELL = TEB_LOG_POINT(J)
  IF (PRESENT(KHOST_CELL)) THEN
    KFILE_CELL = KHOST_CELL
    IF (ALLOCATED(TEB_LOG_POINT_IDS) .AND. NTEB_LOG_ID_BLOCK == KIBLOCK) THEN
      IF (KHOST_CELL < 1 .OR. KHOST_CELL > SIZE(TEB_LOG_POINT_IDS)) &
        ERROR STOP 'TEB_LOG: host cell outside ID map'
      KFILE_CELL = TEB_LOG_POINT_IDS(KHOST_CELL)
    END IF
    IF (TEB_LOG_POINT(J) /= KFILE_CELL) CYCLE
    KDATA_CELL = 1
  END IF
  !
  !* 2. Append solar geometry and forcing after the model diagnostics.
  CALL CSV_BEGIN(ROW, CSV_TIMESTAMP(teb_year, teb_month, teb_day, teb_hour_seconds(1)), NTEB_LOG_COLS(J))
  CALL TEB_LOG_DIAGNOSTICS(DMT, TOPTS, TSTATE, BSTATE, FORC, KDATA_CELL, ROW)
  CALL CSV_ADD(ROW, 'SOLAR_ZENITH', FORC%XZENITH(1) * 180. / XPI)
  CALL CSV_ADD(ROW, 'SOLAR_ELEV', 90. - FORC%XZENITH(1) * 180. / XPI)
  CALL CSV_ADD(ROW, 'SOLAR_AZIM', MOD(FORC%XAZIM(1) * 180. / XPI + 360., 360.))
  ZFORC_WIND = SQRT(U(1)**2 + V(1)**2)
  IF (LTEB_LOG_WIND_FROM) THEN
    IF (U(1) == 0. .AND. V(1) == 0.) THEN
      ZFORC_DIR = XUNDEF
    ELSE
      ZFORC_DIR = MODULO(180. + ATAN2(U(1), V(1))*180./XPI, 360.)
    END IF
  ELSE
    ZFORC_DIR = MOD(ATAN2(U(1), V(1))*180./XPI + 360., 360.)
  END IF
  CALL CSV_ADD(ROW, 'Forc_TA', T(1))
  CALL CSV_ADD(ROW, 'Forc_QA', QV(1)*RHO(1))
  CALL CSV_ADD(ROW, 'Forc_QV', QV(1))
  CALL CSV_ADD(ROW, 'Forc_U', U(1))
  CALL CSV_ADD(ROW, 'Forc_V', V(1))
  CALL CSV_ADD(ROW, 'Forc_WIND', ZFORC_WIND)
  CALL CSV_ADD(ROW, 'Forc_DIR', ZFORC_DIR)
  CALL CSV_ADD(ROW, 'Forc_PS', PS(1))
  CALL CSV_ADD(ROW, 'Forc_RHOA', RHO(1))
  CALL CSV_ADD(ROW, 'Forc_RAIN', PRR_CON(1))
  CALL CSV_ADD(ROW, 'Forc_SNOW', PRS_CON(1))
  CALL CSV_ADD(ROW, 'Forc_LW', LWD_S(1))
  CALL CSV_ADD(ROW, 'Forc_DIR_SW', SWDIR_S(1))
  CALL CSV_ADD(ROW, 'Forc_SCA_SW', SWDIFD_S(1))
  !
  !* 3. The file slot is already known, including its header state.
  CALL CSV_WRITE(TEB_LOG_UNITS(J), ROW, NTEB_LOG_COLS(J))
  IF (ROW%lheader .AND. .NOT. LTEB_LOG_EMITTED) THEN
    WRITE(*,*) '  Output columns: ', TRIM(ROW%header)
    LTEB_LOG_EMITTED = .TRUE.
  END IF
END DO
!
END SUBROUTINE TEB_LOG_EMIT

!
END MODULE TEB_LOG
