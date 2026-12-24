!SFX_LIC TEB/SURFEX interfaces are distributed under the CeCILL-C licence.
!!****  MODULE TEB_MAPS - Host-owned maps of outdoor and building inputs
!!
!!    PURPOSE
!!    -------
!!    Register inputs by namelist key, reserve contiguous data columns
!!    and supply local rows to the active TEB column. Invalid layouts and
!!    unresolved requests terminate the run with a diagnostic.
!!
!!**  METHOD
!!    ------
!!    Use the same field order as the configuration reader. Resolve names
!!    only during setup. A block may use one common input row or one per
!!    cell. Maps always use the original host row, including gaps in the
!!    urban mask. No host arrays are retained by the physics workspace.
!!
!!    MODIFICATIONS
!!    -------------
!!      TEB-MSU development
!!      12/2026 -- mvarentsov
!!        Register and apply spatial input maps for coupled block calls.
!-------------------------------------------------------------------------------
MODULE TEB_MAPS
USE TEB_PARAMS_IO, ONLY: TEB_INPUT_INFO, TEB_APPLY_INPUT_MAPS
USE TEB_NAMELIST_LITERALS, ONLY: lower
USE MODD_TEB_OPTION_n, ONLY: TEB_OPTIONS_t
USE MODD_BEM_OPTION_n, ONLY: BEM_OPTIONS_t
USE MODD_TEB_PARAMS_n, ONLY: TEB_PARAMS_INP_t
USE MODD_BEM_PARAMS_n, ONLY: BEM_PARAMS_INP_t
USE MODD_SURF_PAR, ONLY: XUNDEF
IMPLICIT NONE
PRIVATE
PUBLIC :: TEB_MAPS_t
!
TYPE TEB_MAPS_t
  INTEGER              :: NCOLS = 0    ! Total number of registered data columns
  INTEGER, ALLOCATABLE :: NSTART(:)     ! First column per input key, zero when absent
  INTEGER, ALLOCATABLE :: NCOUNT(:)     ! One or the profile length, zero when absent
  REAL, ALLOCATABLE    :: XDATA(:,:)    ! Host cell by column, in namelist units
  INTEGER, PRIVATE     :: NLAYERS(3)=0  ! Roof, road and wall extents at registration
CONTAINS
  PROCEDURE :: INIT          => maps_init
  PROCEDURE :: REGISTER      => maps_register
  PROCEDURE :: ALLOCATE_DATA => maps_allocate_data
  PROCEDURE :: CHECK         => maps_check
  PROCEDURE :: APPLY         => maps_apply
  PROCEDURE :: FINALIZE      => maps_finalize
END TYPE TEB_MAPS_t
!
CONTAINS

!-------------------------------------------------------------------------------
SUBROUTINE maps_init(this,topts)
! Start a new registration, discarding any previous layout and local data.
CLASS(TEB_MAPS_t), INTENT(OUT)  :: this      ! Empty tables in the reader's field order
TYPE(TEB_OPTIONS_t), INTENT(IN) :: topts     ! Current material dimensions
CHARACTER(LEN=32), ALLOCATABLE  :: keys(:)   ! Transient namelist names
CHARACTER(LEN=12), ALLOCATABLE  :: forms(:)  ! Scalar, cell or profile forms
INTEGER, ALLOCATABLE            :: widths(:) ! Full profile lengths
!
this%NLAYERS=[topts%NROOF_LAYER,topts%NROAD_LAYER,topts%NWALL_LAYER]
IF(ANY(this%NLAYERS<1) .OR. topts%NFLOOR_LAYER/=5) ERROR STOP 'TEB_MAPS: invalid layer counts'
CALL TEB_INPUT_INFO(topts,keys,forms,widths)
ALLOCATE(this%NSTART(SIZE(keys)),this%NCOUNT(SIZE(keys)),SOURCE=0)
END SUBROUTINE maps_init

!-------------------------------------------------------------------------------
SUBROUTINE maps_register(this,key,ncols,first)
! Register one map before allocation. The host uses the returned column,
! never the library's internal field index. A profile may be uniform.
!
!*    0.1   Arguments
!
CLASS(TEB_MAPS_t), INTENT(INOUT) :: this  ! Append a span without moving earlier registrations
CHARACTER(LEN=*), INTENT(IN)     :: key   ! Case-insensitive parameter key without subscripts
INTEGER, INTENT(IN)              :: ncols ! One or the full layer or direction count
INTEGER, INTENT(OUT)             :: first ! First one-based column of the new span
!
!*    0.2   Local variables
!
TYPE(TEB_OPTIONS_t)             :: dims      ! Only layer counts are used during inspection
CHARACTER(LEN=32), ALLOCATABLE  :: keys(:)   ! Ordered keys for this library
CHARACTER(LEN=12), ALLOCATABLE  :: forms(:)  ! Input forms
INTEGER, ALLOCATABLE            :: widths(:) ! Number of components in a complete profile
INTEGER, ALLOCATABLE            :: links(:)  ! Zero if excluded, otherwise same or competing key
INTEGER                         :: k         ! Position of this key in the common traversal
!
IF(.NOT.ALLOCATED(this%NSTART)) ERROR STOP 'TEB_MAPS: call INIT before REGISTER'
IF(ALLOCATED(this%XDATA)) ERROR STOP 'TEB_MAPS: cannot register after ALLOCATE_DATA'
dims%NROOF_LAYER=this%NLAYERS(1)
dims%NROAD_LAYER=this%NLAYERS(2)
dims%NWALL_LAYER=this%NLAYERS(3)
dims%NFLOOR_LAYER=5
CALL TEB_INPUT_INFO(dims,keys,forms,widths,links)
k=FINDLOC(keys,lower(TRIM(ADJUSTL(key))),DIM=1)
IF(k==0) CALL reject('unknown parameter')
IF(links(k)==0) CALL reject('parameter does not support maps')
IF(this%NSTART(k)/=0) CALL reject('duplicate registration')
IF(this%NSTART(links(k))/=0) CALL reject('conflicts with '//TRIM(keys(links(k))))
IF(ncols/=1 .AND. ncols/=widths(k)) THEN
  WRITE(*,'(A,I0,A,I0)') 'TEB_MAPS: '//TRIM(key)//': invalid map width ',ncols,', expected 1 or ',widths(k)
  ERROR STOP 1
END IF
IF(ncols>HUGE(first)-this%NCOLS) CALL reject('too many columns')
first=this%NCOLS+1
this%NSTART(k)=first
this%NCOUNT(k)=ncols
this%NCOLS=this%NCOLS+ncols
!
CONTAINS
  SUBROUTINE reject(reason)
  CHARACTER(LEN=*), INTENT(IN) :: reason ! Failed registration rule
  WRITE(*,'(A)') 'TEB_MAPS: '//TRIM(key)//': '//reason
  ERROR STOP 1
  END SUBROUTINE reject
END SUBROUTINE maps_register

!-------------------------------------------------------------------------------
SUBROUTINE maps_allocate_data(this,nvec)
! Seal the layout. Repeating the call resizes and clears the data only.
CLASS(TEB_MAPS_t), INTENT(INOUT) :: this ! Preserve all registered column numbers
INTEGER, INTENT(IN)              :: nvec ! Original host block size including nonurban cells
!
IF(.NOT.ALLOCATED(this%NSTART)) ERROR STOP 'TEB_MAPS: call INIT before ALLOCATE_DATA'
IF(nvec<1) ERROR STOP 'TEB_MAPS: nvec must be positive'
IF(ALLOCATED(this%XDATA)) DEALLOCATE(this%XDATA)
ALLOCATE(this%XDATA(nvec,this%NCOLS),SOURCE=XUNDEF)
END SUBROUTINE maps_allocate_data

!-------------------------------------------------------------------------------
SUBROUTINE maps_check(this,nvec,topts)
! Check storage once per block, without accessing masked or unused data.
CLASS(TEB_MAPS_t), INTENT(IN)   :: this  ! Registered layout and local block
INTEGER, INTENT(IN)             :: nvec  ! Expected number of host rows
TYPE(TEB_OPTIONS_t), INTENT(IN) :: topts ! Material dimensions of this call
!
IF(.NOT.ALLOCATED(this%NSTART) .OR. .NOT.ALLOCATED(this%NCOUNT)) ERROR STOP 'TEB_INTERFACE: TMAPS requires INIT'
IF(ANY(this%NLAYERS/=[topts%NROOF_LAYER,topts%NROAD_LAYER,topts%NWALL_LAYER])) &
  ERROR STOP 'TEB_INTERFACE: TMAPS layer counts differ from TOPTS'
IF(SIZE(this%NSTART)/=SIZE(this%NCOUNT) .OR. LBOUND(this%NSTART,1)/=1 .OR. LBOUND(this%NCOUNT,1)/=1) &
  ERROR STOP 'TEB_INTERFACE: invalid TMAPS index tables'
! Missing fields or data are errors only when actually requested by a cell.
IF(.NOT.ALLOCATED(this%XDATA)) RETURN
IF(ANY(SHAPE(this%XDATA)/=[nvec,this%NCOLS]) .OR. ANY(LBOUND(this%XDATA)/=1)) &
  ERROR STOP 'TEB_INTERFACE: invalid TMAPS%XDATA dimensions'
END SUBROUTINE maps_check

!-------------------------------------------------------------------------------
SUBROUTINE maps_apply(this,block,cell,topts,bopts,tparams,bparams)
! Substitute one active host row into a one-cell copy after the block check.
CLASS(TEB_MAPS_t), INTENT(IN)         :: this    ! Read-only external maps
INTEGER, INTENT(IN)                   :: block   ! Host block number for diagnostics
INTEGER, INTENT(IN)                   :: cell    ! Original host row
TYPE(TEB_OPTIONS_t), INTENT(IN)       :: topts   ! Common TEB switches
TYPE(BEM_OPTIONS_t), INTENT(IN)       :: bopts   ! Common HVAC switches
TYPE(TEB_PARAMS_INP_t), INTENT(INOUT) :: tparams ! Resolve requests and geometric FAI, keep fixed inputs
TYPE(BEM_PARAMS_INP_t), INTENT(INOUT) :: bparams ! Resolve requests, keep initial conditions and fixed inputs
!
! An unallocated XDATA is absent for the optional, assumed-shape dummy.
CALL TEB_APPLY_INPUT_MAPS(block,cell,topts,bopts,tparams,bparams,this%NSTART,this%NCOUNT,this%XDATA)
END SUBROUTINE maps_apply

!-------------------------------------------------------------------------------
SUBROUTINE maps_finalize(this)
! Drop the layout and data. Repeated finalization is safe.
CLASS(TEB_MAPS_t), INTENT(OUT) :: this ! Automatic deallocation and component initialization on entry
END SUBROUTINE maps_finalize
END MODULE TEB_MAPS
