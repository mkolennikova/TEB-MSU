!SFX_LIC TEB/SURFEX interfaces are distributed under the CeCILL-C licence.
!!****  *TEB_GEOMETRY*
!!
!!    PURPOSE
!!    -------
!     Derive wall and frontal area indices from the geometry of one
!     urban tile. Both areas refer to the full horizontal tile area.
!
!!    MODIFICATIONS
!!    -------------
!!      TEB-MSU development
!!      12/2026 -- mvarentsov
!!        Share the wall area index and isotropic offline FAI default.
!-------------------------------------------------------------------------------
MODULE TEB_GEOMETRY
IMPLICIT NONE
PRIVATE
PUBLIC :: TEB_WALL_AREA_INDEX, TEB_DEFAULT_FAI

CONTAINS

!-------------------------------------------------------------------------------
PURE REAL FUNCTION TEB_WALL_AREA_INDEX(PHW_RATIO, PBLD_FRAC) RESULT(PWAI)
!
!!    PURPOSE
!!    -------
!     Return the wall area index (WAI) for a canyon with two walls.
!     The canyon occupies the part of the tile outside the buildings.
!
!*    0.1   Arguments and result
!
REAL, INTENT(IN) :: PHW_RATIO  ! Canyon height divided by canyon width (-)
REAL, INTENT(IN) :: PBLD_FRAC  ! Building footprint fraction of the tile (-)
!
!     PWAI   Area of both walls per unit tile area (-)

PWAI = 2. * PHW_RATIO * (1. - PBLD_FRAC)
END FUNCTION TEB_WALL_AREA_INDEX

!-------------------------------------------------------------------------------
PURE REAL FUNCTION TEB_DEFAULT_FAI(PHW_RATIO, PBLD_FRAC, PPI) RESULT(PFAI)
!
!!    PURPOSE
!!    -------
!     Supply the offline frontal area index (FAI) when teb_fai is absent.
!
!!**  METHOD
!!    ------
!     For uniformly distributed canyon orientations, the mean projected
!     area of the windward wall is WAI / pi per unit tile area. The caller
!     uses this scalar for all eight wind sectors.
!
!*    0.1   Arguments and result
!
REAL, INTENT(IN) :: PHW_RATIO  ! Canyon height divided by canyon width (-)
REAL, INTENT(IN) :: PBLD_FRAC  ! Building footprint fraction of the tile (-)
REAL, INTENT(IN) :: PPI        ! Value of pi from the caller (-)
!
!     PFAI   Frontal area per unit tile area (-)

PFAI = TEB_WALL_AREA_INDEX(PHW_RATIO, PBLD_FRAC) / PPI
END FUNCTION TEB_DEFAULT_FAI

END MODULE TEB_GEOMETRY
