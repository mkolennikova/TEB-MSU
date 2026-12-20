!SFX_LIC TEB/SURFEX interfaces are distributed under the CeCILL-C licence.
!!    MODIFICATIONS
!!    -------------
!!      TEB-MSU development
!!      12/2026 -- OpenAI Codex
!!        Share the wall area index and isotropic offline FAI default.
!-------------------------------------------------------------------------------
MODULE TEB_GEOMETRY
IMPLICIT NONE
PRIVATE
PUBLIC :: TEB_WALL_AREA_INDEX, TEB_DEFAULT_FAI

CONTAINS

PURE REAL FUNCTION TEB_WALL_AREA_INDEX(PHW_RATIO, PBLD_FRAC) RESULT(PWAI)
! Area of both canyon walls per horizontal area of the urban tile.
REAL, INTENT(IN) :: PHW_RATIO, PBLD_FRAC

PWAI = 2. * PHW_RATIO * (1. - PBLD_FRAC)
END FUNCTION TEB_WALL_AREA_INDEX

PURE REAL FUNCTION TEB_DEFAULT_FAI(PHW_RATIO, PBLD_FRAC, PPI) RESULT(PFAI)
! Uniform canyon orientations give the same projection in all eight sectors.
REAL, INTENT(IN) :: PHW_RATIO, PBLD_FRAC, PPI

PFAI = TEB_WALL_AREA_INDEX(PHW_RATIO, PBLD_FRAC) / PPI
END FUNCTION TEB_DEFAULT_FAI

END MODULE TEB_GEOMETRY
