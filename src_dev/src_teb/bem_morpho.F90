!SFX_LIC Copyright 1994-2014 CNRS, Meteo-France and Universite Paul Sabatier
!SFX_LIC This is part of the SURFEX software governed by the CeCILL-C licence
!SFX_LIC version 1. See LICENSE, CeCILL-C_V1-en.txt and CeCILL-C_V1-fr.txt  
!SFX_LIC for details. version 1.
!#####################################################################
SUBROUTINE BEM_MORPHO(TPARAMS, BPARAMS)
!#####################################################################
!
!!**** *BEM_MORPHO 
!!
!!    PURPOSE
!!    -------
!!    Calculate the opaque wall and glazing areas, number of floors,
!!    internal mass area and indoor view factors. Preserve all inputs.
!!
!!**  METHOD
!!    ------
!!    Limit the nominal storey height locally for the floor count. The
!!    floor and roof see each other only in a single-storey building.
!!
!!    AUTHOR
!!    ------
!!      G. Pigeon   *Meteo France*
!!
!!    MODIFICATIONS
!!    -------------
!!      Original    10/2011
!!      TEB-MSU development
!!      10/2026 -- mvarentsov
!!        Separate static TEB/BEM parameters from prognostic state and pass the
!!        parameter/state containers explicitly.
!!      12/2026 -- mvarentsov
!!        Derive geometry in the host containers without changing inputs.
!-------------------------------------------------------------------------------
!
!*       0.    DECLARATIONS
!              ------------
!
USE MODD_TEB_PARAMS_n, ONLY : TEB_PARAMS_t
USE MODD_BEM_PARAMS_n, ONLY : BEM_PARAMS_t
IMPLICIT NONE
!
!*       0.1   Declarations of arguments
!              -------------------------
!
TYPE(TEB_PARAMS_t), INTENT(INOUT) :: TPARAMS  ! Set opaque wall area per unit footprint
TYPE(BEM_PARAMS_t), INTENT(INOUT) :: BPARAMS  ! Set indoor geometry and view factors
!
!*       0.2   Declarations of local variables
!
REAL, DIMENSION(SIZE(TPARAMS%XBLD)) :: ZFLOOR_HEIGHT  ! Effective storey height (m)
REAL, DIMENSION(SIZE(TPARAMS%XBLD)) :: ZF_AUX2        ! Auxiliary view factor (-)
!
!------------------------------------------------------------------------------
!
!*       1.    Floor count, relative surface areas and view factors
!              ---------------------------------------------------
!
ZFLOOR_HEIGHT(:)       = MIN(TPARAMS%XBLD_HEIGHT(:), MAX(2.5, BPARAMS%XFLOOR_HEIGHT(:)))
BPARAMS%XN_FLOOR(:)    = FLOAT(NINT(TPARAMS%XBLD_HEIGHT(:) / ZFLOOR_HEIGHT(:)))
TPARAMS%XWALL_O_BLD(:) = TPARAMS%XWALL_O_HOR(:) * (1. - BPARAMS%XGR(:)) / TPARAMS%XBLD(:)
BPARAMS%XGLAZ_O_BLD(:) = TPARAMS%XWALL_O_HOR(:) * BPARAMS%XGR(:) / TPARAMS%XBLD(:)

WHERE(BPARAMS%XN_FLOOR > 1.5)
  !* more than 1 floor level -> the floor and the roof don't see each other
  !
  !           ROOF
  !  |---------------------|
  !  |                     |
  !  |                     |
  !  |        MASS         |
  !  |---------------------|
  !  |---------------------|
  !  |        MASS         |
  !  |                     |
  !  |                     |
  !  |        FLOOR        |
  !  |---------------------|
  !
  BPARAMS%XMASS_O_BLD(:) = 2 * (BPARAMS%XN_FLOOR(:) - 1.)                      ! [m2(mass)/m2(bld)]
  BPARAMS%XFLOOR_HW_RATIO(:) = TPARAMS%XWALL_O_HOR(:) / BPARAMS%XN_FLOOR(:) / TPARAMS%XBLD(:) / 2.
  !
  BPARAMS%XF_FLOOR_MASS(:) = (BPARAMS%XFLOOR_HW_RATIO(:)**2 + 1.)**0.5  - BPARAMS%XFLOOR_HW_RATIO(:)
  BPARAMS%XF_FLOOR_WALL(:) = (1. - BPARAMS%XF_FLOOR_MASS(:)) * (1. - BPARAMS%XGR(:))
  BPARAMS%XF_FLOOR_WIN (:) = (1. - BPARAMS%XF_FLOOR_MASS(:)) * BPARAMS%XGR(:)
  BPARAMS%XF_FLOOR_ROOF(:) = 0.  ! no rad interaction between floor and roof
  !
  ZF_AUX2      (:) = (1. - BPARAMS%XF_FLOOR_MASS(:)) / BPARAMS%XFLOOR_HW_RATIO(:)
  !
  BPARAMS%XF_WALL_FLOOR(:) = ZF_AUX2(:) / ( 2.*BPARAMS%XN_FLOOR(:) )
  BPARAMS%XF_WALL_MASS (:) = BPARAMS%XF_WALL_FLOOR(:) * (2.*BPARAMS%XN_FLOOR(:)-2.) 
  BPARAMS%XF_WALL_WIN  (:) = (1. - ZF_AUX2(:)) * BPARAMS%XGR(:)
  !
  BPARAMS%XF_WIN_FLOOR(:) = BPARAMS%XF_WALL_FLOOR(:)
  BPARAMS%XF_WIN_MASS (:) = BPARAMS%XF_WALL_MASS (:)
  BPARAMS%XF_WIN_WALL (:) = (1. - BPARAMS%XF_WIN_FLOOR(:) * 2. - BPARAMS%XF_WIN_MASS(:) ) * (1. - BPARAMS%XGR(:))
  BPARAMS%XF_WIN_WIN  (:) = (1. - BPARAMS%XF_WIN_FLOOR(:) * 2. - BPARAMS%XF_WIN_MASS(:) ) * BPARAMS%XGR(:)
  !
  BPARAMS%XF_MASS_FLOOR(:) = BPARAMS%XF_FLOOR_MASS(:) / BPARAMS%XMASS_O_BLD(:)
  BPARAMS%XF_MASS_WALL (:) = TPARAMS%XWALL_O_BLD(:) * BPARAMS%XF_WALL_MASS(:) / BPARAMS%XMASS_O_BLD(:)
  BPARAMS%XF_MASS_WIN  (:) = BPARAMS%XGLAZ_O_BLD (:) * BPARAMS%XF_WIN_MASS(:)  / BPARAMS%XMASS_O_BLD(:)
ELSE WHERE
  !* 1 floor level -> no mass view factors ; roof and floor see each other
  !
  !           ROOF
  !  |---------------------|
  !  |                     |
  !  |                     |
  !  |        FLOOR        |
  !  |---------------------|
  !
  BPARAMS%XMASS_O_BLD(:) = 0.
  BPARAMS%XFLOOR_HW_RATIO(:) = TPARAMS%XWALL_O_HOR(:) / TPARAMS%XBLD(:) / 2.
  !
  BPARAMS%XF_FLOOR_ROOF(:) = (BPARAMS%XFLOOR_HW_RATIO(:)**2 + 1.)**0.5  - BPARAMS%XFLOOR_HW_RATIO(:)
  BPARAMS%XF_FLOOR_MASS(:) = 0.
  BPARAMS%XF_FLOOR_WALL(:) = (1. - BPARAMS%XF_FLOOR_ROOF(:)) * (1. - BPARAMS%XGR(:))
  BPARAMS%XF_FLOOR_WIN (:) = (1. - BPARAMS%XF_FLOOR_ROOF(:)) * BPARAMS%XGR(:)
  !
  ZF_AUX2      (:) = (1. - BPARAMS%XF_FLOOR_ROOF(:)) / BPARAMS%XFLOOR_HW_RATIO(:)
  !
  BPARAMS%XF_WALL_FLOOR(:) = ZF_AUX2(:) / 2.
  BPARAMS%XF_WALL_MASS (:) = 0.
  BPARAMS%XF_WALL_WIN  (:) = (1. - ZF_AUX2(:)) * BPARAMS%XGR(:)
  !
  BPARAMS%XF_WIN_FLOOR(:) = BPARAMS%XF_WALL_FLOOR(:)
  BPARAMS%XF_WIN_MASS (:) = 0.
  BPARAMS%XF_WIN_WALL (:) = (1. - BPARAMS%XF_WIN_FLOOR(:) * 2. - BPARAMS%XF_WIN_MASS(:) ) * (1. - BPARAMS%XGR(:))
  BPARAMS%XF_WIN_WIN  (:) = (1. - BPARAMS%XF_WIN_FLOOR(:) * 2. - BPARAMS%XF_WIN_MASS(:) ) * BPARAMS%XGR(:)
  !
  BPARAMS%XF_MASS_FLOOR(:) = 0.
  BPARAMS%XF_MASS_WALL (:) = 0.
  BPARAMS%XF_MASS_WIN  (:) = 0.
END WHERE
!
END SUBROUTINE BEM_MORPHO
!-------------------------------------------------------------------------------
