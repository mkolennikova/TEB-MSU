!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
! Copyright 1998-2013 Meteo-France
! This is part of the TEB software governed by the CeCILL-C licence version 1.
! See LICENCE, CeCILL-C_V1-en.txt and CeCILL-C_V1-fr.txt for details.
! http://www.cecill.info/licences/Licence_CeCILL-C_V1-en.txt
! http://www.cecill.info/licences/Licence_CeCILL-C_V1-fr.txt
! The CeCILL-C licence is compatible with L-GPL
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!     ##########################
      MODULE MODD_PROXI_SVAT_PAR
!     ##########################
!
!!****  *MODD_PROXI_SVAT_PAR* - fixed parameters of the TEB surface
!!                              vegetation proxies (directory src_proxi_SVAT)
!!
!!    PURPOSE
!!    -------
!
!     Supply the two nominal momentum roughness lengths used when
!     allocating TEB_PARAMS_INP_t. Each block owns its surface parameters.
!
!!**  IMPLICIT ARGUMENTS
!!    ------------------
!!      None
!!
!!    REFERENCE
!!    ---------
!!
!!    AUTHOR
!!    ------
!!      TEB-MSU
!!
!!    MODIFICATIONS
!!    -------------
!!      TEB-MSU development
!!      09/2026 -- mvarentsov
!!        Create the shared parameter module for configurable garden/greenroof
!!        properties, humidity and scalar roughness.
!!      12/2026 -- mvarentsov
!!        Move thermal roughness defaults to the model options.
!!        Transfer the two configurable humidities to the TEB input block.
!-------------------------------------------------------------------------------
!
!*       0.   DECLARATIONS
!             ------------
!
IMPLICIT NONE
!
!-------------------------------------------------------------------------------
!*       0.1  Defaults for urb_z0_gdn and urb_z0_grf
!             --------------------------------------
!
REAL, PARAMETER :: XZ0_GD = 0.10  ! Garden momentum roughness length (m)
REAL, PARAMETER :: XZ0_GR = 0.01  ! Green roof momentum roughness length (m)
!
!-------------------------------------------------------------------------------
!
END MODULE MODD_PROXI_SVAT_PAR
