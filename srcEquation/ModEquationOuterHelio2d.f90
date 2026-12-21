!  Copyright (C) 2002 Regents of the University of Michigan
!  portions used with permission
!  For more information, see http://csem.engin.umich.edu/tools/swmf
module ModVarIndexes

   use ModExtraVariables

   implicit none

   save

  character (len=*), parameter :: &
       NameEquationFile = "ModEquationOuterHelio2d.f90"

   ! This equation module contains the standard MHD equations + 2 neutrals
   character (len=*), parameter :: &
       NameEquation = 'MHD and two neutrals'

   ! Number of variables without energy:
   integer, parameter :: nVar = 18

   ! 1 ion fluid and 2 neutral fluids
   integer, parameter :: nFluid    = 3
   integer, parameter :: nIonFluid = 1
   logical, parameter :: IsMhd     = .true.
   real               :: MassFluid_I(nFluid) = [ 1.0, 1.0, 1.0 ]

   character (len=3), parameter :: &
        NameFluid_I(nFluid) = ['Ion', 'Neu', 'Ne2']

   ! Named indexes for State_VGB and other variables
   ! These indexes should go subsequently, from 1 to nVar+nFluid.
   ! The energies are handled as an extra variable, so that we can use
   ! both conservative and non-conservative scheme and switch between  them.
   integer, parameter :: &
        Rho_       =  1,              SWHRho_   = 1, &
        Pu3Rho_    =  1, &
        RhoUx_     =  2, Ux_ = 2,     SWHRhoUx_ = 2, SWHUx_ = 2, &
        Pu3RhoUx_  =  2, Pu3Ux_ = 2, &
        RhoUy_     =  3, Uy_ = 3,     SWHRhoUy_ = 3, SWHUy_ = 3, &
        Pu3RhoUy_  =  3, Pu3Uy_ = 3, &
        RhoUz_     =  4, Uz_ = 4,     SWHRhoUz_ = 4, SWHUz_ = 4, &
        Pu3RhoUz_  =  4, Pu3Uz_ = 4, &
        Bx_        =  5, &
        By_        =  6, &
        Bz_        =  7, &
        p_         =  8,              SWHP_  = 8, &
        Pu3P_      =  8, &
        NeuRho_    =  9,              &
        NeuRhoUx_  = 10, NeuUx_ = 10, &
        NeuRhoUy_  = 11, NeuUy_ = 11, &
        NeuRhoUz_  = 12, NeuUz_ = 12, &
        NeuP_      = 13,              &
        Ne2Rho_    = 14, &
        Ne2RhoUx_  = 15, Ne2Ux_ = 15, &
        Ne2RhoUy_  = 16, Ne2Uy_ = 16, &
        Ne2RhoUz_  = 17, Ne2Uz_ = 17, &
        Ne2P_      = 18, &
        Energy_    = nVar+1,          SWHEnergy_ = nVar+1, &
        Pu3Energy_ = nVar+1, &
        NeuEnergy_ = nVar+2, &
        Ne2Energy_ = nVar+3

   ! This allows to calculate RhoUx_ as RhoU_+x_ and so on.
   integer, parameter :: U_ = Ux_ - 1, RhoU_ = RhoUx_-1, B_ = Bx_-1

   ! These arrays are useful for multifluid
   integer, parameter :: &
        iRho_I(nFluid)   &
        = [Rho_,   NeuRho_,    Ne2Rho_  ], &
        iRhoUx_I(nFluid) &
        = [RhoUx_, NeuRhoUx_,  Ne2RhoUx_], &
        iRhoUy_I(nFluid) &
        = [RhoUy_, NeuRhoUy_,  Ne2RhoUy_], &
        iRhoUz_I(nFluid) &
        = [RhoUz_, NeuRhoUz_,  Ne2RhoUz_], &
        iP_I(nFluid)     &
        = [p_, NeuP_, Ne2P_]

   ! The default values for the state variables:
   ! Variables which are physically positive should be set to 1,
   ! variables that can be positive or negative should be set to 0:
   real, parameter :: DefaultState_V(nVar+nFluid) = [ &
        1.0, & ! Rho_
        0.0, & ! RhoUx_
        0.0, & ! RhoUy_
        0.0, & ! RhoUz_
        0.0, & ! Bx_
        0.0, & ! By_
        0.0, & ! Bz_
        1.0, & ! p_
        1.0, & ! NeuRho_
        0.0, & ! NeuRhoUx_
        0.0, & ! NeuRhoUy_
        0.0, & ! NeuRhoUz_
        1.0, & ! NeuP_
        1.0, & ! Ne2Rho_
        0.0, & ! Ne2RhoUx_
        0.0, & ! Ne2RhoUy_
        0.0, & ! Ne2RhoUz_
        1.0, & ! Ne2P_
        1.0, & ! Energy_
        1.0, & ! NeuEnergy_
        1.0 ] ! Ne2Energy_

   ! The names of the variables used in i/o
   character(len=6) :: NameVar_V(nVar+nFluid) = [ &
        'Rho   ', & ! Rho_
        'Mx    ', & ! RhoUx_
        'My    ', & ! RhoUy_
        'Mz    ', & ! RhoUz_
        'Bx    ', & ! Bx_
        'By    ', & ! By_
        'Bz    ', & ! Bz_
        'p     ', & ! p_
        'NeuRho', & ! NeuRho_
        'NeuMx ', & ! NeuRhoUx_
        'NeuMy ', & ! NeuRhoUy_
        'NeuMz ', & ! NeuRhoUz_
        'NeuP  ', & ! NeuP_
        'Ne2Rho', & ! Ne2Rho_
        'Ne2Mx ', & ! Ne2RhoUx_
        'Ne2My ', & ! Ne2RhoUy_
        'Ne2Mz ', & ! Ne2RhoUz_
        'Ne2P  ', & ! Ne2P_
        'e     ', & ! Energy_
        'NeuE  ', & ! NeuEnergy_
        'Ne2E  ' ] ! Ne2Energy_

   ! There are no extra scalars
   integer, parameter :: ScalarFirst_ = 2, ScalarLast_ = 1

end module ModVarIndexes
!==============================================================================
