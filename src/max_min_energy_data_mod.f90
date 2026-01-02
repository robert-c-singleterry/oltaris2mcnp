Module max_min_energy_data_mod
!
  Use kind_parameters_mod
!
  Implicit None
!
  Private
  Public :: Max_Min_Energy_Data
!
!********************************************************************************
! Defined Types
!  Max_Min_Energies
!
!     CEMINz0  - Minimum cutoffenergy for Z=0 or neutrons   (default=0.0d0)
!     CEMINz1  - Minimum cutoff energy for Z=1 or protons    (default=1.0d0)
!     CEMINz2  - Minimum cutoff energy for Z=2 or alphas     (default=1.0d0)
!     CEMINhi  - Minimum cutoff energy for Z>2 or heavy ions (default=1.0d0)
!     CEMINep  - Minimum cutoff energy for electrons, photons, pions, kaons, etc... (default=1.0d-3)
!
!     EMINz0  - Minimum source energy for Z=0 or neutrons   (default=0.0d0)
!     EMINz1  - Minimum source energy for Z=1 or protons    (default=1.0d0)
!     EMINz2  - Minimum source energy for Z=2 or alphas     (default=1.0d0)
!     EMINhi  - Minimum source energy for Z>2 or heavy ions (default=1.0d0)
!     EMINep  - Minimum source energy for electrons, photons, pions, kaons, etc... (default=1.0d-3)
!
!     EMAX    - the maximum energy per nucleon allowed by LAQGSM - 1 TeV/nucleon = 1.0d6
!********************************************************************************
!
  Type Max_Min_Energy_Data
     Real(KIND=rkind) :: CEMINz0, CEMINz1, CEMINz2, CEMINhi, CEMINep
     Real(KIND=rkind) :: EMINz0,  EMINz1,  EMINz2,  EMINhi,  EMINep
     Real(KIND=rkind) :: EMAX
  End Type Max_Min_Energy_Data
!
End Module max_min_energy_data_mod
