Module mcnp_data_mod
!
  Use kind_parameters_mod
  Use max_min_energy_data_mod
  Use oltaris_data_mod
  Use isotope_list_data_mod
!
  Implicit None
!
  Private
  Public :: MCNP_Data
!
  Type MCNP_Data
     Integer(KIND=ikind)                              :: MAXPTS
     Integer(KIND=ikind), Allocatable ,Dimension(:)   :: PTS
     Real(KIND=rkind)                                 :: r
     Real(KIND=rkind),    Allocatable ,Dimension(:,:) :: E, DE, logE, F, logF
     Logical                                          :: Slab, Sphere
  Contains
     Procedure :: MCNP_Energy, MCNP_Flux
  End type MCNP_Data
!
  Interface
!
     Module Subroutine MCNP_Energy ( MD, BINS, MME, ILD, OD )
       Implicit None
       Class ( MCNP_Data ),           Intent(inout) :: MD
       Integer(KIND=ikind),           Intent(in)    :: BINS
       Type  ( Max_Min_Energy_Data ), Intent(inout) :: MME
       Type  ( Isotope_List_Data ),   Intent(in)    :: ILD
       Type  ( OLTARIS_Data ),        Intent(in)    :: OD
     End Subroutine MCNP_Energy
!
     Module Subroutine MCNP_Flux ( MD, ILD, OD )
       Class ( MCNP_Data )           ,Intent(inout) :: MD
       Type  ( Isotope_List_Data )   ,Intent(in)    :: ILD
       Type  ( OLTARIS_Data )        ,Intent(in)    :: OD
     End Subroutine MCNP_Flux
!
  End Interface
!
End Module mcnp_data_mod
