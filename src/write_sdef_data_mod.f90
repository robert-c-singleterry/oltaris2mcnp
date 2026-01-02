Module write_sdef_data_mod
!
  Use kind_parameters_mod
  Use max_min_energy_data_mod
  Use oltaris_data_mod
  Use isotope_list_data_mod
  Use mcnp_data_mod
!
  Implicit None
!
  Private
  Public :: SDEF_Data
!
  Type SDEF_Data
     Integer(KIND=ikind)                              :: INDX
     Real(KIND=rkind)                                 :: SA, SAWGT
     Real(KIND=rkind),    Allocatable, Dimension(:)   :: ABUN, ABUND, WGT
     Real(KIND=rkind),    Allocatable, Dimension(:,:) :: BUND, TMP
     Logical                                          :: analog, model, flat_bias, flux_bias, energy_bias
  Contains
     Procedure, Public :: SDEF_Setup, Write_SDEF, Write_PHYS
  End type SDEF_Data
!
  Interface
!
     Module Subroutine SDEF_Setup ( SD, OD, ILD, MD )
       Implicit None
       Class ( SDEF_Data ),         Intent(inout) :: SD
       Type  ( OLTARIS_Data ),      Intent(in)    :: OD
       Type  ( Isotope_List_Data ), Intent(in)    :: ILD
       Type  ( MCNP_Data ),         Intent(in)    :: MD
     End Subroutine SDEF_Setup
!
     Module Subroutine Write_SDEF ( SD, OD, ILD, MD, BINS, tCEMIN, tEMIN, tEMAX )!
       Implicit None
       Class ( SDEF_Data ),         Intent(inout) :: SD
       Type  ( OLTARIS_Data ),      Intent(in)    :: OD
       Type  ( Isotope_List_Data ), Intent(in)    :: ILD
       Type  ( MCNP_Data ),         Intent(in)    :: MD
       Integer(KIND=ikind),         Intent(in)    :: BINS
       Real(KIND=rkind),            Intent(in)    :: tCEMIN, tEMIN, tEMAX
     End Subroutine Write_SDEF
!
     Module Subroutine Write_PHYS ( SD, MME, OD, ILD, MD )
       Implicit None
       Class ( SDEF_Data ),           Intent(inout) :: SD
       Type  ( Max_Min_Energy_Data ), Intent(in)    :: MME
       Type  ( OLTARIS_Data ),        Intent(in)    :: OD
       Type  ( Isotope_List_Data ),   Intent(in)    :: ILD
       Type  ( MCNP_Data ),           Intent(in)    :: MD
     End Subroutine Write_PHYS
!
  End Interface
!
End Module write_sdef_data_mod
