Module isotope_list_data_mod
!
  Use kind_parameters_mod
  Use oltaris_data_mod
!
  Implicit None
!
  Private
  Public :: Isotope_List_Data
!
  Type Isotope_List_Data
     Integer(KIND=ikind)                            :: il_num, num_iso
     Logical                                        :: il_flag
     Integer(KIND=ikind), Allocatable ,Dimension(:) :: iso_list, A, Z, AZ
     Character(LEN=5),    Allocatable ,Dimension(:) :: ZA
     Logical,             Allocatable ,Dimension(:) :: zil_flag
  Contains
     Procedure :: Isotope_List_Flag, Isotope_Convert
  End Type Isotope_List_Data
!
  Interface
!
     Module Subroutine Isotope_List_Flag ( ILD, OD )
       Implicit None
       Class ( Isotope_List_Data ), Intent(inout) :: ILD
       Type  ( OLTARIS_Data ),      Intent(in)    :: OD
     End Subroutine Isotope_List_Flag
!
     Module Subroutine Isotope_Convert ( ILD, OD )
       Implicit None
       Class ( Isotope_List_Data ), Intent(inout) :: ILD
       Type  ( OLTARIS_Data ),      Intent(in)    :: OD
     End Subroutine Isotope_Convert
!
  End Interface
!
End Module isotope_list_data_mod
