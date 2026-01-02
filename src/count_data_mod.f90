Module count_data_mod
!
  Use kind_parameters_mod
  Use oltaris_data_mod
!
  Implicit None
!
  Private
  Public :: Count_Data
!
  Type Count_Data
     Integer(KIND=ikind)                              :: Number_Count
     Integer(KIND=ikind) ,Allocatable ,Dimension(:,:) :: C
     Real(KIND=rkind)    ,Allocatable ,Dimension(:)   :: CE
  Contains
     Procedure :: Create_Count_Data
  End Type Count_Data
!
  Interface
     Module Subroutine Create_Count_Data ( CD, OD )
       Implicit None
       Class ( Count_Data )   ,Intent(out) :: CD
       Type  ( OLTARIS_Data ) ,Intent(in)  :: OD
     End Subroutine Create_Count_Data
  End Interface
!
End Module count_data_mod
