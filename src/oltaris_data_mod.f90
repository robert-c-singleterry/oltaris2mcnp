Module oltaris_data_mod
!
  Use kind_parameters_mod
!
  Implicit None
!
  Private
  Public :: OLTARIS_Data
!
  Type OLTARIS_Data
     Integer(KIND=ikind)                              :: IIE, IE, IIN, IN
     Integer(KIND=ikind), Allocatable ,Dimension(:)   :: A, Z
     Real(KIND=rkind)                                 :: Fmin
     Real(KIND=rkind),    Allocatable ,Dimension(:)   :: E
     Real(KIND=rkind),    Allocatable ,Dimension(:,:) :: F, logF, EE, logE
     Character(LEN=1024), Allocatable, Dimension(:)   :: Isotope
     Logical                                          :: GCR, SPE
  Contains
    Procedure :: Read_OLTARIS_Data
  End Type OLTARIS_Data
!
  Interface
     Module Subroutine Read_OLTARIS_Data ( OD )
       Implicit None
       Class ( OLTARIS_Data ) ,Intent(out) :: OD
     End Subroutine Read_OLTARIS_Data
  End Interface
!
End Module oltaris_data_mod
