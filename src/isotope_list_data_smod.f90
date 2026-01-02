Submodule ( isotope_list_data_mod ) isotope_list_data_smod
!
  Use kind_parameters_mod
!
  Implicit None
!
Contains
!
  Module Procedure Isotope_List_Flag
!
    Integer(KIND=ikind) :: i
!
    If ( ILD%il_flag ) Then
       Allocate ( ILD%zil_flag(OD%IIN:OD%IN) )
       ILD%zil_flag = .false.
       Do i = 1, ILD%il_num
          ILD%zil_flag(ILD%iso_list(i)) = .true.
       End Do
    End If
!
  End Procedure Isotope_List_Flag
!
  Module Procedure Isotope_Convert
!
    Integer(KIND=ikind)                :: i, j
    Logical, Allocatable, Dimension(:) :: trigger
!
    Allocate ( trigger(OD%IIN:OD%IN) )
!
    ILD%num_iso = 0_ikind
    Do i = OD%IIN, OD%IN
       trigger(i) = .false.
       Do j = OD%IIE, OD%IE
          If ( OD%F(j,i) .gt. OD%Fmin ) Then
             trigger(i) = .true.
          End If
       End Do
       If ( trigger(i) ) Then
          ILD%num_iso = ILD%num_iso + 1_ikind
       End If
    End Do
!
    Allocate ( ILD%Z(ILD%num_iso), ILD%A(ILD%num_iso), ILD%AZ(ILD%num_iso) )
!
    j = 0_ikind
    Do i = OD%IIN, OD%IN
       If ( trigger(i) ) Then
          j = j + 1_ikind
          ILD%Z(j)  = OD%Z(i)
          ILD%A(j)  = OD%A(i)
          ILD%AZ(j) = i
       End If
    End Do
!
    Deallocate ( trigger )
!
    Allocate ( ILD%ZA(ILD%num_iso) )
!
    Do j = 1, ILD%num_iso
!
       Write ( ILD%ZA(j), '(I2.2,I3.3)' ) ILD%Z(j), ILD%A(j)
!
       If ( ILD%ZA(j) .eq. '00000' ) Then
          ILD%ZA(j) = '  E  '
       End If
!
       If ( ILD%ZA(j) .eq. '00001' ) Then
          ILD%ZA(j) = '  N  '
       End If
!
       If ( ILD%ZA(j) .eq. '01001' ) Then
          ILD%ZA(j) = '  H  '
       End If
!
       If ( ILD%ZA(j) .eq. '02004' ) Then
          ILD%ZA(j) = '  A  '
       End If
!
    End Do
!
  End Procedure Isotope_Convert
!
End Submodule isotope_list_data_smod
