Submodule ( count_data_mod ) count_data_smod
!
  Use kind_parameters_mod
!
  Implicit None
!
Contains
!
  Module Procedure Create_Count_Data
!
    Integer(KIND=ikind) :: i, j, k, indx_start, indx_end, offset
!
    indx_start = -3_ikind
    indx_end   = 10_ikind
    offset     = 1_ikind - indx_start
!
    CD%Number_Count = indx_end - indx_start + 1
!
    Allocate ( CD%CE(CD%Number_Count), CD%C(CD%Number_Count,OD%IIN:OD%IN) )
    CD%CE = 0.0_rkind
    CD%C = 0_ikind
!
    Do i = 1, CD%Number_Count
       CD%CE(i) = 10.0_rkind ** (i-offset)
    End Do
!
    Do k = OD%IIN, OD%IN
       Do i = 2, CD%Number_Count
          Do j = OD%IIE, OD%IE
             If ( OD%A(k) .eq. 0_ikind ) Then
                If ( OD%E(j) .lt. CD%CE(i)  .and.  OD%E(j) .ge. CD%CE(i-1) ) Then
                   CD%C(i,k) = CD%C(i,k) + 1_ikind
                End If
             Else
                If ( OD%E(j)*OD%A(k) .lt. CD%CE(i)  .and.  OD%E(j)*OD%A(k) .ge. CD%CE(i-1) ) Then
                   CD%C(i,k) = CD%C(i,k) + 1_ikind
                End If
             End If
          End Do
       End Do
    End Do
!
  End Procedure Create_Count_Data
!
End Submodule count_data_smod
