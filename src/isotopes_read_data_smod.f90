Submodule ( isotopes_read_data_mod ) isotopes_read_data_smod
!
  Implicit None
!
Contains
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Read_Isotopes
!
     Use string_data_mod
!
     Integer(KIND=ikind)                 :: i, j, ij, a
     Integer(KIND=ikind), Dimension(0:5) :: spaces
     Character(LEN=1024)                 :: line, ws_line, ctype
     Type ( String_Data )                :: SD
!
!****************************************************************************************************
! Read the start and end number of isotopes
!****************************************************************************************************
!
     Read ( unit=LU, fmt=* ) OD%IIN, OD%IN
!
!****************************************************************************************************
! Allocate Variables
!****************************************************************************************************
!
     Allocate ( OD%A      (OD%IIN:OD%IN), source=0_ikind )
     Allocate ( OD%Z      (OD%IIN:OD%IN), source=0_ikind )
     Allocate ( OD%Isotope(OD%IIN:OD%IN) )
     OD%Isotope = 'not defined'
!
!****************************************************************************************************
! Initialize the counter
!****************************************************************************************************
!
     ij = OD%IIN
!
!****************************************************************************************************
! Read the complete lines with 5 isotopes each
!****************************************************************************************************
!
     Do i = 1_ikind, OD%IN / 5_ikind
!
        Read ( unit=LU, fmt='(a)' ) line
!
        If ( Type .eq. 0 ) Then
!
           ws_line = SD%White_Space ( line )
           spaces(0) = 0_ikind
           Do j = 1_ikind, 4_ikind
              spaces(j) = spaces(j-1_ikind) + index ( ws_line ( spaces(j-1_ikind)+1_ikind : len_trim(ws_line) ), ' ' )
           End Do
           spaces(5) = len_trim(ws_line) + 1_ikind
           Do j = 1_ikind, 5_ikind
              OD%Isotope(ij) = ws_line ( spaces(j-1_ikind)+1_ikind : spaces(j)-1_ikind )
              Call ID%Convert_Name_AZ ( ij, OD )
              ij = ij + 1_ikind
           End Do
!
        Else If ( Type .eq. 1 ) Then
!
           Do j = 1_ikind, 5_ikind
              a = (j-1_ikind)*15_ikind + 7_ikind
              Read (line(a         : a+2_ikind),         '(i3)') OD%A(ij)
              Read (line(a+5_ikind : a+5_ikind+2_ikind), '(i3)') OD%Z(ij)
              Call ID%Convert_AZ_Name ( ij, OD )
              ij = ij + 1_ikind
           End Do
!
        Else
!
           Write ( ctype, '(i0)' ) Type
           Error Stop "The read type is not 0 or 1 but is: " // trim(ctype)
!
        End If
!
     End Do
!
!****************************************************************************************************
! Read the last incomplete line (if it exists)
!****************************************************************************************************
!
     Read ( unit=LU, fmt='(a)', end=1 ) line
     If ( len_trim(line) .ne. 0 ) Then
!
        If ( Type .eq. 0 ) Then
!
           ws_line = SD%White_Space ( line )
           spaces(0) = 0_ikind
           Do j = 1_ikind, mod(OD%IN,5_ikind) - 1_ikind
              spaces(j) = spaces(j-1_ikind) + index ( ws_line ( spaces(j-1_ikind)+1_ikind : len_trim(ws_line) ), ' ' )
           End Do
           spaces(mod(OD%IN,5_ikind)) = len_trim(ws_line) + 1_ikind
           Do j = 1_ikind, mod(OD%IN,5_ikind)
              OD%Isotope(ij) = ws_line ( spaces(j-1_ikind)+1_ikind : spaces(j)-1_ikind )
              Call ID%Convert_Name_AZ ( ij, OD )
              ij = ij + 1_ikind
           End Do
!
        Else If ( Type .eq. 1 ) Then
!
           Do j = 1_ikind, mod(OD%IN,5_ikind)
              a = (j-1_ikind)*15_ikind + 7_ikind
              Read (line(a         : a+2_ikind),         '(i3)') OD%A(ij)
              Read (line(a+5_ikind : a+5_ikind+2_ikind), '(i3)') OD%Z(ij)
              Call ID%Convert_AZ_Name ( ij, OD )
              ij = ij + 1_ikind
           End Do
!
        End If
!
     End If
!
!****************************************************************************************************
! End of isotope read
!****************************************************************************************************
!
1    Continue
!
  End Procedure Read_Isotopes
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Convert_Name_AZ
     Character(LEN=8) :: ctype
     If      ( OD%IN .eq. 6  ) Then
        OD%A(indx) = A_59(indx)
        OD%Z(indx) = Z_59(indx)
     Else If ( OD%IN .eq. 59 ) Then
        OD%A(indx) = A_59(indx)
        OD%Z(indx) = Z_59(indx)
     Else If ( OD%IN .eq. 135 ) Then
        OD%A(indx) = A_135(indx)
        OD%Z(indx) = Z_135(indx)
     Else
        Write ( ctype, '(i0)' ) OD%IN
        Error Stop "Convert_Name_AZ: The number of GCR isotopes is not 59 or 135 but is " // trim(ctype)
     End If
  End Procedure Convert_Name_AZ
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Convert_AZ_Name
     Character(LEN=8) :: ctype
     If      ( OD%IN .eq. 6  ) Then
        OD%Isotope(indx) = N_59(indx)
     Else If ( OD%IN .eq. 59 ) Then
        OD%Isotope(indx) = N_59(indx)
     Else If ( OD%IN .eq. 135 ) Then
        OD%Isotope(indx) = N_135(indx)
     Else
        Write ( ctype, '(i0)' ) OD%IN
        Error Stop "Convert_AZ_Name: The number of GCR isotopes is not 59 or 135 but is " // trim(ctype)
     End If        
  End Procedure Convert_AZ_Name
!
End Submodule isotopes_read_data_smod
