Submodule ( oltaris_data_mod ) oltaris_data_smod
!
  Use kind_parameters_mod
!
  Implicit None
!
Contains
!
  Module Procedure Read_OLTARIS_Data
!
!********************************************************************************
!********************************************************************************
!
     Use isotopes_read_data_mod
!
!********************************************************************************
!********************************************************************************
!
    Integer(KIND=ikind)        :: LU, IIE, IE, IIN, IN, IJ, i, j, a
    Character(LEN=1024)        :: line
    Logical                    :: efile, ifile, bfile, ofile
    Type ( Isotope_Read_Data ) :: ID
!
!********************************************************************************
! Inquire whether 
! 1) isotopes.dat/energy.dat/bc.dat
! 2) oltaris.dat
! exists and then read in appropriately
!********************************************************************************
!
    Inquire ( file='energy.dat',   exist=efile )
    Inquire ( file='isotopes.dat', exist=ifile )
    Inquire ( file='bc.dat',       exist=bfile )
!
    If ( efile .and. ifile  .and. bfile ) Then
!
!********************************************************************************
! Read in the OLTARIS A/Z pairs
!********************************************************************************
!
       Open ( newunit=LU, file='isotopes.dat', status='old' )
       Read ( unit=LU, fmt=* ) OD%IIN, OD%IN
       Allocate ( OD%A(OD%IIN:OD%IN), OD%Z(OD%IIN:OD%IN) )
       Read ( unit=LU, fmt=* ) OD%A
       Read ( unit=LU, fmt=* ) OD%Z
       Close ( unit=LU )
!
!********************************************************************************
! Read in the OLTARIS interpolation energies (MeV/n)
!********************************************************************************
!
       Open ( newunit=LU, file='energy.dat', status='old' )
       Read ( unit=LU, fmt=* ) OD%IIE, OD%IE
       Allocate ( OD%E(OD%IIE-1:OD%IE) )
       Read ( unit=LU, fmt=* ) OD%E(OD%IIE:OD%IE)
       OD%E(OD%IIE-1) = 0.0_rkind
       Close ( unit=LU )
!
!********************************************************************************
! Read in the OLTARIS output boundary condition 
!     Flux: #/cm^2-(MeV/n)-<time>
!********************************************************************************
!
       Open ( newunit=LU, file='bc.dat', status='old' )
       Read ( unit=LU, fmt=* ) IIE, IE, IIN, IN
!
       If ( OD%IIE .ne. IIE  .or.  OD%IE .ne. IE ) Then
          Write (*,*) 'bc.dat does not match energy.dat'
          Write (*,*) '  IIE and IE =', OD%IIE, IIE, OD%IE, IE
          Stop 'ABORT Program in Read_OLTARIS_Data'
       End If
!
       If ( IN .gt. 6_ikind ) Then
          OD%GCR = .true.
          OD%SPE = .false.
       Else
          OD%GCR = .false.
          OD%SPE = .true.
       End If
!
       If ( OD%GCR  .and.  ( OD%IIN .ne. IIN  .or.  OD%IN .ne. IN ) ) Then
          Write (*,*) 'bc.dat does not match isotopes.dat'
          Write (*,*) '  IIN and IN =', OD%IIN, IIN, OD%IN, IN
          Stop 'ABORT Program in Read_OLTARIS_Data'
       Else If ( OD%SPE ) Then
          OD%IN = 6_ikind
       End If
!
       Allocate ( OD%F(OD%IIE:OD%IE,OD%IIN:OD%IN) )
       Read ( unit=LU, fmt=* ) OD%F
       Close ( unit=LU )
!
    Else
!
!********************************************************************************
! Read the OLTARIS Formatted output
!********************************************************************************
!
       Inquire ( file='oltaris.dat', exist=ofile )
!
       If ( ofile ) Then
!
          Open ( newunit=LU, file='oltaris.dat', status='old' )
          Do
             Read ( unit=LU, fmt='(a)', end=1000 ) line
             If ( line(04:35) .eq. 'Energy array dimensions and data' ) Then
                Read ( unit=LU, fmt=* ) OD%IIE, OD%IE
                Allocate ( OD%E(OD%IIE-1:OD%IE) )
                Read ( unit=LU, fmt=* ) OD%E(OD%IIE:OD%IE)
                OD%E(OD%IIE-1) = 0.0_rkind
             Else If ( line(04:37) .eq. 'Particle array dimensions and data' ) Then
                Call ID%Read_Isotopes ( OD, 0, LU )
             Else If ( line(04:42) .eq. 'Atomic Number Array dimensions and data' ) Then
                Call ID%Read_Isotopes ( OD, 1, LU )
             Else If ( line(04:28) .eq. 'array dimensions and data' ) Then
                Read ( unit=LU, fmt=* ) IIE, IE, IIN, IN
                If ( IN .gt. 6_ikind ) Then
                   OD%GCR = .true.
                   OD%SPE = .false.
                Else
                   OD%GCR = .false.
                   OD%SPE = .true.
                End If
                If ( OD%IIE .ne. IIE  .or.  OD%IE .ne. IE ) Then
                   Write (*,*) 'Energy and Data do not match'
                   Write (*,*) '  IIE and IE =', OD%IIE, IIE, OD%IE, IE
                   Stop 'ABORT Program in Read_OLTARIS_Data'
                End If
                If ( OD%GCR  .and.  ( OD%IIN .ne. IIN  .or.  OD%IN .ne. IN ) ) Then
                   Write (*,*) 'Isotope and Data do not match for GCR'
                   Write (*,*) '  IIN and IN =', OD%IIN, IIN, OD%IN, IN
                   Stop 'ABORT Program in Read_OLTARIS_Data'
                Else If ( OD%SPE ) Then
                   OD%IN = 6_ikind
                End If
                Allocate ( OD%F(OD%IIE:OD%IE,OD%IIN:OD%IN) )
                Read ( unit=LU, fmt=* ) OD%F
             End If
          End Do
!
1000      Continue
!
       Else
!
          Error Stop "No  energy.dat/isotopes.dat/bc.dat  or  oltaris.dat  file exists"
!
       End If
!
       Close ( unit=LU )
!
    End If
!
    OD%Fmin = minval ( OD%F )
!
    Allocate ( OD%EE(OD%IIE:OD%IE,OD%IIN:OD%IN), OD%logE(OD%IIE:OD%IE,OD%IIN:OD%IN), OD%logF(OD%IIE:OD%IE,OD%IIN:OD%IN) )
    Do i = OD%IIN, OD%IN
       Do j = OD%IIE, OD%IE
          OD%EE(j,i)   =         OD%E(j) * OD%A(i)
          OD%logE(j,i) = log10 ( OD%E(j) * OD%A(i) )
          OD%logF(j,i) = log10 ( OD%F(j,i) / OD%A(i) )
       End Do
    End Do
!
  End Procedure Read_OLTARIS_Data
!
End Submodule oltaris_data_smod
