Submodule ( write_sdef_data_mod ) write_sdef_data_smod
!
  Use kind_parameters_mod
!
  Implicit None
!
Contains
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure SDEF_Setup
!
  Use integration_data_mod
!
    Integer(KIND=ikind)                         :: i, j, err
    Real(KIND=rkind)                            :: MEmax, MEmin, dum(1), sum
    Real(KIND=rkind), Allocatable, Dimension(:) :: X, Y
    Character(LEN=1024)                         :: Method
    Logical                                     :: Quite=.true.
    Type ( Integration_Data )                   :: ID
!
!****************************************************************************************************
! Energy distribution biasing 
!****************************************************************************************************
!
    Allocate ( SD%BUND(MD%MAXPTS,ILD%num_iso) )
    SD%BUND =  0.0_rkind
!
    If ( SD%flux_bias ) Then
       SD%BUND(:,:) =  1.0_rkind / MD%F(1:MD%MAXPTS,:)
    Else If ( SD%flat_bias ) Then
       SD%BUND =  1.0_rkind
    Else If ( SD%energy_bias ) Then
       SD%BUND(:,:) =  1.0_rkind / MD%E(1:MD%MAXPTS,:)
    End If
!
!****************************************************************************************************
! Isotope distribution biasing 
!****************************************************************************************************
!
    Allocate ( SD%ABUND(ILD%num_iso) )
!
    If ( .not. ILD%il_flag ) Then
       SD%ABUND = 1.0_rkind
    Else
       Do i = 1, ILD%num_iso
          If ( ILD%zil_flag(i) ) then
             SD%ABUND(i) = 1.0_rkind
          Else
             SD%ABUND(i) = 0.0_rkind
          End If
       End Do
    End If
!
!****************************************************************************************************
! Integrate Source
!****************************************************************************************************
!
    Allocate ( SD%TMP(ILD%num_iso,ID%get_First_Table_Method():ID%get_Last_Table_Method()) )
    Allocate ( SD%WGT(            ID%get_First_Table_Method():ID%get_Last_Table_Method()) )
!
!****************************************************************************************************
! Go Through all integration algorithms
!    note: look at creating more E and F pairs to get a better integral value out
!****************************************************************************************************
!
    Write (*,*)
!
    Do i = ID%get_First_Table_Method(), ID%get_Last_Table_Method()
       Call ID%set_Method ( i )
       SD%WGT(i) = 0.0_rkind
       Do j = 1, ILD%num_iso
          If ( SD%ABUND(j) .eq. 1.0_rkind ) Then
             Allocate ( X(1:MD%PTS(j)), Y(1:MD%PTS(j)) )
             X = MD%E(1:MD%PTS(j),j)
             Y = MD%F(1:MD%PTS(j),j)
             SD%TMP(j,i) = ID%Integrate ( X, Y )
             SD%WGT(i) = SD%WGT(i) + SD%TMP(j,i)
             Deallocate ( X, Y )
          End If
       End Do
       If ( SD%WGT(i) .lt. 0.0_rkind ) Then
          Write (*,'(a,a)') 'Integration calculation failed for ', trim(ID%Convert_Method_2_Name(i))
       Else
          Write (*,'(a,1pe14.7,2a)') 'WGT = ', SD%WGT(i), ' for ', trim(ID%Convert_Method_2_Name(i))
       End If
    End Do
!
!****************************************************************************************************
! Choose the trapazoid rule
!****************************************************************************************************
!
    SD%INDX = ID%get_Trapezoid()
    Write (*,'(/,a,1pe14.7,2a)') 'WGT (no SA)   = ', SD%WGT(SD%INDX), ' using ', trim(ID%Convert_Method_2_Name(SD%INDX))
!
!****************************************************************************************************
! PDF check
!****************************************************************************************************
!
    sum = 0.0_rkind
    Do j = 1, ILD%num_iso
       If ( SD%ABUND(j) .ne. 0.0_rkind ) Then
          Do i = 1, MD%PTS(j)
             sum = sum + ( MD%F(i,j) * MD%DE(i,j) )
          End Do
       End If
    End Do
    sum = sum / SD%WGT(SD%INDX)
    Write (*,'(/,a,1pe14.7,/)') 'Crude check value should be close to 1.0 = ', sum
!
!****************************************************************************************************
! Abundance Distribution for GCR only
!****************************************************************************************************
!
    If ( OD%GCR ) Then
!
       Allocate ( SD%ABUN(ILD%num_iso) )
!
       Do j = 1, ILD%num_iso
          SD%ABUN(j) = SD%TMP(j,SD%INDX) / SD%WGT(SD%INDX)
       End Do
!
    End If
!
!****************************************************************************************************
! Adjust WGT for surface area
!****************************************************************************************************
!
    If ( MD%Sphere ) Then
       SD%SAWGT = SD%WGT(SD%INDX) * 4.0_rkind * (4.0_rkind*atan(1.0_rkind)) * (MD%r*MD%r)
       SD%SA = 1.0_rkind / (4.0_rkind * (4.0_rkind*atan(1.0_rkind)) * (MD%r*MD%r))
       Write (*,'(a,1pe14.7)') 'WGT (SA)      = ', SD%SAWGT
       Write (*,'(a,1pe14.7)') '1/SA for F1   = ', SD%SA
    Else If ( MD%Slab ) Then
       SD%SAWGT = SD%WGT(SD%INDX) * (MD%r*MD%r)
       SD%SA = 1.0_rkind / (MD%r*MD%r)
       Write (*,'(a,1pe14.7)') 'WGT (SA)      = ', SD%SAWGT
       Write (*,'(a,1pe14.7)') '1/SA for F1   = ', SD%SA
    End If
!
    Write (*,*)
!
  End Procedure SDEF_Setup
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Write_SDEF
!
    Use integration_data_mod
!
    Integer(KIND=ikind)       :: i, j, JJ, LU
    Type ( Integration_Data ) :: ID
!
!********************************************************************************
! Write intro to all file outputs
!********************************************************************************
!
    Write (*,*) 'Writting SOURCE.mcnp'
    Open ( newunit=LU, file='SOURCE.mcnp', status='replace' )
!
    Write ( unit=LU, fmt=600 )
!
    Write ( unit=LU, fmt='(A)' ) 'c BC Units: particles/cm^2-MeV-<time>'
    Write ( unit=LU, fmt='(A)' ) 'c MAKE SURE TO MULTIPLE WGT BY THE SURFACE AREA WHERE THE SOURCE APPLIES'
    Write ( unit=LU, fmt=600 )
    Write ( unit=LU, fmt='(A,1pe15.7e3,A)' ) 'c WGT  = ', SD%WGT(SD%INDX), ' TIMES SURFACE AREA WHERE SOURCE APPLIES'
    If ( MD%Sphere  .or.  MD%Slab ) Then
       Write ( unit=LU, fmt='(A,1pe15.7e3,A)' ) 'c WGT  = ', SD%SAWGT, ' with the Surface Area included'
       Write ( unit=LU, fmt='(A,1pe15.7e3,A)' ) 'c FM   = ', SD%SA,    ' Inverse Surface Area for F1 tally'
    End If
    Write ( unit=LU, fmt=600 )
    If ( MD%Sphere  .or.  MD%Slab ) Then
       If ( MD%Sphere ) Then
          Write ( unit=LU, fmt='(a,1pe14.7)' ) 'c Sphere with radius = ', MD%r
       Else If ( MD%Slab ) Then
          Write ( unit=LU, fmt='(a,1pe14.7)' ) 'c Square Slab with side = ', MD%r
       End If
    End If
    Write ( unit=LU, fmt=600 )
    Do i = ID%get_First_Table_Method(), ID%get_Last_Table_Method()
       If ( SD%WGT(i) .gt. 0.0_rkind ) Then
          Write ( unit=LU, fmt='(A,1pe15.7e3,2A)' ) 'c WGT  = ', SD%WGT(i), ' using ', trim(ID%Convert_Method_2_Name(i))
       Else
          Write ( unit=LU, fmt='(A,A)' ) 'c Integration failed using ', trim(ID%Convert_Method_2_Name(i))
       End If
    End Do
    Write ( unit=LU, fmt=600 )
    Write ( unit=LU, fmt='(a,i6)' ) 'c Number of source bins per decade is ', BINS
    Write ( unit=LU, fmt=600 )
    Write ( unit=LU, fmt='(a,1pe15.7e3)' ) 'c Minimum particle energy is ', tCEMIN
    Write ( unit=LU, fmt='(a,1pe15.7e3)' ) 'c Minimum source   energy is ', tEMIN
    Write ( unit=LU, fmt='(a,1pe15.7e3)' ) 'c Maximum particle energy is ', tEMAX
    Write ( unit=LU, fmt=600 )
    If ( SD%analog ) Then
       Write ( unit=LU, fmt='(a)' ) 'c This is an ANALOG, NO BIAS Source'
    Else
       Write ( unit=LU, fmt='(a)' ) 'c This is an implicit scatter source'
    End If
    Write ( unit=LU, fmt=600 )
    If ( SD%flux_bias ) Then
       Write ( unit=LU, fmt='(a)' ) 'c This is biased source by 1/F'
    Else If ( SD%flat_bias ) Then
       Write ( unit=LU, fmt='(a)' ) 'c This is biased source by 1'
    Else If ( SD%energy_bias ) Then
       Write ( unit=LU, fmt='(a)' ) 'c This is biased source by 1/E'
    Else
       Write ( unit=LU, fmt='(a)' ) 'c This is non-biased source'
    End If
    Write ( unit=LU, fmt=600 )
!
!********************************************************************************
! If an iso_list was input
!********************************************************************************
!
    If ( ILD%il_flag ) Then
!
       If ( ILD%il_num .eq. 1_ikind ) Then
!
!********************************************************************************
! Single Isotope
!********************************************************************************
!
          JJ = ILD%iso_list(1)
!
          Write ( unit=LU, fmt='(A)' ) 'c Single isotopes GCR'
          Write ( unit=LU, fmt='(2A)' )'c SDEF PAR=', ILD%ZA(JJ)
          Write ( unit=LU, fmt='(A)' ) 'c      ERG=D101'
          Write ( unit=LU, fmt='(A)' ) 'c      DIR=1          $ Normal to slab'
          Write ( unit=LU, fmt='(A)' ) 'c      VEC=0 0 1      $ along z-axis'
          Write ( unit=LU, fmt='(A)' ) 'c      X  =D1         $ X-axis: -50 to 50'
          Write ( unit=LU, fmt='(A)' ) 'c      Y  =D2         $ Y-axis: -50 to 50'
          Write ( unit=LU, fmt='(A)' ) 'c      Z  =D3         $ z-axis: see model'
          Write ( unit=LU, fmt='(A)' ) 'c      WGT=see above'
          Write ( unit=LU, fmt=600 )
!
          Write ( unit=LU, fmt=700 ) 'SI', 101, 'A', ( MD%E(i,JJ), i=1,MD%PTS(JJ) )
          Write ( unit=LU, fmt=700 ) 'SP', 101, ' ', ( MD%F(i,JJ), i=1,MD%PTS(JJ) )
          If ( SD%analog ) Then
             Write ( unit=LU, fmt='(a)' ) 'c SB -> Cannot bias due to analog transport'
          Else
             If ( SD%flat_bias  .or.  SD%flux_bias  .or.  SD%energy_bias ) Then
                Write ( unit=LU, fmt=700 ) 'SB', 101, ' ', ( SD%BUND(i,j), i=1,MD%PTS(JJ) )
             Else
                Write ( unit=LU, fmt='(a)' ) 'c No bias wanted'
             End If
          End If
          Write ( unit=LU, fmt=600 )
!
       Else
!
!********************************************************************************
! Multiple Isotope
!********************************************************************************
!
          Write ( unit=LU, fmt='(A)' ) 'c GCR/LEO: '
          Write ( unit=LU, fmt='(A)' ) 'c SDEF PAR=D99'
          Write ( unit=LU, fmt='(A)' ) 'c      ERG=FPAR=D100'
          Write ( unit=LU, fmt='(A)' ) 'c      DIR=1          $ Normal to slab'
          Write ( unit=LU, fmt='(A)' ) 'c      VEC=0 0 1      $ along z-axis'
          Write ( unit=LU, fmt='(A)' ) 'c      X  =D1         $ X-axis: -50 to 50'
          Write ( unit=LU, fmt='(A)' ) 'c      Y  =D2         $ Y-axis: -50 to 50'
          Write ( unit=LU, fmt='(A)' ) 'c      Z  =D3         $ z-axis: see model'
          Write ( unit=LU, fmt='(A)' ) 'c      WGT=see above'
          Write ( unit=LU, fmt=600 )
!
          Write ( unit=LU, fmt=300 ) 'SI99  L ', ( ILD%ZA(ILD%iso_list(j)), j=1,ILD%il_num )
          Write ( unit=LU, fmt=340 ) 'SP99  D ', ( SD%ABUN  (ILD%iso_list(j)), j=1,ILD%il_num )
          Write ( unit=LU, fmt=320 ) 'SB99    ', ( SD%ABUND (ILD%iso_list(j)), j=1,ILD%il_num )
          Write ( unit=LU, fmt=600 )
!
          Write ( unit=LU, fmt=500 ) 'DS100  S ', ( j, j=101,101+ILD%il_num-1)
          Write ( unit=LU, fmt=600 )
!
          Do j = 1, ILD%il_num
             JJ = ILD%iso_list(j)
             Write ( unit=LU, fmt=700 ) 'SI', 101+J-1, 'A', ( MD%E(i,JJ), i=1,MD%PTS(JJ) )
             Write ( unit=LU, fmt=700 ) 'SP', 101+J-1, ' ', ( MD%F(i,JJ), i=1,MD%PTS(JJ) )
             If ( SD%analog ) Then
                Write ( unit=LU, fmt='(a)' ) 'c Cannot bias due to analog transport'
             Else
                If ( SD%flat_bias  .or.  SD%flux_bias  .or.  SD%energy_bias ) Then
                   Write ( unit=LU, fmt=700 ) 'SB', 101+J-1, ' ', ( SD%BUND(i,JJ), i=1,MD%PTS(JJ) )
                Else
                   Write ( unit=LU, fmt='(a)' ) 'c No bias wanted'
                End If
             End If
             Write ( unit=LU, fmt=600 )
          End Do
!
       End If
!
!********************************************************************************
! Write full GCR/SPE output
!********************************************************************************
!
    Else
!
       If ( OD%GCR ) Then
!
          Write ( unit=LU, fmt='(A)' ) 'c GCR/LEO: '
          Write ( unit=LU, fmt='(A)' ) 'c SDEF PAR=D99'
          Write ( unit=LU, fmt='(A)' ) 'c      ERG=FPAR=D100'
          Write ( unit=LU, fmt='(A)' ) 'c      DIR=1          $ Normal to slab'
          Write ( unit=LU, fmt='(A)' ) 'c      VEC=0 0 1      $ along z-axis'
          Write ( unit=LU, fmt='(A)' ) 'c      X  =D1         $ X-axis: -50 to 50'
          Write ( unit=LU, fmt='(A)' ) 'c      Y  =D2         $ Y-axis: -50 to 50'
          Write ( unit=LU, fmt='(A)' ) 'c      Z  =D3         $ z-axis: see model'
          Write ( unit=LU, fmt='(A)' ) 'c      WGT=see above'
          Write ( unit=LU, fmt=600 )
!
          Write ( unit=LU, fmt=300 ) 'SI99  L ', ( ILD%ZA(j), j=1,ILD%num_iso )
          Write ( unit=LU, fmt=340 ) 'SP99  D ', ( SD%ABUN  (j), j=1,ILD%num_iso )
          Write ( unit=LU, fmt=320 ) 'SB99    ', ( SD%ABUND (j), j=1,ILD%num_iso )
          Write ( unit=LU, fmt=600 )
!
          Write ( unit=LU, fmt=500 ) 'DS100  S ', ( j, j=101,101+ILD%num_iso-1 )
          Write ( unit=LU, fmt=600 )
!
       Else
!
          Write ( unit=LU, fmt='(A)' ) 'c SPE'
          Write ( unit=LU, fmt='(A)' ) 'c SDEF PAR=H'
          Write ( unit=LU, fmt='(A)' ) 'c      ERG=D101'
          Write ( unit=LU, fmt='(A)' ) 'c      DIR=1          $ Normal to slab'
          Write ( unit=LU, fmt='(A)' ) 'c      VEC=0 0 1      $ along z-axis'
          Write ( unit=LU, fmt='(A)' ) 'c      X  =D1         $ X-axis: -50 to 50'
          Write ( unit=LU, fmt='(A)' ) 'c      Y  =D2         $ Y-axis: -50 to 50'
          Write ( unit=LU, fmt='(A)' ) 'c      Z  =D3         $ z-axis: see model'
          Write ( unit=LU, fmt='(A)' ) 'c      WGT=see above'
          Write ( unit=LU, fmt=600 )
!
       End If
!
       Do J = 1, ILD%num_iso
          Write ( unit=LU, fmt=700 ) 'SI', 101+J-1, 'A', ( MD%E(i,j), i=1,MD%PTS(j) )
          Write ( unit=LU, fmt=700 ) 'SP', 101+J-1, ' ', ( MD%F(i,j), i=1,MD%PTS(J) )
          If ( SD%analog ) Then
             Write ( unit=LU, fmt='(a)' ) 'c Cannot bias due to analog transport'
          Else
             If ( SD%flat_bias  .or.  SD%flux_bias  .or.  SD%energy_bias ) Then
                Write ( LU, fmt=700 ) 'SB', 101+J-1, ' ', ( SD%BUND(i,j), i=1,MD%PTS(J) )
             Else
                Write ( unit=LU, fmt='(a)' ) 'c No bias wanted'
             End If
          End If
          Write ( unit=LU, fmt=600 )
       End Do
!
    End If
!
    Close ( unit=LU )
!
300 FORMAT ( :, A, 10 ( 1x, A5 ), /, ( 8X, 10 ( 1X, A5 ) ) )
320 FORMAT ( :, A, 4 ( 1X, 1pe15.7e3 ), /, ( 8X, 4 ( 1X, 1pe15.7e3 ) ) )
340 FORMAT ( :, A, 4 ( 1X, 1pe15.7e3 ), /, ( 8X, 4 ( 1X, 1pe15.7e3 ) ) )
!
500 FORMAT ( :, A, 10 ( 1X, I5 ), /, ( 9X, 10 ( 1X, I5 ) ) )
!
600 FORMAT ( 'c ' )
!
700 FORMAT ( :, A2, I3.3, 3X, A, 4 ( 1X, 1pe15.7e3 ), /, ( 9X, 4 ( 1x, 1pe15.7e3 ) ) )
!
  End Procedure Write_SDEF
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Write_PHYS
!
    Integer(KIND=ikind) :: LU
    Real(KIND=rkind)    :: MEmax, MEmaxP, eenergy
!
    Write (*,*) 'Writting PHYS.mcnp'
    Open ( newunit=LU, file='PHYS.mcnp', status='replace' )
!
    Write ( unit=LU, fmt=600 )
!
    MEmax  = maxval ( MD%E )
    MEmaxP = MD%E(MD%PTS(1),1)
!
    If ( .not. SD%model ) Then
       Write ( unit=LU, fmt=800 )  'c PHYS:N ', MEmaxP,                    ' 5j 1 $ Turn on light recoil and use tables when they start ; Note: cannot use, neutron energy sets max energy of problem'
       If ( OD%GCR ) Then
          Write ( unit=LU, fmt=800 ) 'PHYS:N ', MEmax,                     ' 5j 1 $ Turn on light recoil and use tables when they start'
       Else
          Write ( unit=LU, fmt=800 ) 'PHYS:N ', 4.0_rkind * MEmax,             ' 5j 1 $ Turn on light recoil and use tables when they start'
       End If
       Write ( unit=LU, fmt=800 )    'PHYS:H ', MEmaxP,                    ' 5j 1 $ Turn on light recoil and use tables when they start'
    Else
       Write ( unit=LU, fmt=810 )  'c PHYS:N ', MEmaxP,                    ' 5j 1 ', MME%EMINz0, ' $ Turn on light recoil and use models only ; Note: cannot use, neutron energy sets max energy of problem'
       If ( OD%GCR ) Then
          Write ( unit=LU, fmt=810 )    'PHYS:N ', MEmax,                  ' 5j 1 ', MME%EMINz0, ' $ Turn on light recoil and use models only'
       Else
          Write ( unit=LU, fmt=810 )    'PHYS:N ', 4.0_rkind * MEmax,          ' 5j 1 ', MME%EMINz0, ' $ Turn on light recoil and use models only'
       End If
       Write ( unit=LU, fmt=810 )    'PHYS:H ', MEmaxP, ' j ', MME%EMINz1, ' 3j 1 $ Turn on light recoil and use models only'
    End If
    Write ( unit=LU, fmt=800 ) 'PHYS:D ', MEmaxP * 2.0_rkind
    Write ( unit=LU, fmt=800 ) 'PHYS:T ', MEmaxP * 3.0_rkind
    Write ( unit=LU, fmt=800 ) 'PHYS:S ', MEmaxP * 3.0_rkind
    Write ( unit=LU, fmt=800 ) 'PHYS:A ', MEmaxP * 4.0_rkind
    Write ( unit=LU, fmt=800 ) 'PHYS:# ', MEmax
!
    Write ( unit=LU, fmt=800 ) 'PHYS:G ', MEmaxP, ' $ anti-neutrons'
    Write ( unit=LU, fmt=800 ) 'PHYS:Q ', MEmaxP, ' $ anti-protons'
!
    eenergy =  MEmaxP
    If (  eenergy .gt. 1.0d5 ) eenergy = 1.0e5_rkind
    Write ( unit=LU, fmt=800 ) 'PHYS:E ', eenergy,           '        $ e-'
    Write ( unit=LU, fmt=800 ) 'c PHYS:F ', eenergy,         '        $ e+ ; can only differentiate e+ in an F1 tally'
    Write ( unit=LU, fmt=800 ) 'PHYS:P ', MEmaxP, ' 2j -1  $ Turn on photoneutrons'
!
    Write ( unit=LU, fmt=800 ) 'PHYS:| ', MEmaxP, ' $ mu-'
    Write ( unit=LU, fmt=800 ) 'PHYS:! ', MEmaxP, ' $ mu+'
    Write ( unit=LU, fmt=800 ) 'PHYS:Z ', MEmaxP, ' $ pi0'
    Write ( unit=LU, fmt=800 ) 'PHYS:/ ', MEmaxP, ' $ pi+'
    Write ( unit=LU, fmt=800 ) 'PHYS:* ', MEmaxP, ' $ pi-'
    Write ( unit=LU, fmt=800 ) 'PHYS:% ', MEmaxP, ' $ k0 short'
    Write ( unit=LU, fmt=800 ) 'PHYS:^ ', MEmaxP, ' $ k0 long'
    Write ( unit=LU, fmt=800 ) 'PHYS:K ', MEmaxP, ' $ k+'
    Write ( unit=LU, fmt=800 ) 'PHYS:? ', MEmaxP, ' $ k-'
!
    Write ( unit=LU, fmt=600 )
!
    If ( SD%analog ) Then
       Write ( unit=LU, fmt=800 )   'CUT:N j ', MME%CEMINz0, ' 0 0'
       Write ( unit=LU, fmt=800 )   'CUT:H j ', MME%CEMINz1, ' 0 0'
       Write ( unit=LU, fmt=800 )   'CUT:D j ', MME%CEMINz1, ' 0 0'
       Write ( unit=LU, fmt=800 )   'CUT:T j ', MME%CEMINz1, ' 0 0'
       Write ( unit=LU, fmt=800 )   'CUT:S j ', MME%CEMINz2, ' 0 0'
       Write ( unit=LU, fmt=800 )   'CUT:A j ', MME%CEMINz2, ' 0 0'
       Write ( unit=LU, fmt=800 )   'CUT:# j ', MME%CEMINz1, ' 0 0'
!
       Write ( unit=LU, fmt=800 )   'CUT:Q j ', MME%CEMINz0, ' 0 0'
       Write ( unit=LU, fmt=800 )   'CUT:G j ', MME%CEMINz1, ' 0 0'
!
       Write ( unit=LU, fmt=800 )   'CUT:E j ', MME%CEMINep, ' 0 0'
       Write ( unit=LU, fmt=800 ) 'c CUT:F j ', MME%CEMINep, ' 0 0'
       Write ( unit=LU, fmt=800 )   'CUT:P j ', MME%CEMINep, ' 0 0'
!
       Write ( unit=LU, fmt=800 )   'CUT:| j ', MME%CEMINz1, ' 0 0'
       Write ( unit=LU, fmt=800 )   'CUT:! j ', MME%CEMINz1, ' 0 0'
       Write ( unit=LU, fmt=800 )   'CUT:Z j ', MME%CEMINz1, ' 0 0'
       Write ( unit=LU, fmt=800 )   'CUT:/ j ', MME%CEMINz1, ' 0 0'
       Write ( unit=LU, fmt=800 )   'CUT:* j ', MME%CEMINz1, ' 0 0'
       Write ( unit=LU, fmt=800 )   'CUT:% j ', MME%CEMINz1, ' 0 0'
       Write ( unit=LU, fmt=800 )   'CUT:^ j ', MME%CEMINz1, ' 0 0'
       Write ( unit=LU, fmt=800 )   'CUT:K j ', MME%CEMINz1, ' 0 0'
       Write ( unit=LU, fmt=800 )   'CUT:? j ', MME%CEMINz1, ' 0 0'
    Else
       Write ( unit=LU, fmt=800 )   'CUT:N j ', MME%CEMINz0
       Write ( unit=LU, fmt=800 )   'CUT:H j ', MME%CEMINz1
       Write ( unit=LU, fmt=800 )   'CUT:D j ', MME%CEMINz1
       Write ( unit=LU, fmt=800 )   'CUT:T j ', MME%CEMINz1
       Write ( unit=LU, fmt=800 )   'CUT:S j ', MME%CEMINz2
       Write ( unit=LU, fmt=800 )   'CUT:A j ', MME%CEMINz2
       Write ( unit=LU, fmt=800 )   'CUT:# j ', MME%CEMINz1
!
       Write ( unit=LU, fmt=800 )   'CUT:Q j ', MME%CEMINz0
       Write ( unit=LU, fmt=800 )   'CUT:G j ', MME%CEMINz1
!
       Write ( unit=LU, fmt=800 )   'CUT:E j ', MME%CEMINep
       Write ( unit=LU, fmt=800 ) 'c CUT:F j ', MME%CEMINep
       Write ( unit=LU, fmt=800 )   'CUT:P j ', MME%CEMINep
!
       Write ( unit=LU, fmt=800 )   'CUT:| j ', MME%CEMINz1
       Write ( unit=LU, fmt=800 )   'CUT:! j ', MME%CEMINz1
       Write ( unit=LU, fmt=800 )   'CUT:Z j ', MME%CEMINz1
       Write ( unit=LU, fmt=800 )   'CUT:/ j ', MME%CEMINz1
       Write ( unit=LU, fmt=800 )   'CUT:* j ', MME%CEMINz1
       Write ( unit=LU, fmt=800 )   'CUT:% j ', MME%CEMINz1
       Write ( unit=LU, fmt=800 )   'CUT:^ j ', MME%CEMINz1
       Write ( unit=LU, fmt=800 )   'CUT:K j ', MME%CEMINz1
       Write ( unit=LU, fmt=800 )   'CUT:? j ', MME%CEMINz1
    End If
!
    Write ( unit=LU, fmt=600 )
!
    Close ( UNIT=LU )
!
600 FORMAT ( 'c ' )
!
800 FORMAT ( :, A, 1pe15.7e3, A )
810 FORMAT ( :, A, 1pe15.7e3, A, 1pe15.7e3, A )
!
  End Procedure Write_PHYS
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Submodule write_sdef_data_smod
