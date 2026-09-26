Submodule ( mcnp_data_mod ) mcnp_data_smod
!
  Use kind_parameters_mod
!
  Implicit None
!
Contains
!
  Module Procedure MCNP_Energy
!
    Integer(KIND=ikind) :: iexp, idec, D, i, j, k
    Real(KIND=rkind)    :: Xmax, Xmin, DX, XS, X, T
    Logical             :: debug = .false.
!
!********************************************************************************
! Find the absolute max/min of the charged particle energies in MeV
!    Energy: MeV
!********************************************************************************
!
    Xmax = MME%EMAX * ILD%A(ILD%num_iso)
    Xmin = MME%EMINz1
!
    If ( debug ) Write (*,*) 'Initial: Xmin, Xmax = ', Xmin, Xmax
!
!********************************************************************************
! Adjust the max/min enegies to higher/lower decade boundary
!    Energy: MeV
! Adjust the maximum energy for GCR to 1 TeV/amu for Ni-58 to the nearest decade
! Adjust the maximum energy for SPE to 1 TeV/amu for protons to the nearest decade
!********************************************************************************
!
    iexp = log10(Xmax) + 1.0_rkind
    Xmax = 10.0_rkind ** iexp
    If ( OD%GCR  .and.  (Xmax .gt. 58.0e6_rkind) ) Xmax = 100.0e6_rkind
    If ( OD%SPE  .and.  (Xmax .gt.  1.0e6_rkind) ) Xmax =   1.0e6_rkind
    If ( OD%SPE  .and.  (Xmax/MME%EMAX .eq. 10.0_rkind) ) Then
       Xmax = MME%EMAX
    End If
!
    iexp = log10(Xmin)
    Xmin = 10.0_rkind ** iexp
    If ( MME%EMINz1/Xmin .eq. 10.0_rkind ) Then
       Xmin = MME%EMINz1
    End If
!
    If ( debug ) Write(*,*) 'Final  : Xmin, Xmax = ', Xmin, Xmax
!
    Write (*,'(/,a,2(f14.3,1x),a)') 'New Energy Limits: ', Xmin, Xmax, ' MeV'
    MME%EMAX   = Xmax
    MME%EMINz0 = 0.0_rkind
    MME%EMINz1 = Xmin
    MME%EMINz2 = Xmin
    MME%EMINhi = Xmin
    MME%EMINep = Xmin
!
!********************************************************************************
! Determine the number of points per decade and the maximum number of points
!********************************************************************************
!
    idec = log10(Xmax) - log10(Xmin) + 0.5_rkind
    MD%MAXPTS = idec * BINS + 1_ikind
!
!********************************************************************************
! Generate Interpolation E's in an equal log spacing with max and mins
!   Units: MeV
!********************************************************************************
!
    ALLOCATE ( MD%E(0:MD%MAXPTS,ILD%num_iso), MD%DE(MD%MAXPTS,ILD%num_iso), MD%PTS(ILD%num_iso) )
    MD%E = 0.0_rkind
    MD%DE = 0.0_rkind
!
    Do j = 1, ILD%num_iso
!
       D = 0_ikind
       XS = Xmin
!
       Do k = 1, idec
          DX = ( log10(XS*10.0_rkind) - log10(XS) ) / BINS
          X = log10(XS)
          Do i = 1, BINS
             T = 10.0_rkind ** X
             If ( ( ILD%Z(j).eq.0 .and. T.ge.MME%EMINz0 )  .or.  &
                  ( ILD%Z(j).eq.1 .and. T.ge.MME%EMINz1 )  .or.  &
                  ( ILD%Z(j).eq.2 .and. T.ge.MME%EMINz2 )  .or.  &
                  ( ILD%Z(j).ge.3 .and. T.ge.MME%EMINhi )          ) Then
                D = D + 1_ikind
                MD%E(D,j)  = T
                MD%DE(D,j) = MD%E(D,j) - MD%E(D-1,j)
             End If
             X = X + DX
          End Do
          XS = XS * 10.0_rkind
       End Do
!
       D = D + 1_ikind
       MD%E(D,j)  = Xmax
       MD%DE(D,j) = MD%E(D,j) - MD%E(D-1,j)
       MD%PTS(j) = D
!
       If ( MD%PTS(j) .gt. MD%MAXPTS ) Then
          Write (*,*) 'The number of points is over the maximum'
          Write (*,*) ' PTS and MAXPTS are ', j, MD%PTS(j), MD%MAXPTS
          Stop 'Abort in MCNP_Energy'
       End If
!
    End Do
!
    ALLOCATE ( MD%logE(0:MD%MAXPTS,ILD%num_iso) )
    MD%logE = log10 ( MD%E )
!
!********************************************************************************
! Write user data
!********************************************************************************
!
    If ( debug ) Then
       Do j = 1, ILD%num_iso
          Write (*,'(1x,a,3(1x,i7),1pe14.7)') 'J,ILD%A,ILD%Z,Xmax = ', j, ILD%A(j), ILD%Z(j), Xmax
          Write (*,'(:,1x,i10,10000(1x,1pe14.5))') 0, MD%E(0,j)
          Do i = 1, MD%PTS(j), MD%PTS(j)-1
             Write (*,'(:,1x,i10,10000(1x,1pe14.5))') i, MD%E(i,j), MD%DE(i,j)
          End Do
          Write (*,*) ' '
       End Do
    End If
!
  End Procedure MCNP_Energy
!
  Module Procedure MCNP_Flux
!
    Use interpolation_data_mod
!
    Integer(KIND=ikind)                         :: i, j, IOR=2_ikind
    Real(KIND=rkind), Allocatable, Dimension(:) :: X, F
    Logical                                     :: debug = .false.
    Type ( Interpolation_Data )                 :: ID
!
    Allocate ( MD%F(MD%MAXPTS,ILD%num_iso) )
    MD%F = 0.0_rkind
!
    Allocate ( MD%logF(MD%MAXPTS,ILD%num_iso) )
    MD%logF = 0.0_rkind
!
    Allocate ( X(OD%IIE:OD%IE), F(OD%IIE:OD%IE) )
    Do j = 1, ILD%num_iso
       X = OD%logE(:,ILD%AZ(j))
       F = OD%logF(:,ILD%AZ(j))
       If ( .not. ID%set_algorithm ( ID%Lagrange )  .or.  .not. ID%set_function ( X, F )  .or.  .not. ID%set_order ( IOR ) ) Then
          Error Stop "MCNP_Flux: set_algorithm, set_function, or set_order for interpolation failed"
       End If
       Do i = 1, MD%PTS(j)
          MD%logF(i,j) = ID%Interpolate ( MD%logE(i,j) )
          MD%F(i,j) = 10.0_rkind ** MD%logF(i,j)
       End Do
       If ( .not. ID%reset ( ) ) Then
          Error Stop "MCNP_Flux: interpolation reset failed"
       End If
    End Do
    Deallocate ( X, F )
!
    If ( debug ) Then
       Write (*,'(a,1pe14.7)') 'Crude Integral: ', sum(MD%F*MD%DE)
    End If
!
  End Procedure MCNP_Flux
!
End Submodule mcnp_data_smod
