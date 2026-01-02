Program oltaris2mcnp
!
!********************************************************************************
! Modules Used
!********************************************************************************
!
  Use kind_parameters_mod
  Use command_line_argument_data_mod
  Use max_min_energy_data_mod
  Use oltaris_data_mod
  Use count_data_mod
  Use isotope_list_data_mod
  Use mcnp_data_mod
  Use excel_write_data_mod
  Use write_sdef_data_mod
!
!********************************************************************************
! Purpose to create a MCNPX input deck for a boundary condition (SDEF Source Cards)
!********************************************************************************
! 
  Implicit None
!
!********************************************************************************
! Integer variables
!********************************************************************************
!
  Integer(KIND=ikind)                              :: i, j, BINS, MAXPTS, LU
  Integer(KIND=ikind)                              :: il_st, il_end, il_num
  Integer(KIND=ikind) ,Allocatable ,Dimension(:)   :: icn, First, Last
  Integer(KIND=ikind) ,Allocatable ,Dimension(:,:) :: A
!
!********************************************************************************
! Real variables
!  tCEMIN  - command line input source minimum energy
!  tEMIN   - command line input tally minimum energy
!  tEMAX   - command line input maximum energy per nucleon
!********************************************************************************
!
  Real(KIND=rkind)                              :: tCEMIN, tEMIN, tEMAX
  Real(KIND=rkind), Allocatable, dimension(:,:) :: ind, dep
!
!********************************************************************************
! Character variables
!********************************************************************************
!
  Character(LEN=1024) :: CMDLINE
!
!********************************************************************************
! Logical variables
!********************************************************************************
!
  Logical :: Quite=.true.
!
!********************************************************************************
! User type defined variables
!********************************************************************************
!
  Type ( Command_Line_Argument_Data ) :: CLAD
  Type ( Max_Min_Energy_Data )        :: MME
  Type ( OLTARIS_Data )               :: OD
  Type ( Count_Data )                 :: CD
  Type ( Isotope_List_Data )          :: ILD
  Type ( MCNP_Data )                  :: MD
  Type ( EXCEL_Write_Data )           :: ED
  Type ( SDEF_Data )                  :: SD
!
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
! Get input from User on Command Line
!
!                         1    2      3    4    5       6            7      8
! Example: oltaris2mcnpx
!          oltaris2mcnpx 200
!          oltaris2mcnpx 200 1.0e-3 10.0 1.0e4
!          oltaris2mcnpx 200 ''     ''   ''    'Y'
!          oltaris2mcnpx 200 ''     ''   ''    ''  '3/4/5/7/9/10'
!          oltaris2mcnpx 200 ''     ''   ''    ''  ''             'nb_ana'
!          oltaris2mcnpx 200 ''     ''   ''    ''  ''             ''       ''
!
!   1) number of bins per decade in the source (default=200)
!   2) minimum cutoff energy (default=1.0)
!   3) minimum source energy (default=1.0)
!   4) maximum energy/nucleon (default=1.0e6)
!   5) Use model only cross sections ('<anything>' or '') (default='')
!   6) '/' delimited isotope Z include list (default='' or '1/2/3/4/5/6/7/8/9/10/11/12/13/14/15/16/17/18/19/20/21/22/23/24/25/26/27/28')
!   7) analog transport only flag ('nb_ana' or '') (default='')
!   8) 1/F (1/flux), F (Flat), 1/E (1/energy), '' source bias (default=none)
!   9) 'Sphere', 'Slab', or '' Surface area flag (default='')
!  10) If 9) then radius or side in cm (default=0.0)
!
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!
!********************************************************************************
! 1) Get the number of bins per decade for interpolation values
!********************************************************************************
!
  i = 1
  If ( CLAD%Command_Line_Argument ( i, CMDLINE ) ) Then
     Write (*,'(a)') 'No command line arguments are given.  Please use:'
     Write (*,'(a)') '    1) number of bins per decade in the source (default=200)'
     Write (*,'(a)') '    2) minimum cutoff energy (default=1.0)'
     Write (*,'(a)') '    3) minimum source energy (default=1.0)'
     Write (*,'(a)') '    4) maximum energy/nucleon (default=1.0e6)'
     Write (*,'(a)') '    5) Use model only cross sections ("<anything>" or "") (default="")'
     Write (*,'(a)') '    6) "/" delimited isotope Z include list (default="" or "1/2/3/4/5/6/7/8/9/10/11/12/13/14/15/16/17/18/19/20/21/22/23/24/25/26/27/28")'
     Write (*,'(a)') '    7) analog transport only flag ("nb_ana" or "") (default="")'
     Write (*,'(a)') '    8) "1/F" (1/flux), "F" (Flat), "1/E" (1/energy), "" source bias (default="")'
     Write (*,'(a)') '    9) "Sphere", "Slab", or "" Surface area flag (default="")'
     Write (*,'(a)') '   10) If 9) then radius or side in cm (default=0.0)'
     Error Stop "Abort oltaris2mcnp: Argument 1 had issues"
  Else
     If ( len_trim(CMDLINE) .eq. 0 ) Then
        BINS = 200_ikind
     Else
        Read ( CMDLINE, '(i7)' ) BINS
     End If
  End If
  Write(*,'(a,i6)') '1) Number of bins per decade is ', BINS
!
!********************************************************************************
! 2) Get the minimum particle cutoff energy
!********************************************************************************
!
  i = i + 1
  If ( CLAD%Command_Line_Argument ( i, CMDLINE ) ) Then
     Error Stop "Abort oltaris2mcnp: Argument 2 had issues"
  Else
     If ( len_trim(CMDLINE) .eq. 0 ) Then
        tCEMIN      = 1.0_rkind
        MME%CEMINz0 = 0.0_rkind
        MME%CEMINz1 = 1.0_rkind
        MME%CEMINz2 = 1.0_rkind
        MME%CEMINhi = 1.0_rkind
        MME%CEMINep = 1.0_rkind
     Else
        READ ( CMDLINE, * ) tCEMIN
        MME%CEMINz0 = 0.0_rkind
        MME%CEMINz1 = tCEMIN
        MME%CEMINz2 = MME%CEMINz1
        MME%CEMINhi = MME%CEMINz1
        MME%CEMINep = MME%CEMINz1
     End If
  End If
  Write(*,'(a,f14.3,a)') '2) Minimum particle cutoff energy for charged particles read as ', tCEMIN, ' MeV'
!
!********************************************************************************
! 3) Get the minimum source energy
!********************************************************************************
!
  i = i + 1
  If ( CLAD%Command_Line_Argument ( i, CMDLINE ) ) Then
     Error Stop "Abort oltaris2mcnp: Argument 3 had issues"
  Else
     If ( len_trim(CMDLINE) .eq. 0 ) Then
        tEMIN      = 1.0_rkind
        MME%EMINz0 = 0.0_rkind
        MME%EMINz1 = 1.0_rkind
        MME%EMINz2 = 1.0_rkind
        MME%EMINhi = 1.0_rkind
        MME%EMINep = 1.0_rkind
     Else
        READ ( CMDLINE, * ) tEMIN
        MME%EMINz0 = 0.0_rkind
        MME%EMINz1 = tEMIN
        MME%EMINz2 = MME%EMINz1
        MME%EMINhi = MME%EMINz1
        MME%EMINep = MME%EMINz1
     End If
  End If
  Write(*,'(a,f14.3,a)') '3) Minimum source          energy for charged particles read as ', tEMIN, ' MeV'
!
!********************************************************************************
! 4) Get the maximum source/cutoff energy per amu
!********************************************************************************
!
  i = i + 1
  If ( CLAD%Command_Line_Argument ( i, CMDLINE ) ) Then
     Error Stop "Abort oltaris2mcnp: Argument 4 had issues"
  Else
     If ( len_trim(CMDLINE) .eq. 0 ) Then
        tEMAX    = 1.0e6_rkind
        MME%EMAX = tEMAX
     Else
        READ ( CMDLINE, * ) tEMAX
        MME%EMAX = tEMAX
     End If
  End If
  Write(*,'(a,f14.3,a)') '4) Maximum particle        energy                       read as ', tEMAX, ' MeV/amu'
!
!********************************************************************************
! 5) Get the model only flag
!********************************************************************************
!
  i = i + 1
  If ( CLAD%Command_Line_Argument ( i, CMDLINE ) ) Then
     Error Stop "Abort oltaris2mcnp: Argument 5 had issues"
  Else
     If ( len_trim(CMDLINE) .eq. 0 ) Then
        SD%model = .false.
        Write (*,'(a)') '5) Not using models to minimum energy'
     Else
        SD%model = .true.
        Write (*,'(a)') '5) Using models to minimum energy'
     End If
  End If
!
!********************************************************************************
! 6) Get the include isotope list - / delimited
!********************************************************************************
!
  i = i + 1
  If ( CLAD%Command_Line_Argument ( i, CMDLINE ) ) Then
     Error Stop "Abort oltaris2mcnp: Argument 6 had issues"
  Else
     If ( len_trim(CMDLINE) .eq. 0 ) Then
        ILD%il_flag = .false.
        Write (*,'(a)') '6) Using default isotopes in the source'
     Else
        ILD%il_flag = .true.
        ILD%il_num = 0
        il_st = 1
        Do
           il_end = index ( CMDLINE(il_st:len_trim(CMDLINE)), '/' ) - 1
           If ( il_end .eq. -1 ) Then
              ILD%il_num = ILD%il_num + 1
              exit
           Else
              ILD%il_num = ILD%il_num + 1
              il_st = il_st + il_end + 1
           End If
        End Do
        Allocate ( ILD%iso_list(ILD%il_num) )
        il_st = 1
        Write (*,'(a)') '6) List of Isotopes to include in source:'
        Do j = 1, ILD%il_num
           il_end = index ( CMDLINE(il_st:len_trim(CMDLINE)), '/' ) - 1
           If ( il_end .eq. -1 ) Then
              il_end = len_trim(CMDLINE)
           End If
           Read ( CMDLINE(il_st:il_st+il_end), * ) ILD%iso_list(j)
           If ( ILD%iso_list(j) .lt. 1  .or.  ILD%iso_list(j) .gt. 28 ) Then
              Write (*,'(a)') 'Iso_list is < 1 or > 28 and is wrong'
              Error Stop 'ABORT Program'
           End If
           Write (*,*) ILD%iso_list(j)
           il_st = il_st + il_end + 1
        End Do
     End If
  End If
!
!********************************************************************************
! 7) Get the analog only flag
!********************************************************************************
!
  i = i + 1
  If ( CLAD%Command_Line_Argument ( i, CMDLINE ) ) Then
     Error Stop "Abort oltaris2mcnp: Argument 7 had issues"
  Else
     If ( len_trim(CMDLINE) .eq. 0 ) Then
        SD%analog = .false.
        Write (*,'(a)') '7) Using implicit scatter biasing'
     Else
        SD%analog = .true.
        Write (*,'(a)') '7) Using analog transport (not imnplicit scatter biasing)'
     End If
  End If
!
!********************************************************************************
! 8) Get the source biasing flags
!********************************************************************************
!
  SD%flux_bias   = .false.
  SD%flat_bias   = .false.
  SD%energy_bias = .false.
  i = i + 1
  If ( CLAD%Command_Line_Argument ( i, CMDLINE ) ) Then
     Error Stop "Abort oltaris2mcnp: Argument 8 had issues"
  Else
     If ( trim(CMDLINE) .eq. '1/F'  .or.  trim(CMDLINE) .eq. '1/f' ) Then
        SD%flux_bias   = .true.
        Write (*,'(a)') '8) Using 1/Flux biasing'
     Else If ( trim(CMDLINE) .eq. 'F'  .or.  trim(CMDLINE) .eq. 'f' ) Then
        SD%flat_bias   = .true.
        Write (*,'(a)') '8) Using Flat biasing'
     Else If ( trim(CMDLINE) .eq. '1/E'  .or.  trim(CMDLINE) .eq. '1/e' ) Then
        SD%energy_bias = .true.
        Write (*,'(a)') '8) Using 1/Energy biasing'
     Else
        Write (*,'(a)') '8) Using no source biasing'
     End If
  End If
!
!********************************************************************************
! 9) Get the source area flag for sphere or slab
!********************************************************************************
!
  i = i + 1
  If ( CLAD%Command_Line_Argument ( i, CMDLINE ) ) Then
     Error Stop "Abort oltaris2mcnp: Argument 9 had issues"
  Else
     If ( len_trim(CMDLINE) .eq. 0 ) Then
        MD%Sphere = .false.
        MD%Slab   = .false.
        Write (*,'(a)') '9) Not adjusting WGT'
     Else
        If      ( CMDLINE(1:4) .eq. 'slab'  .or.  CMDLINE(1:4) .eq. 'SLAB'  .or.  CMDLINE(1:4) .eq. 'Slab' ) Then
           MD%Sphere = .false.
           MD%Slab   = .true.
           Write (*,'(a)') '9) Adjusting WGT for the surface area of a slab'
        Else If ( CMDLINE(1:4) .eq. 'sphe'  .or.  CMDLINE(1:4) .eq. 'SPHE'  .or.  CMDLINE(1:4) .eq. 'Sphe' ) Then
           MD%Sphere = .true.
           MD%Slab   = .false.
           Write (*,'(a)') '9) Adjusting WGT for the surface area of a sphere'
        End If
     End If
  End If
!
!********************************************************************************
! 10) Get the source area dimension
!********************************************************************************
!
  If ( MD%Sphere .or. MD%Slab ) Then
     i = i + 1
     If ( CLAD%Command_Line_Argument ( i, CMDLINE ) ) Then
        Error Stop "Abort oltaris2mcnp: Argument 10 had issues"
     Else
        If ( len_trim(CMDLINE) .eq. 0 ) Then
           MD%r = 0.0d0
        Else
           Read ( CMDLINE, * ) MD%r
        End If
        Write (*,'(a,f10.3,a)') '10) Dimensional value = ', MD%r, ' cm'
     End If
  End If
!
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
! Read the OLTARIS data
!    energy.dat, isotopes.dat, and bc.dat 
!    or
!    oltaris.dat
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!
  Call OD%Read_OLTARIS_Data ( )
!
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
! Create the Count data
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!
  Call CD%Create_Count_Data ( OD )
!
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
! Write out the data in MCNP units MeV vs #/cm^2-MeV-<time> and MeV vs #/cm^2-<time>
!     OLTARIS_flu.txt
!     OLTARIS_cur.txt
!     Norm_OLTARIS_cur.txt
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!
!********************************************************************************
! Write out the raw OLTARIS data converted to MCNPX Flux units in EXCEL format
!     Energy: MeV
!     Flux: #/cm^2-MeV-<time>
!********************************************************************************
!
  Call ED%Initialize ( Quite )
  Call ED%set_Field_Size ( 14 )
  Call ED%set_Dep_Idx   ( OD%IIN, OD%IN )
  Call ED%set_Indep_Idx ( OD%IIE, OD%IE )
  Call ED%set_Output_Filename ( 'OLTARIS_flu.txt' )
  Call ED%set_Dep_Title ( '#/cm^2-MeV-<t>', 0 )
  Allocate ( First(2), Last(2), A(OD%IIN:OD%IN,2) )
  First(1) =  7  ;  Last(1) =  9
  First(2) = 13  ;  Last(2) = 14
  A(:,1) = OD%A
  A(:,2) = OD%Z
  Call ED%set_Indep_Title ( 'MeV@A=aaa_Z=zz', 2, A, First, Last )
!
  Allocate ( ind(OD%IIN:OD%IN,OD%IIE:OD%IE) )
  Allocate ( dep(OD%IIN:OD%IN,OD%IIE:OD%IE) )
  Do i = OD%IIE, OD%IE
     Do j = OD%IIN, OD%IN
        ind(j,i) = OD%E(i) * OD%A(j)       ! MeV/amu * amu
        dep(j,i) = OD%F(i,j) / OD%A(j)     ! #/cm^2-MeV/amu-time / amu
     End Do
  End Do
!
  Call ED%Write_EXCEL_Data ( ind, dep )
!
  Deallocate ( First, Last, A, ind, dep )
!
!********************************************************************************
! Write out the raw OLTARIS data converted to Current MCNPX units in EXCEL format
!     Energy: MeV
!     Flux: #/cm^2-<time>
!********************************************************************************
!
  Call ED%Initialize ( Quite )
  Call ED%set_Field_Size ( 14 )
  Call ED%set_Dep_Idx   ( OD%IIN, OD%IN )
  Call ED%set_Indep_Idx ( OD%IIE, OD%IE )
  Call ED%set_Output_Filename ( 'OLTARIS_cur.txt' )
  Call ED%set_Dep_Title ( '#/cm^2-<t>    ', 0 )
  Allocate ( First(2), Last(2), A(OD%IIN:OD%IN,2) )
  First(1) =  7  ;  Last(1) =  9
  First(2) = 13  ;  Last(2) = 14
  A(:,1) = OD%A
  A(:,2) = OD%Z
  Call ED%set_Indep_Title ( 'MeV@A=aaa_Z=zz', 2, A, First, Last )
!
  Allocate ( ind(OD%IIN:OD%IN,OD%IIE:OD%IE) )
  Allocate ( dep(OD%IIN:OD%IN,OD%IIE:OD%IE) )
  Do i = OD%IIE, OD%IE
     Do j = OD%IIN, OD%IN
        ind(j,i) = OD%E(i) * OD%A(j)                      ! MeV/amu * amu
        dep(j,i) = OD%F(i,j) * ( OD%E(i)-OD%E(i-1) )      ! #/cm^2-MaV/amu-time / MeV/amu
     End Do
  End Do
!
  Call ED%Write_EXCEL_Data ( ind, dep )
!
  Deallocate ( First, Last, A, ind, dep )
!
!********************************************************************************
! Write out the NORMALIZED OLTARIS data converted to MCNPX units in EXCEL format
!     Energy: MeV
!     Flux: #/cm^2-<time>
!
!  THIS DOES NOT WORK FOR 135 ISOTOPES - OD%E(i) does not exist!
!********************************************************************************
!
  If ( OD%IN .eq. 6  .or.  OD%IN .eq. 59 ) Then
!
     Call ED%Initialize ( Quite )
     Call ED%set_Field_Size ( 14 )
     Call ED%set_Dep_Idx   ( OD%IIN, OD%IN )
     Call ED%set_Indep_Idx ( OD%IIE, OD%IE )
     Call ED%set_Output_Filename ( 'Norm_OLTARIS_cur.txt' )
     Call ED%set_Dep_Title ( '#/cm^2-<t>    ', 0 )
     Allocate ( First(2), Last(2), A(OD%IIN:OD%IN,2) )
     First(1) =  7  ;  Last(1) =  9
     First(2) = 13  ;  Last(2) = 14
     A(:,1) = OD%A
     A(:,2) = OD%Z
     Call ED%set_Indep_Title ( 'MeV@A=aaa_Z=zz', 2, A, First, Last )
!
     Allocate ( icn(OD%IIN:OD%IN) )
     Do i = OD%IIN, OD%IN
        Do j = 1, CD%Number_Count
           If ( OD%A(j) .eq. 0 ) Then
              If ( OD%E(j) .le. CD%CE(j) ) Then
                 icn(i) = j
                 Exit
              End If
           Else
              If ( OD%E(i)*OD%A(i) .le. CD%CE(j) ) Then
                 icn(i) = j
                 Exit
              End If
           End If
        End Do
     End Do
!
     Allocate ( ind(OD%IIN:OD%IN,OD%IIE:OD%IE) )
     Allocate ( dep(OD%IIN:OD%IN,OD%IIE:OD%IE) )
     Do i = OD%IIE, OD%IE
        Do j = OD%IIN, OD%IN
           ind(j,i) = OD%E(i) * OD%A(j)                                       ! MeV/amu * amu
           dep(j,i) = OD%F(i,j) * ( OD%E(i)-OD%E(i-1) ) * CD%C(icn(j),j)      ! #/cm^2-MaV/amu-time / MeV/amu
        End Do
     End Do
!
     Call ED%Write_EXCEL_Data ( ind, dep )
!
     Deallocate ( First, Last, A, ind, dep, icn )
!
  End If
!
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
! Set up for Writing
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!
  Call ILD%Isotope_List_Flag ( OD )
!
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
! Find the database to convert OLTARIS input of all isotopes to the ones that 
!  actually are in the boundary condition
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!
  Call ILD%Isotope_Convert ( OD )
!
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
! Adjust the min and max energy (MeV) to lower and upper decade and
! Create the new interpolation energies (MeV)
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!
  Call MD%MCNP_Energy ( BINS, MME, ILD, OD )
!
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
! Do the interpolation (MeV vs #/cm^2-MeV-<time>)
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!
  Call MD%MCNP_Flux ( ILD, OD )
!
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
! Write out the interpolated data in MeV vs #/cm^2-MeV-<time>
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!
!********************************************************************************
! Write out in semi-human readable format for MCNP Data in EXCEL format
!    Energy: MeV
!    Flux: #/cm^2-MeV-<time>
!********************************************************************************
!
  Call ED%Initialize ( Quite )
  Call ED%set_Field_Size ( 14 )
  Call ED%set_Dep_Idx   ( 1, ILD%num_iso )
  Call ED%set_Indep_Idx ( 1, MD%MAXPTS )
  Call ED%set_Output_Filename ( 'MCNP_flu.txt' )
  Call ED%set_Dep_Title ( '#/cm^2-MeV-<t>', 0 )
  Allocate ( First(2), Last(2), A(1:ILD%num_iso,2) )
  First(1) =  7  ;  Last(1) =  9
  First(2) = 13  ;  Last(2) = 14
  A(:,1) = ILD%A
  A(:,2) = ILD%Z
  Call ED%set_Indep_Title ( 'MeV@A=aaa_Z=zz', 2, A, First, Last )
!
  Allocate ( ind(1:ILD%num_iso,1:MD%MAXPTS) )
  Allocate ( dep(1:ILD%num_iso,1:MD%MAXPTS) )
  Do i = 1, MD%MAXPTS
     Do j = 1, ILD%num_iso
        ind(j,i) = MD%E(i,j)
        dep(j,i) = MD%F(i,j)
     End Do
  End Do
!
  Call ED%Write_EXCEL_Data ( ind, dep )
!
  Deallocate ( First, Last, A, ind, dep )
!
!********************************************************************************
! Write out in semi-human readable format for MCNP Data in EXCEL format
!    Energy: MeV
!    Flux: #/cm^2-<time>
!********************************************************************************
!
  Call ED%Initialize ( Quite )
  Call ED%set_Field_Size ( 14 )
  Call ED%set_Dep_Idx   ( 1, ILD%num_iso )
  Call ED%set_Indep_Idx ( 1, MD%MAXPTS )
  Call ED%set_Output_Filename ( 'MCNP_cur.txt' )
  Call ED%set_Dep_Title ( '#/cm^2-MeV-<t>', 0 )
  Allocate ( First(2), Last(2), A(1:ILD%num_iso,2) )
  First(1) =  7  ;  Last(1) =  9
  First(2) = 13  ;  Last(2) = 14
  A(:,1) = ILD%A
  A(:,2) = ILD%Z
  Call ED%set_Indep_Title ( 'MeV@A=aaa_Z=zz', 2, A, First, Last )
!
  Allocate ( ind(1:ILD%num_iso,1:MD%MAXPTS) )
  Allocate ( dep(1:ILD%num_iso,1:MD%MAXPTS) )
  Do i = 1, MD%MAXPTS
     Do j = 1, ILD%num_iso
        ind(j,i) = MD%E(i,j)
        dep(j,i) = MD%F(i,j) * MD%DE(i,j)
     End Do
  End Do
!
  Call ED%Write_EXCEL_Data ( ind, dep )
!
  Deallocate ( First, Last, A, ind, dep )
!
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
! Create the energy distribution biasing values
! Create the isotope distribution biasing values (SB99)
! Integrate source to get WGT value
!     flux: #/cm^-<time>
!     Also sets T as the total integral
!     If the isotope is included in source only
! Set the Abundance distribution (SP99)
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!
  Call SD%SDEF_Setup ( OD, ILD, MD )
!
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
! Write out the data in SDEF Format
!     Energy: MeV
!     Flux: #/cm^2-<time>
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!
  Call SD%Write_SDEF ( OD, ILD, MD, BINS, tCEMIN, tEMIN, tEMAX )
!
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
! Write out the PHYS data
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!
  Call SD%Write_PHYS ( MME, OD, ILD, MD )
!
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
! End of program and end of compilation
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!
End Program oltaris2mcnp
