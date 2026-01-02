Module isotopes_read_data_mod
!
  Use kind_parameters_mod
  Use oltaris_data_mod
!
  Implicit None
!
  Private
  Public :: Isotope_Read_Data
!
  Type Isotope_Read_Data
  Contains
     Procedure, Private :: Convert_Name_AZ
     Procedure, Private :: Convert_AZ_Name
     Procedure, Public  :: Read_Isotopes
  End Type Isotope_Read_Data
!
  Integer,          Parameter, Dimension(59) :: Z_59 = [ 00,         01,         01,         01,         02,         &   !  1
                                                         02,         03,         03,         04,         04,         &   !  2
                                                         05,         05,         06,         06,         07,         &   !  3
                                                         07,         08,         08,         09,         09,         &   !  4
                                                         10,         10,         10,         11,         12,         &   !  5
                                                         12,         12,         13,         14,         15,         &   !  6
                                                         16,         16,         16,         17,         18,         &   !  7
                                                         17,         18,         19,         18,         19,         &   !  8
                                                         20,         20,         20,         21,         22,         &   !  9
                                                         22,         22,         22,         13,         23,         &   ! 10
                                                         24,         24,         24,         25,         25,         &   ! 11
                                                         26,         26,         27,         28                        ] ! 12
  Integer,          Parameter, Dimension(59) :: A_59 = [ 01,         01,         02,         03,         03,         &   !  1
                                                         04,         06,         07,         08,         09,         &   !  2
                                                         10,         11,         12,         13,         14,         &   !  3
                                                         15,         16,         17,         18,         19,         &   !  4
                                                         20,         21,         22,         23,         24,         &   !  5
                                                         25,         26,         27,         28,         29,         &   !  6
                                                         30,         31,         32,         33,         34,         &   !  7
                                                         35,         36,         37,         38,         39,         &   !  8
                                                         40,         41,         42,         43,         44,         &   !  9
                                                         45,         46,         47,         48,         49,         &   ! 10
                                                         50,         51,         52,         53,         54,         &   ! 11
                                                         55,         56,         57,         58                        ] ! 12
  Character(LEN=8), Parameter, Dimension(59) :: N_59 = [ 'neutron ', 'proton  ', 'deuteron', 'triton  ', 'helion  ', &   !  1
                                                         'alpha   ', 'Li6     ', 'Li7     ', 'Be8     ', 'Be9     ', &   !  2
                                                         'B10     ', 'B11     ', 'C12     ', 'C13     ', 'N14     ', &   !  3
                                                         'N15     ', 'O16     ', 'O17     ', 'F18     ', 'F19     ', &   !  4
                                                         'Ne20    ', 'Ne21    ', 'Ne22    ', 'Na23    ', 'Mg24    ', &   !  5
                                                         'Mg25    ', 'Mg26    ', 'Al27    ', 'Si28    ', 'P29     ', &   !  6
                                                         'S30     ', 'S31     ', 'S32     ', 'Cl33    ', 'Ar34    ', &   !  7
                                                         'Cl35    ', 'Ar36    ', 'K37     ', 'Ar38    ', 'K39     ', &   !  8
                                                         'Ca40    ', 'Ca41    ', 'Ca42    ', 'Sc43    ', 'Ti44    ', &   !  9
                                                         'Ti45    ', 'Ti46    ', 'Ti47    ', 'V48     ', 'V49     ', &   ! 10
                                                         'Cr50    ', 'Cr51    ', 'Cr52    ', 'Mn53    ', 'Mn54    ', &   ! 11
                                                         'Fe55    ', 'Fe56    ', 'Co57    ', 'Ni58    '                ] ! 12
  Integer,          Parameter, Dimension(135) :: Z_135 = [                                                        &
                                                           00,        01,        01,        01,        02,        &
                                                           02,        03,        03,        04,        04,        &
                                                           04,        05,        05,        06,        06,        &
                                                           07,        07,        08,        08,        09,        &
                                                           08,        09,        09,        10,        09,        &
                                                           10,        09,        10,        11,        10,        &
                                                           11,        11,        12,        11,        12,        &
                                                           11,        12,        13,        12,        13,        &
                                                           13,        14,        13,        14,        15,        &
                                                           13,        14,        15,        14,        15,        &
                                                           15,        16,        15,        16,        15,        &
                                                           16,        17,        15,        16,        17,        &
                                                           16,        17,        18,        17,        18,        &
                                                           17,        18,        19,        17,        18,        &
                                                           19,        17,        18,        19,        20,        &
                                                           18,        19,        20,        19,        20,        &
                                                           19,        20,        21,        19,        20,        &
                                                           21,        20,        21,        20,        21,        &
                                                           22,        21,        22,        23,        21,        &
                                                           22,        23,        21,        22,        23,        &
                                                           22,        23,        24,        22,        23,        &
                                                           24,        23,        24,        25,        23,        &
                                                           24,        25,        24,        25,        24,        &
                                                           25,        26,        27,        25,        26,        &
                                                           27,        25,        26,        27,        26,        &
                                                           27,        26,        27,        28,        27,        &
                                                           28,        27,        28,        28,        28         &
                                                         ]
  Integer,          Parameter, Dimension(135) :: A_135 = [                                                        &
                                                           01,        01,        02,        03,        03,        &
                                                           04,        06,        07,        07,        09,        &
                                                           10,        10,        11,        12,        13,        &
                                                           14,        15,        16,        17,        17,        &
                                                           18,        18,        19,        19,        20,        &
                                                           20,        21,        21,        21,        22,        &
                                                           22,        23,        23,        24,        24,        &
                                                           25,        25,        25,        26,        26,        &
                                                           27,        27,        28,        28,        28,        &
                                                           29,        29,        29,        30,        30,        &
                                                           31,        31,        32,        32,        33,        &
                                                           33,        33,        34,        34,        34,        &
                                                           35,        35,        35,        36,        36,        &
                                                           37,        37,        37,        38,        38,        &
                                                           38,        39,        39,        39,        39,        &
                                                           40,        40,        40,        41,        41,        &
                                                           42,        42,        42,        43,        43,        &
                                                           43,        44,        44,        45,        45,        &
                                                           45,        46,        46,        46,        47,        &
                                                           47,        47,        48,        48,        48,        &
                                                           49,        49,        49,        50,        50,        &
                                                           50,        51,        51,        51,        52,        &
                                                           52,        52,        53,        53,        54,        &
                                                           54,        54,        54,        55,        55,        &
                                                           55,        56,        56,        56,        57,        &
                                                           57,        58,        58,        58,        59,        &
                                                           59,        60,        60,        61,        62         &
                                                         ]
  Character(LEN=8), Parameter, Dimension(135) :: N_135 = [                                                             &
                                                           'neutron ', 'proton  ', 'deuteron', 'triton  ', 'helion  ', &
                                                           'alpha   ', 'Li6     ', 'Li7     ', 'Be7     ', 'Be9     ', &
                                                           'Be10    ', 'B10     ', 'B11     ', 'C12     ', 'C13     ', &
                                                           'N14     ', 'N15     ', 'O16     ', 'O17     ', 'F17     ', &
                                                           'O18     ', 'F18     ', 'F19     ', 'Ne19    ', 'F20     ', &
                                                           'Ne20    ', 'F21     ', 'Ne21    ', 'Na21    ', 'Ne22    ', &
                                                           'Na22    ', 'Na23    ', 'Mg23    ', 'Na24    ', 'Mg24    ', &
                                                           'Na25    ', 'Mg25    ', 'Al25    ', 'Mg26    ', 'Al26    ', &
                                                           'Al27    ', 'Si27    ', 'Al28    ', 'Si28    ', 'P28     ', &
                                                           'Al29    ', 'Si29    ', 'P29     ', 'Si30    ', 'P30     ', &
                                                           'P31     ', 'S31     ', 'P32     ', 'S32     ', 'P33     ', &
                                                           'S33     ', 'Cl33    ', 'P34     ', 'S34     ', 'Cl34    ', &
                                                           'S35     ', 'Cl35    ', 'Ar35    ', 'Cl36    ', 'Ar36    ', &
                                                           'Cl37    ', 'Ar37    ', 'K37     ', 'Cl38    ', 'Ar38    ', &
                                                           'K38     ', 'Cl39    ', 'Ar39    ', 'K39     ', 'Ca39    ', &
                                                           'Ar40    ', 'K40     ', 'Ca40    ', 'K41     ', 'Ca41    ', &
                                                           'K42     ', 'Ca42    ', 'Sc42    ', 'K43     ', 'Ca43    ', &
                                                           'Sc43    ', 'Ca44    ', 'Sc44    ', 'Ca45    ', 'Sc45    ', &
                                                           'Ti45    ', 'Sc46    ', 'Ti46    ', 'V46     ', 'Sc47    ', &
                                                           'Ti47    ', 'V47     ', 'Sc48    ', 'Ti48    ', 'V48     ', &
                                                           'Ti49    ', 'V49     ', 'Cr49    ', 'Ti50    ', 'V50     ', &
                                                           'Cr50    ', 'V51     ', 'Cr51    ', 'Mn51    ', 'V52     ', &
                                                           'Cr52    ', 'Mn52    ', 'Cr53    ', 'Mn53    ', 'Cr54    ', &
                                                           'Mn54    ', 'Fe54    ', 'Co54    ', 'Mn55    ', 'Fe55    ', &
                                                           'Co55    ', 'Mn56    ', 'Fe56    ', 'Co56    ', 'Fe57    ', &
                                                           'Co57    ', 'Fe58    ', 'Co58    ', 'Ni58    ', 'Co59    ', &
                                                           'Ni59    ', 'Co60    ', 'Ni60    ', 'Ni61    ', 'Ni62    '  &
                                                         ]
  Character(LEN=2), Parameter, Dimension(29) :: Isot = [ 'Nu',       'H ',       'He',       'Li',       'Be',       &
                                                         'B ',       'C ',       'N ',       'O ',       'F ',       &
                                                         'Ne',       'Na',       'Mg',       'Al',       'Si',       &
                                                         'P ',       'S ',       'Cl',       'Ar',       'K ',       &
                                                         'Ca',       'Sc',       'Ti',       'V ',       'Cr',       &
                                                         'Mn',       'Fe',       'Co',       'Ni'                      ]
!
  Interface
!
     Module Subroutine Read_Isotopes ( ID, OD, Type, LU )
       Implicit None
       Class ( Isotope_Read_Data ), Intent(out)   :: ID
       Type ( OLTARIS_Data),        Intent(inout) :: OD
       Integer(KIND=ikind),         Intent(in)    :: Type, LU
     End Subroutine Read_Isotopes
!
     Module Subroutine Convert_Name_AZ ( ID, indx, OD )
       Implicit None
       Class ( Isotope_Read_Data ), Intent(inout) :: ID
       Type ( OLTARIS_Data),        Intent(inout) :: OD
       Integer(KIND=ikind),         Intent(in)    :: indx
     End Subroutine Convert_Name_AZ
!
     Module Subroutine Convert_AZ_Name ( ID, indx, OD )
       Implicit None
       Class ( Isotope_Read_Data ), Intent(inout) :: ID
       Type ( OLTARIS_Data),        Intent(inout) :: OD
       Integer(KIND=ikind),         Intent(in)    :: indx
     End Subroutine Convert_AZ_Name
!
  End Interface
!
End Module isotopes_read_data_mod
