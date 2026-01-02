Module excel_write_data_mod
!
  Use kind_parameters_mod
!
  Implicit None
!
  Private
  Public :: EXCEL_Write_Data
!
  Type EXCEL_Write_Data
!
     Private
!
     Integer(KIND=ikind)                              :: Dep=1, Indep=2, Field_Size
!
     Integer(KIND=ikind), Allocatable, Dimension(:)   :: idx_start, idx_end
!
     Character(LEN=1024)                              :: FILE
!
     Logical                                          :: Error, Quite, Initial_Set, Dep_Set, Indep_Set, Output_Filename_Set, Dep_Title_Set, Indep_Title_Set, Field_Size_Set
!
     Character(LEN=:),    Allocatable                 :: Title_Dep, Title_Indep
     Integer(KIND=ikind), Allocatable, Dimension(:)   :: Number
     Integer(KIND=ikind), Allocatable, Dimension(:)   :: First_Dep, Last_Dep, First_Indep, Last_Indep
     Integer(KIND=ikind), Allocatable, Dimension(:,:) :: A_Dep, A_Indep
!
  Contains
!
     Procedure, Public  :: Initialize, set_Output_Filename, set_Field_Size
     Procedure, Public  :: set_Dep_Idx, set_Indep_Idx
     Procedure, Public  :: set_Dep_Title, set_Indep_Title
     Procedure, Public  :: Write_Excel_Data
!
  End type EXCEL_Write_Data
!
  Integer(KIND=ikind), Parameter :: Excel_Rows=1048576, Excel_Cols=16384, MAX_Field_Size=24
!
  Interface
!
     Module Subroutine Initialize ( ED, Quite )
       Implicit None
       Class ( EXCEL_Write_Data ), Intent(inout) :: ED
       Logical, Optional,          Intent(in)    :: Quite
     End Subroutine Initialize
!
     Module Subroutine set_Dep_Idx ( ED, Idx_Start, Idx_End )
       Implicit None
       Class ( EXCEL_Write_Data ), Intent(inout) :: ED
       Integer(KIND=ikind),        Intent(in)    :: Idx_Start, Idx_End
     End Subroutine set_Dep_Idx
!
     Module Subroutine set_Indep_Idx ( ED, Idx_Start, Idx_End )
       Implicit None
       Class ( EXCEL_Write_Data ), Intent(inout) :: ED
       Integer(KIND=ikind),        Intent(in)    :: Idx_Start, Idx_End
     End Subroutine set_Indep_Idx
!
     Module Subroutine set_Output_Filename ( ED, FILE )
       Implicit None
       Class ( EXCEL_Write_Data ), Intent(inout) :: ED
       Character(LEN=*),           Intent(in)    :: FILE
     End Subroutine set_Output_Filename
!
     Module Subroutine set_Field_Size ( ED, Field_Size )
       Implicit None
       Class ( EXCEL_Write_Data ), Intent(inout) :: ED
       Integer(KIND=ikind),        Intent(in)    :: Field_Size
     End Subroutine set_Field_Size
!
     Module Subroutine set_Dep_Title ( ED, Title, Number, A, First, Last )
       Implicit None
       Class ( EXCEL_Write_Data ),                                 Intent(inout) :: ED
       Character(LEN=14),                                          Intent(in)    :: Title
       Integer(KIND=ikind),                                        Intent(in)    :: Number
       Integer(KIND=ikind), Optional, Allocatable, Dimension(:,:), Intent(in)    :: A
       Integer(KIND=ikind), Optional, Allocatable, Dimension(:),   Intent(in)    :: First, Last
     End Subroutine set_Dep_Title
!
     Module Subroutine set_Indep_Title ( ED, Title, Number, A, First, Last )
       Implicit None
       Class ( EXCEL_Write_Data ),                                 Intent(inout) :: ED
       Character(LEN=14),                                          Intent(in)    :: Title
       Integer(KIND=ikind),                                        Intent(in)    :: Number
       Integer(KIND=ikind), Optional, Allocatable, Dimension(:,:), Intent(in)    :: A
       Integer(KIND=ikind), Optional, Allocatable, Dimension(:),   Intent(in)    :: First, Last
     End Subroutine set_Indep_Title
!
     Module Subroutine Write_EXCEL_Data ( ED, ind, dep )
       Implicit None
       Class ( EXCEL_Write_Data ),                    Intent(inout) :: ED
       Real(KIND=rkind), Allocatable, Dimension(:,:), Intent(in)    :: ind, dep
     End Subroutine Write_EXCEL_Data
!
  End Interface
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Module excel_write_data_mod
