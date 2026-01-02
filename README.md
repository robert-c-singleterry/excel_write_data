# Description

This project writes a space delimited excel input file to plot data in excel or transfer the spreadsheet to Sigmaplot.  All routines are checked to run in a particular order.  The order is:

1. Initialize
2. set_Dep_Idx, set_Indep_Idx, set_Output_Filename, set_Field_Size
3. set_Dep_Title, set_Indep_Title
4. Write_Excel_Data

A single X (Indep) and many Y's (Dep) can be written.  Many X's and Many Y's can be written.  Each X is followed by all the Y's in column format.  The first row contains the names of the column data.

# Objects Created

Objects created: EXCEL_Write_Data

Public functions: none

Public subroutines:
- Initialize ( quite )
   * quite - a logical for generating debug output or not
- set_Output_Filename ( file )
   * file - Char(LEN=*), the output file name
- set_Field_Size ( Field_Size )
   * Field_Size - ikind, the size of the Dep and Indep column labels
- set_Dep_Idx ( Idx_Start, Idx_End )
   * Idx_Start - ikind, the starting index of the dependant data title string
   * Idx_End   - ikind, the ending   index of the dependant data title string
- set_Indep_Idx ( Idx_Start, Idx_End )
   * Idx_Start - ikind, the starting index of the independant data title string
   * Idx_End   - ikind, the ending   index of the independant data title string
- set_Dep_Title ( Title, Number, A=, First=, Last= )
   * Title  - Char(LEN=*),                        the actual or generic title of the Dep column of data
   * Number - ikind,                              the number of different title edits to make
   * A      - ikind, alloc, dimen(:,:), Optional: an integer array to use in the generic labels in title
   * First  - ikind, alloc, dimen(:),   Optional: an integer array deliniating the starting index into title for item
   * Last   - ikind, alloc, dimen(:),   Optional: an integer array deliniating the ending   index into title for item
- set_Indep_Title
   * Title  - Char(LEN=*),                        the actual or generic title of the Indep column of data
   * Number - ikind,                              the number of different title edits to make
   * A      - ikind, alloc, dimen(:,:), Optional: an integer array to use in the generic labels in title
   * First  - ikind, alloc, dimen(:),   Optional: an integer array deliniating the starting index into title for item
   * Last   - ikind, alloc, dimen(:),   Optional: an integer array deliniating the ending   index into title for item
- Write_Excel_Data ( indep, dep )
   * indep - rkind, alloc, dimen(:,:): The independant or X data
   * dep   - rkind, alloc, dimen(:,:): The dependant or Y data

Public data: none

Private parameters:
- Excel_Rows = 1048576
- Excel_Cols = 16384
- MAX_Field_Size = 24

# Use

```fortran
Use kind_parameters_mod
Use excel_write_data_mod
!
Integer(KIND=ikind), Allocatable, Dimension(:)   :: First, Last
Integer(KIND=ikind), Allocatable, Dimension(:,:) :: A
Real   (KIND=rkind), Allocatable, Dimension(:,:) :: dep, ind
Type ( EXCEL_Write_Data )                        :: ED
!
Call ED%Initialize ( .true. )                                    ! Deallocates all private data with debug not written
Call ED%set_Field_Size ( 14 )                                    ! The absolute size of the X and Y field labels
Call ED%set_Dep_Idx   ( 1, 5 )                                   ! The start and end index (number = 5-1+1)  of the Y's per X
Call ED%set_Indep_Idx ( 1, 20 )                                  ! The start and end index (number = 20-1+1) of the X's
Call ED%set_Output_Filename ( 'data1.txt' )                      ! The output file name
!
Call ED%set_Dep_Title ( '#/cm^2-<t>    ', 0 )                    ! The title of the Y data labels - in this case, a constant title
!
Allocate ( First(2), Last(2) )
First(1) =  7  ;  Last(1) =  9
First(2) = 13  ;  Last(2) = 14
Allocate ( A(1:5,2) )
Do j = 1, 2
   Do i = 1, 5
      A(i,j) = <whatever is necessary>
   End Do
End Do
Call ED%set_Indep_Title ( 'MeV@A=aaa_Z=zz', 2, A, First, Last )  ! The title of the X data labels, a generic title with data filled in
Deallocate ( First, Last, A )
!
Allocate ( ind(1:5,1:20) )
Allocate ( dep(1:5,1:20) )
Do i = 1, 20
   Do j = 1, 5
      ind(j,i) = <whatever is necessary>
      dep(j,i) = <whatever is necessary>
   End Do
End Do
Call ED%Write_EXCEL_Data ( ind, dep )                            ! Actually writes the file

```

# Called Objects

- kind_parameters_mod

# Testing

No extra testing is done.

# Left to do

1. ADD (or merge?) this to write a csv file output instead of a space delimited file
