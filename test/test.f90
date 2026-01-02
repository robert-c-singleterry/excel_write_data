Program test
!
!********************************************************************************
! Modules Used
!********************************************************************************
!
  Use kind_parameters_mod
  Use excel_write_data_mod
!
!********************************************************************************
! Test file for taking data and creating an EXCEL comparible file
!********************************************************************************
! 
  Implicit None
!
!********************************************************************************
! Integer variables
!********************************************************************************
!
  Integer(KIND=ikind) :: i, j, LU
  Integer(KIND=ikind), Allocatable, Dimension(:)   :: First, Last
  Integer(KIND=ikind), Allocatable, Dimension(:,:) :: A
!
!********************************************************************************
! Real variables
!********************************************************************************
!
  Real(KIND=rkind), Parameter                   :: tol = 1.0e-13_rkind
  Real(KIND=rkind), Allocatable, Dimension(:,:) :: dep, ind, read_dep, read_ind
!
!********************************************************************************
! Character variables
!********************************************************************************
!
  Character(LEN=140) :: title
!
!********************************************************************************
! Logical variables
!********************************************************************************
!
  Logical :: exists, Quite
!
!********************************************************************************
! User type defined variables
!********************************************************************************
!
  Type ( EXCEL_Write_Data ) :: ED
!
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
! Test 1
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!
!********************************************************************************
! Write out the data in EXCEL format (2D: Many Xs and Many Ys)
!********************************************************************************
!
  Quite = .true.
  Call ED%Initialize ( Quite )
  Call ED%set_Field_Size ( 14 )
  Call ED%set_Dep_Idx   ( 1, 5 )
  Call ED%set_Indep_Idx ( 1, 20 )
  Call ED%set_Output_Filename ( 'data1.txt' )
  Call ED%set_Dep_Title ( '#/cm^2-<t>    ', 0 )
  Allocate ( First(2), Last(2) )
  First(1) =  7  ;  Last(1) =  9
  First(2) = 13  ;  Last(2) = 14
  Allocate ( A(1:5,2) )
  Do j = 1, 2
     Do i = 1, 5
        A(i,j) = j*i
     End Do
  End Do
  Call ED%set_Indep_Title ( 'MeV@A=aaa_Z=zz', 2, A, First, Last )
  Deallocate ( First, Last, A )
!
  Allocate ( ind(1:5,1:20) )
  Allocate ( dep(1:5,1:20) )
  Do i = 1, 20
     Do j = 1, 5
        ind(j,i) = real(i)*10.0_rkind + real(j)
        dep(j,i) = real(j)*10.0_rkind + real(i)
     End Do
  End Do
  Call ED%Write_EXCEL_Data ( ind, dep )
!
!********************************************************************************
! Check to see if file was written
!********************************************************************************
!
  Inquire ( file='data1.txt', exist=exists )
  If ( .not. exists ) Error Stop "data1.txt file was never written"
!
!********************************************************************************
! Read data file to check values
!********************************************************************************
!
  Allocate ( read_ind(1:5,1:20) )
  Allocate ( read_dep(1:5,1:20) )
  Open ( newunit=LU, file='data1.txt', status='old' )
  Read ( unit=LU, fmt='(a)' ) title
  Do i = 1, 20
     Read ( unit=LU, fmt=* ) ( read_ind(j,i), read_dep(j,i), j = 1, 5 )
  End Do
  Close ( unit=LU )
!
!********************************************************************************
! Check title
!********************************************************************************
!
  If ( Len_Trim(title) .ne. 140 ) Error Stop "Title length is not correct"
!
!********************************************************************************
! Check values
!********************************************************************************
!
  Do i = 1, 20
     Do j = 1, 5
        If ( absolute ( read_dep(j,i), dep(j,i), tol ) ) Then
           Write (*,*) 'i,j,re = ', i, j, abs(read_dep(j,i)-dep(j,i))/abs(dep(j,i))
           Error Stop "Dependent values do not match"
        End If
        If ( absolute ( read_ind(j,i), ind(j,i), tol ) ) Then
           Write (*,*) 'i,j,re = ', i, j, abs(read_ind(j,i)-ind(j,i))/abs(ind(j,i))
           Error Stop "Independent values do not match"
        End If
     End Do
  End Do
!
  Deallocate ( ind, dep, read_ind, read_dep )
!
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
! Test 2
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@@
!
!********************************************************************************
! Write out the data in EXCEL format (2D: Many Xs and Many Ys)
!********************************************************************************
!
  Quite = .false.
  Call ED%Initialize ( Quite )
  Call ED%set_Field_Size ( 14 )
  Call ED%set_Dep_Idx   ( 1, 5 )
  Call ED%set_Indep_Idx ( 1, 20 )
  Call ED%set_Output_Filename ( 'data2.txt' )
  Call ED%set_Dep_Title ( '#/cm^2-<t>    ', 0 )
  Allocate ( First(2), Last(2) )
  First(1) =  7  ;  Last(1) =  9
  First(2) = 13  ;  Last(2) = 14
  Allocate ( A(1:5,2) )
  Do j = 1, 2
     Do i = 1, 5
        A(i,j) = j*i
     End Do
  End Do
  Call ED%set_Indep_Title ( 'MeV@A=aaa_Z=zz', 2, A, First, Last )
  Deallocate ( First, Last, A )
!
  Allocate ( ind(1:5,1:20) )
  Allocate ( dep(1:5,1:20) )
  Do i = 1, 20
     Do j = 1, 5
        ind(j,i) = real(j)*10.0_rkind + real(i)
        dep(j,i) = real(i)*10.0_rkind + real(j)
     End Do
  End Do
  Call ED%Write_EXCEL_Data ( ind, dep )
!
!********************************************************************************
! Check to see if file was written
!********************************************************************************
!
  Inquire ( file='data2.txt', exist=exists )
  If ( .not. exists ) Error Stop "data2.txt file was never written"
!
!********************************************************************************
! Read data file to check values
!********************************************************************************
!
  Allocate ( read_ind(1:5,1:20) )
  Allocate ( read_dep(1:5,1:20) )
  Open ( newunit=LU, file='data2.txt', status='old' )
  Read ( unit=LU, fmt='(a)' ) title
  Do i = 1, 20
     Read ( unit=LU, fmt=* ) ( read_ind(j,i), read_dep(j,i), j = 1, 5 )
  End Do
  Close ( unit=LU )
!
!********************************************************************************
! Check title
!********************************************************************************
!
  If ( Len_Trim(title) .ne. 140 ) Error Stop "Title length is not correct"
!
!********************************************************************************
! Check values
!********************************************************************************
!
  Do i = 1, 20
     Do j = 1, 5
        If ( absolute ( read_dep(j,i), dep(j,i), tol ) ) Then
           Write (*,*) 'i,j,re = ', i, j, abs(read_dep(j,i)-dep(j,i))/abs(dep(j,i))
           Error Stop "Dependent values do not match"
        End If
        If ( absolute ( read_ind(j,i), ind(j,i), tol ) ) Then
           Write (*,*) 'i,j,re = ', i, j, abs(read_ind(j,i)-ind(j,i))/abs(ind(j,i))
           Error Stop "Independent values do not match"
        End If
     End Do
  End Do
!
  Deallocate ( ind, dep, read_ind, read_dep )
!
!********************************************************************************
! Test Passed
!********************************************************************************
!
  Print *, 'Test passed.'
!
Contains
!
  function absolute ( val, expect, tol ) result ( failed )
    implicit none
    real(KIND=rkind), Intent(in) :: val, expect, tol
    logical                      :: failed
    real(KIND=rkind)             :: re
    if ( expect .ne. 0.0_rkind ) Then
       re = abs(val-expect)/abs(expect)
    else
       re = abs(val-expect)
    end if
    if ( re .le. tol ) then
       failed = .false.
    else
       failed = .true.
    end If
!
 end function absolute
!
End Program test
