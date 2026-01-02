Submodule ( excel_write_data_mod ) excel_write_data_smod
!
  Implicit None
!
Contains
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Write_EXCEL_Data
!
    Integer                                  :: i, j, a, ii, LU, etot, edec
    Character(LEN=Excel_Cols*MAX_Field_Size) :: title
    Character(LEN=2)                         :: cii, cetot, cedec
    Character(LEN=128)                       :: form, ccols
!
    If ( .not. ED%Error ) Then
!
       If ( ED%Initial_Set  .and.  ED%Dep_Set  .and.  ED%Indep_Set  .and.  ED%Output_Filename_Set  .and.  ED%Dep_Title_Set  .and.  ED%Indep_Title_Set  .and.  ED%Field_Size_Set ) Then
!
          If ( ( 2 * ( ED%idx_end(ED%Dep) - ED%idx_start(ED%Dep) + 1 ) ) .gt. Excel_Cols ) Then
             Write (*,'(a,i7,a,i7)') 'Too many columns for excel ', 2 * ( ED%idx_end(ED%Dep) - ED%idx_start(ED%Dep) + 1 ), ' when maximum is ', Excel_Cols
             ED%error = .true.
          End If
!
          If ( ( 2 * ( ED%idx_end(ED%Dep) - ED%idx_start(ED%Dep) + 1 ) * ED%Field_Size ) .gt. Excel_Cols*ED%Field_Size ) Then
             Write (*,'(a,i7,a,i7)') 'Too many characters for title ', 2 * ( ED%idx_end(ED%Dep) - ED%idx_start(ED%Dep) + 1 ) * ED%Field_Size, ' when maximum is ', Excel_Cols*ED%Field_Size
             ED%error = .true.
          End If
!
          If ( ( ED%idx_end(ED%Indep) - ED%idx_start(ED%Indep) + 1 ) .gt. Excel_Rows ) Then
             Write (*,'(a,i7,a,i7)') 'Too many columns for excel ', ( ED%idx_end(ED%Indep) - ED%idx_start(ED%Indep) + 1 ), ' when maximum is ', Excel_Rows
             ED%error = .true.
          End If
!
          If ( .not. ED%Error ) Then
!
             If ( .not. ED%Quite ) Write (*,*) 'Building Title'
!
             title = ' '
             a = 1
!
             Do i = ED%idx_start(ED%Dep), ED%idx_end(ED%Dep)
!
                If ( ED%Number(ED%Indep) .gt. 0 ) Then
                   Do j = 1, ED%Number(ED%Indep)
                      Do ii = 1, ED%Field_Size
                         If ( (ED%Last_Indep(j)-ED%First_Indep(j)+1) .eq. ii ) Then
                            Write ( cii, '(i2.2)' ) ii
                            Exit
                         End If
                      End Do
                      form = '(i' // cii // '.' // cii // ')'
                      Write ( ED%Title_Indep(ED%First_Indep(j):ED%Last_Indep(j)), form ) ED%A_Indep(i,j)
                   End Do
                End If
!
                title(a:a+ED%Field_Size-1) = ' ' // ED%Title_Indep
                a = a + ED%Field_Size
!
                If ( ED%Number(ED%Dep) .gt. 0 ) Then
                   Do j = 1, ED%Number(ED%Dep)
                      Do ii = 1, ED%Field_Size
                         If ( (ED%Last_Dep(j)-ED%First_Dep(j)+1) .eq. ii ) Then
                            Write ( cii, '(i2.2)' ) ii
                            Exit
                         End If
                      End Do
                      form = '(i' // cii // '.' // cii // ')'
                      Write ( ED%Title_Dep(ED%First_Dep(j):ED%Last_Dep(j)), form ) ED%A_Dep(i,j)
                   End Do
                End If
!
                title(a:a+ED%Field_Size-1) = ' ' // ED%Title_Dep
                a = a + ED%Field_Size
!
             End Do
!
             If ( .not. ED%Quite ) Write (*,*) 'Writting ', trim(ED%FILE)
!
             etot = ED%Field_Size - 1
             edec = etot - 7
             Write ( ccols, '(i5  )' ) 2 * ( ED%idx_end(ED%Dep) - ED%idx_start(ED%Dep) + 1 )
             Write ( cetot, '(i2.2)' ) etot
             Write ( cedec, '(i2.2)' ) edec
             form = '( :, ' // trim(ccols) // '( 1x, 1pe' // cetot // '.' // cedec // ' ) )'
!
             Open ( newunit=LU, file=ED%FILE, status='replace' )
             Write ( unit=LU, fmt='(a)' ) trim(title)
             Do i = ED%idx_start(ED%Indep), ED%idx_end(ED%Indep)
                Write ( LU, form ) ( ind(j,i), dep(j,i), j=ED%idx_start(ED%Dep),ED%idx_end(ED%Dep) )
             End Do
             Close ( unit=LU )
!
          Else
!
             Write (*,*) 'An error in exceeding limits occured'
!
          End If
!
       Else
!
          If ( .not. ED%Dep_Set             ) Write (*,*) 'Did not Call set_Dep_Idx'
          If ( .not. ED%Indep_Set           ) Write (*,*) 'Did not Call set_Indep_Idx'
          If ( .not. ED%Output_Filename_Set ) Write (*,*) 'Did not Call set_Output_Filename'
          If ( .not. ED%Dep_Title_Set       ) Write (*,*) 'Did not Call set_Dep_Title'
          If ( .not. ED%Indep_Title_Set     ) Write (*,*) 'Did not Call set_Indep_Title'
          If ( .not. ED%Field_Size_Set      ) Write (*,*) 'Did not Call set_Field_Size'
          ED%Error = .true.
!
       End If
!
    Else
!
       Write (*,*) 'A previous error occured'
!
    End If
!
    If ( ED%Error ) Then
       Error Stop 'Aborting Write_EXCEL_Data'
    End If
!
  End Procedure Write_EXCEL_Data
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure Initialize
!
     ED%Error               = .false.
!
     ED%Dep_Set             = .false.
     ED%Indep_Set           = .false.
     ED%Output_Filename_Set = .false.
     ED%Dep_Title_Set       = .false.
     ED%Indep_Title_Set     = .false.
     ED%Field_Size_Set      = .false.
!
     If ( Allocated(ED%idx_start) ) Deallocate(ED%idx_start)
     Allocate ( ED%idx_start(ED%Dep:ED%Indep) )
!
     If ( Allocated(ED%idx_end) ) Deallocate(ED%idx_end)
     Allocate ( ED%idx_end(ED%Dep:ED%Indep) )
!
     If ( Allocated(ED%Number) ) Deallocate(ED%Number)
     Allocate ( ED%Number(ED%Dep:ED%Indep) )
!
     If ( Allocated(ED%Title_Dep)   ) Deallocate(ED%Title_Dep)
     If ( Allocated(ED%Title_Indep) ) Deallocate(ED%Title_Indep)
!
     If ( Allocated(ED%First_Dep)   ) Deallocate(ED%First_Dep)
     If ( Allocated(ED%First_Indep) ) Deallocate(ED%First_Indep)
!
     If ( Allocated(ED%Last_Dep)    ) Deallocate(ED%Last_Dep)
     If ( Allocated(ED%Last_Indep)  ) Deallocate(ED%Last_Indep)
!
     If ( Allocated(ED%A_Dep)       ) Deallocate(ED%A_Dep)
     If ( Allocated(ED%A_Indep)     ) Deallocate(ED%A_Indep)
!
     If ( Present(Quite) ) Then
        ED%Quite = Quite
        If ( .not. ED%Quite ) Write (*,*) 'Quite is off'
     Else
        ED%Quite = .true.
     End If
!
     ED%Initial_Set         = .true.
!
  End Procedure Initialize
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_Dep_Idx
     If ( ED%Initial_Set ) Then
        ED%idx_start(ED%Dep) = Idx_Start
        ED%idx_end  (ED%Dep) = Idx_End
        ED%Dep_Set        = .true.
        If ( .not. ED%Quite ) Write (*,*) 'Dep Idx: ', ED%idx_start(ED%Dep),  ED%idx_end  (ED%Dep)
     Else
        Write (*,*) 'Please Call Initialize first'
        ED%Error = .true.
     End If
  End Procedure set_Dep_Idx
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_Indep_Idx
     If ( ED%Initial_Set ) Then
        ED%idx_start(ED%Indep) = Idx_Start
        ED%idx_end  (ED%Indep) = Idx_End
        ED%Indep_Set        = .true.
        If ( .not. ED%Quite ) Write (*,*) 'Indep Idx: ', ED%idx_start(ED%Indep),  ED%idx_end  (ED%Indep)
     Else
        Write (*,*) 'Please Call Initialize first'
        ED%Error = .true.
     End If
  End Procedure set_Indep_Idx
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_Output_Filename
     If ( ED%Initial_Set ) Then
        ED%FILE = FILE
        ED%Output_Filename_Set = .true.
        If ( .not. ED%Quite ) Write (*,*) 'Output Filename: ', trim(ED%FILE)
     Else
        Write (*,*) 'Please Call Initialize first'
        ED%Error = .true.
     End If
  End Procedure set_Output_Filename
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_Field_Size
     If ( ED%Initial_Set ) Then
        ED%Field_Size = Field_Size + 1
        ED%Field_Size_Set = .true.
        If ( .not. ED%Quite ) Write (*,*) 'Output Field Size: ', ED%Field_Size
     Else
        Write (*,*) 'Please Call Initialize first'
        ED%Error = .true.
     End If
  End Procedure set_Field_Size
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_Dep_Title
!
     Integer :: i, j, idx
!
     idx = ED%Dep
     If ( .not. ED%Quite ) Write (*,*) 'In set_Dep_Title'
!
     If ( ED%Initial_Set  .and. ED%Field_Size_Set ) Then
!
        If ( Allocated ( ED%Title_Dep ) ) Deallocate ( ED%Title_Dep )
        Allocate ( Character(LEN=ED%Field_Size) :: ED%Title_Dep )
        If ( .not. ED%Quite ) Write (*,*) 'Title_Dep Allocated'
!
        ED%Title_Dep = Title
        If ( .not. ED%Quite ) Write (*,*) 'Title_Dep: ', ED%Title_Dep
!
        ED%Number(idx) = Number
        If ( .not. ED%Quite ) Write (*,*) 'Number: ', ED%Number(idx)
!
        If ( Number .gt. 0 ) Then
           If ( Present(A)  .and.  Present(First)  .and.  Present(Last) ) Then
!
              If ( Allocated ( ED%First_Dep ) ) Deallocate ( ED%First_Dep )
              Allocate ( ED%First_Dep( ED%Number(idx)) )
              If ( .not. ED%Quite ) Write (*,*) 'First_Dep Allocated'
              ED%First_Dep = First
              If ( .not. ED%Quite ) Write (*,*) 'First_Dep: ', ED%First_Dep
!
              If ( Allocated ( ED%Last_Dep  ) ) Deallocate ( ED%Last_Dep )
              Allocate ( ED%Last_Dep ( ED%Number(idx)) )
              If ( .not. ED%Quite ) Write (*,*) 'Last_Dep Allocated'
              ED%Last_Dep  = Last
              If ( .not. ED%Quite ) Write (*,*) 'Last_Dep: ', ED%Last_Dep
!
              If ( Allocated ( ED%A_Dep     ) ) Deallocate ( ED%A_Dep )
              Allocate ( ED%A_Dep ( Size(A,Dim=1), ED%Number(idx) ) )
              If ( .not. ED%Quite ) Write (*,*) 'A_Dep Allocated'
              ED%A_Dep     = A
              Do i = 1, Size(A,Dim=1)
                 If ( .not. ED%Quite ) Write (*,*) 'A_Dep: ', (ED%A_Dep(i,j),j=1,ED%Number(idx))
              End Do
!
           Else
!
              Write (*,*) 'Dependent Title Number > 0 but no A, First, Last passed'
              ED%Error = .true.
!
           End If
        End If
!
        ED%Dep_Title_Set = .true.
        If ( .not. ED%Quite ) Write (*,*) 'set_Dep_Title successful'
!
     Else
!
        Write (*,*) 'Please Call Initialize first'
        ED%Error = .true.
!
     End If
!
  End Procedure set_Dep_Title
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
  Module Procedure set_Indep_Title
!
     Integer :: i, j, idx
!
     idx = ED%Indep
     If ( .not. ED%Quite ) Write (*,*) 'In set_Indep_Title'
!
     If ( ED%Initial_Set  .and.  ED%Field_Size_Set ) Then
!
        If ( Allocated ( ED%Title_Indep ) ) Deallocate ( ED%Title_Indep )
        Allocate ( Character(LEN=ED%Field_Size) :: ED%Title_Indep )
        If ( .not. ED%Quite ) Write (*,*) 'Title_Indep Allocated'
!
        ED%Title_Indep = Title
        If ( .not. ED%Quite ) Write (*,*) 'Title_Indep: ', ED%Title_Indep
!
        ED%Number(idx) = Number
        If ( .not. ED%Quite ) Write (*,*) 'Number: ', ED%Number(idx)
!
        If ( Number .gt. 0 ) Then
           If ( Present(A)  .and.  Present(First)  .and.  Present(Last) ) Then
!
              If ( Allocated ( ED%First_Indep ) ) Deallocate ( ED%First_Indep )
              Allocate ( ED%First_Indep ( ED%Number(idx)) )
              If ( .not. ED%Quite ) Write (*,*) 'First_Indep Allocated'
              ED%First_Indep = First
              If ( .not. ED%Quite ) Write (*,*) 'First_Indep: ', ED%First_Indep
!
              If ( Allocated ( ED%Last_Indep  ) ) Deallocate ( ED%Last_Indep )
              Allocate ( ED%Last_Indep  ( ED%Number(idx)) )
              If ( .not. ED%Quite ) Write (*,*) 'Last_Indep Allocated'
              ED%Last_Indep  = Last
              If ( .not. ED%Quite ) Write (*,*) 'Last_Indep: ', ED%Last_Indep
!
              If ( Allocated ( ED%A_Indep     ) ) Deallocate ( ED%A_Indep )
              Allocate ( ED%A_Indep ( Size(A,Dim=1), ED%Number(idx) ) )
              If ( .not. ED%Quite ) Write (*,*) 'A_Indep Allocated'
              ED%A_Indep     = A
              Do i = 1, Size(A,Dim=1)
                 If ( .not. ED%Quite ) Write (*,*) 'A_Indep: ', (ED%A_Indep(i,j),j=1,ED%Number(idx))
              End Do
!
           Else
!
              Write (*,*) 'Independent Title Number > 0 but no A, First, Last passed'
              ED%Error = .true.
!
           End If
        End If
!
        ED%Indep_Title_Set = .true.
        If ( .not. ED%Quite ) Write (*,*) 'set_Indep_Title successful'
!
     Else
!
        Write (*,*) 'Please Call Initialize first'
        ED%Error = .true.
!
     End If
!
  End Procedure set_Indep_Title
!
!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!!
!
End Submodule excel_write_data_smod
