!*****************************************************************************************
!>
!  Coverage-oriented tests for [[csv_module]]: options, edge cases, and error paths.
!  Every check is asserted; the program stops with an error if any check fails.

    program csv_test5

    use csv_module
    use iso_fortran_env, only: wp => real64, sp => real32, qp => real128

    implicit none

    integer :: n_failed = 0  !! number of failed checks

    write(*,*) ''
    write(*,*) '============================'
    write(*,*) ' csv_test_5 '
    write(*,*) '============================'
    write(*,*) ''

    call test_custom_options()
    call test_padding_matrix_append()
    call test_no_header_and_types()
    call test_uninitialized_and_bad_files()
    call test_split_edge_cases()

    if (n_failed > 0) then
        write(*,*) n_failed, ' checks FAILED'
        error stop 1
    end if
    write(*,*) 'PASSED'

    contains

!*****************************************************************************************
    subroutine check(cond, msg)
        !! record a failed check
        logical,intent(in) :: cond
        character(len=*),intent(in) :: msg
        if (.not. cond) then
            write(*,'(A)') 'FAILED: '//msg
            n_failed = n_failed + 1
        end if
    end subroutine check

    subroutine read_raw_lines(filename, lines)
        !! read a text file into an array of lines
        character(len=*),intent(in) :: filename
        character(len=100),dimension(:),allocatable,intent(out) :: lines
        integer :: iunit, istat, n
        character(len=100) :: buf
        open(newunit=iunit, file=filename, status='OLD', iostat=istat)
        call check(istat==0, 'open raw '//filename)
        n = 0
        do
            read(iunit,'(A)',iostat=istat) buf
            if (istat/=0) exit
            n = n + 1
        end do
        allocate(lines(n))
        rewind(iunit)
        do n = 1, size(lines)
            read(iunit,'(A)') lines(n)
        end do
        close(iunit)
    end subroutine read_raw_lines

    subroutine write_text(filename, lines)
        !! write lines to a text file
        character(len=*),intent(in) :: filename
        character(len=*),dimension(:),intent(in) :: lines
        integer :: iunit, i
        open(newunit=iunit, file=filename, status='REPLACE')
        do i = 1, size(lines)
            write(iunit,'(A)') trim(lines(i))
        end do
        close(iunit)
    end subroutine write_text

!*****************************************************************************************
!>
!  Custom quote/delimiter/logical strings, enclose-all quoting, quad reals,
!  integer formats, csv_string cells, unknown types, overfull rows, and
!  a small chunk size (forces multi-chunk line reads). Then read it back.

    subroutine test_custom_options()

    type(csv_file) :: f
    logical :: status_ok
    character(len=100),dimension(:),allocatable :: lines
    type(csv_string),dimension(:),allocatable :: hdr, cs_col
    integer,dimension(:),allocatable :: ivals
    real(qp),dimension(:),allocatable :: qvals
    real(wp),dimension(:),allocatable :: wvals
    real(sp),dimension(:),allocatable :: svals
    logical,dimension(:),allocatable :: lvals
    real(qp) :: qscalar
    character(len=10) :: cscalar
    type(csv_string) :: csscalar
    complex :: zscalar

    write(*,*) '--- test_custom_options'

    call f%initialize(quote="'", delimiter=';', enclose_all_in_quotes=.true., &
                      logical_true_string='Y', logical_false_string='N', &
                      chunk_size=4, verbose=.true.)
    call f%open('test5_options.csv', n_cols=3, status_ok=status_ok)
    call check(status_ok, 'open test5_options.csv')

    call f%add(['a','b','c'])
    call f%next_row()
    call f%add(1, int_fmt='(I3)')
    call f%add(2.0_qp, real_fmt='(F6.2)')
    call f%add(.true.)
    call f%next_row()
    call f%add(2)
    call f%add(3.0_qp)          ! default quad format
    call f%add(.false.)
    call f%next_row()
    call f%add(csv_string('hi  '), trim_str=.true.)
    call f%add(csv_string('x'))
    call f%add(cmplx(1.0,2.0))  ! unsupported type: written as an empty cell
    call f%next_row()
    call f%add(['p','q','r'])
    call f%add('s')             ! row is full: ignored
    call f%next_row()
    call f%close(status_ok)
    call check(status_ok, 'close test5_options.csv')

    call read_raw_lines('test5_options.csv', lines)
    call check(size(lines)==5, 'options: number of lines')
    call check(lines(1)=="'a';'b';'c'",    'options: line 1 = '//trim(lines(1)))
    call check(lines(2)=="'1';'2.00';'Y'", 'options: line 2 = '//trim(lines(2)))
    call check(lines(3)(1:4)=="'2';", 'options: line 3 = '//trim(lines(3)))
    call check(index(lines(3),"'N'")>0, 'options: line 3 logical = '//trim(lines(3)))
    call check(lines(4)=="'hi';'x';''",    'options: line 4 = '//trim(lines(4)))
    call check(lines(5)=="'p';'q';'r'",    'options: line 5 = '//trim(lines(5)))

    ! read it back:
    call f%initialize(quote="'", chunk_size=4, verbose=.true.)
    call f%read('test5_options.csv', header_row=1, delimiter=';', status_ok=status_ok)
    call check(status_ok, 'read test5_options.csv')

    call f%get_header(hdr, status_ok)
    call check(status_ok, 'get_header csv_string')
    call check(size(hdr)==3, 'header size')
    call check(hdr(1)%str=='a' .and. hdr(2)%str=='b' .and. hdr(3)%str=='c', 'header values')

    ! integer column: rows 3 and 4 do not convert
    call f%get(1, ivals, status_ok)
    call check(.not. status_ok, 'integer column conversion failure flagged')
    call check(all(ivals==[1,2,0,0]), 'integer column values')

    ! quad column: rows 3 and 4 do not convert
    call f%get(2, qvals, status_ok)
    call check(.not. status_ok, 'quad column conversion failure flagged')
    call check(abs(qvals(1)-2.0_qp)<1.0e-30_qp .and. abs(qvals(2)-3.0_qp)<1.0e-30_qp, 'quad column values')
    call check(all(qvals(3:4)==0.0_qp), 'quad column failed values are zero')

    call f%get(2, wvals, status_ok)
    call check(.not. status_ok .and. wvals(3)==0.0_wp, 'real64 column conversion failure')
    call f%get(2, svals, status_ok)
    call check(.not. status_ok .and. svals(3)==0.0_sp, 'real32 column conversion failure')

    ! 'Y'/'N' are not recognized logical strings when reading
    call f%get(3, lvals, status_ok)
    call check(.not. status_ok .and. .not. any(lvals), 'logical column conversion failure')

    ! invalid column numbers
    call f%get(0, ivals, status_ok)
    call check(.not. status_ok, 'column 0 is invalid')
    call f%get(99, ivals, status_ok)
    call check(.not. status_ok, 'column 99 is invalid')

    ! csv_string column
    call f%get(1, cs_col, status_ok)
    call check(status_ok, 'csv_string column')
    call check(cs_col(3)%str=='hi' .and. cs_col(4)%str=='p', 'csv_string column values')

    ! scalar gets
    call f%get(2, 2, qscalar, status_ok)
    call check(status_ok .and. abs(qscalar-3.0_qp)<1.0e-30_qp, 'quad scalar')
    call f%get(3, 3, cscalar, status_ok)
    call check(status_ok .and. cscalar=='', 'empty quoted cell')
    call f%get(1, 1, csscalar, status_ok)
    call check(status_ok .and. csscalar%str=='1', 'csv_string scalar')
    call f%get(1, 1, zscalar, status_ok)
    call check(.not. status_ok, 'unsupported scalar type')

    call f%destroy()

    end subroutine test_custom_options

!*****************************************************************************************
!>
!  Padding of partially filled rows (with and without quotes), `add_matrix`,
!  csv_string cells with default quoting, trimmed strings, and append mode.

    subroutine test_padding_matrix_append()

    type(csv_file) :: f
    logical :: status_ok
    character(len=100),dimension(:),allocatable :: lines
    integer,dimension(:),allocatable :: ivals
    integer,dimension(2,4) :: imat
    logical :: exists
    integer :: iunit, istat

    write(*,*) '--- test_padding_matrix_append'

    ! default options (strings enclosed in quotes)
    call f%initialize(verbose=.true.)
    call f%open('test5_pad.csv', n_cols=4, status_ok=status_ok)
    call check(status_ok, 'open test5_pad.csv')
    call f%add('a')
    call f%next_row()                           ! "a","","",""
    call f%add(csv_string('b  '), trim_str=.true.)
    call f%add('c  ', trim_str=.true.)
    call f%add(csv_string('d '))
    call f%add(1.5_sp)
    call f%next_row()
    call f%close(status_ok)

    call read_raw_lines('test5_pad.csv', lines)
    call check(size(lines)==2, 'pad: number of lines')
    call check(lines(1)=='"a","","",""', 'pad: quoted padding = '//trim(lines(1)))
    call check(lines(2)(1:13)=='"b","c","d ",', 'pad: csv_string cells = '//trim(lines(2)))

    ! no quotes: padding with bare delimiters
    call f%initialize(enclose_strings_in_quotes=.false.)
    call f%open('test5_pad2.csv', n_cols=4, status_ok=status_ok)
    call f%add(7)
    call f%next_row()                           ! 7,,,
    imat(1,:) = [1,2,3,4]
    imat(2,:) = [5,6,7,8]
    call f%add(imat)                            ! matrix: adds its own line breaks
    call f%close(status_ok)

    call read_raw_lines('test5_pad2.csv', lines)
    call check(size(lines)==3, 'pad2: number of lines')
    call check(lines(1)=='7,,,',    'pad2: bare padding = '//trim(lines(1)))
    call check(lines(2)=='1,2,3,4', 'pad2: matrix row 1 = '//trim(lines(2)))
    call check(lines(3)=='5,6,7,8', 'pad2: matrix row 2 = '//trim(lines(3)))

    ! append to the existing file
    call f%open('test5_pad2.csv', n_cols=4, status_ok=status_ok, append=.true.)
    call check(status_ok, 'open for append (existing)')
    call f%add([9,10,11,12])
    call f%next_row()
    call f%close(status_ok)

    call f%read('test5_pad2.csv', status_ok=status_ok)
    call check(status_ok, 'read appended file')
    call f%get(4, ivals, status_ok)
    call check(size(ivals)==4, 'appended file has 4 rows')
    call check(ivals(4)==12, 'appended value')

    ! append=.true. to a file that does not exist creates it
    inquire(file='test5_new.csv', exist=exists)
    if (exists) then
        open(newunit=iunit, file='test5_new.csv', iostat=istat)
        close(iunit, status='DELETE', iostat=istat)
    end if
    call f%open('test5_new.csv', n_cols=1, status_ok=status_ok, append=.true.)
    call check(status_ok, 'open for append (new file)')
    call f%add(42)
    call f%next_row()
    call f%close(status_ok)
    call read_raw_lines('test5_new.csv', lines)
    call check(size(lines)==1 .and. lines(1)=='42', 'append to new file')

    end subroutine test_padding_matrix_append

!*****************************************************************************************
!>
!  Reading a file without a header, header errors, and type inference.

    subroutine test_no_header_and_types()

    type(csv_file) :: f
    logical :: status_ok
    character(len=30),dimension(:),allocatable :: hdr_str
    type(csv_string),dimension(:),allocatable :: hdr_cs
    integer,dimension(:),allocatable :: itypes
    character(len=10),dimension(:),allocatable :: names

    write(*,*) '--- test_no_header_and_types'

    call write_text('test5_types.csv', ['1,2.5,true,abc  ', &
                                        '2,3.5,F,def     '])

    call f%initialize(verbose=.true.)
    call f%read('test5_types.csv', status_ok=status_ok)   ! no header_row
    call check(status_ok, 'read without header')

    call f%get_header(hdr_str, status_ok)
    call check(.not. status_ok, 'no header (character)')
    call f%get_header(hdr_cs, status_ok)
    call check(.not. status_ok, 'no header (csv_string)')

    call f%variable_types(itypes, status_ok)
    call check(status_ok, 'variable_types')
    call check(all(itypes==[csv_type_integer, csv_type_double, &
                            csv_type_logical, csv_type_string]), 'inferred types')

    call f%get(4, names, status_ok)
    call check(status_ok .and. names(1)=='abc' .and. names(2)=='def', 'character column')

    ! header_row=0 means no header either
    call f%read('test5_types.csv', header_row=0, status_ok=status_ok)
    call check(status_ok, 'read with header_row=0')
    call f%get(4, names, status_ok)
    call check(size(names)==2, 'header_row=0 keeps all rows')

    end subroutine test_no_header_and_types

!*****************************************************************************************
!>
!  Calls on a class with no data, and files that cannot be opened.

    subroutine test_uninitialized_and_bad_files()

    type(csv_file) :: f
    logical :: status_ok
    character(len=10),dimension(:,:),allocatable :: cdata
    character(len=10),dimension(:),allocatable :: cvec
    type(csv_string),dimension(:),allocatable :: csvec
    integer,dimension(:),allocatable :: ivec, itypes
    real(sp),dimension(:),allocatable :: svec
    real(wp),dimension(:),allocatable :: wvec
    real(qp),dimension(:),allocatable :: qvec
    logical,dimension(:),allocatable :: lvec

    write(*,*) '--- test_uninitialized_and_bad_files'

    call f%initialize(verbose=.true.)

    call f%get(cdata, status_ok);     call check(.not. status_ok, 'uninit: get data')
    call f%get(1, cvec, status_ok);   call check(.not. status_ok, 'uninit: character column')
    call f%get(1, csvec, status_ok);  call check(.not. status_ok, 'uninit: csv_string column')
    call f%get(1, ivec, status_ok);   call check(.not. status_ok, 'uninit: integer column')
    call f%get(1, svec, status_ok);   call check(.not. status_ok, 'uninit: real32 column')
    call f%get(1, wvec, status_ok);   call check(.not. status_ok, 'uninit: real64 column')
    call f%get(1, qvec, status_ok);   call check(.not. status_ok, 'uninit: real128 column')
    call f%get(1, lvec, status_ok);   call check(.not. status_ok, 'uninit: logical column')
    call f%variable_types(itypes, status_ok)
    call check(.not. status_ok, 'uninit: variable_types')

    call f%read('this_file_does_not_exist.csv', status_ok=status_ok)
    call check(.not. status_ok, 'read missing file')

    call f%open('this_dir_does_not_exist/out.csv', n_cols=1, status_ok=status_ok)
    call check(.not. status_ok, 'open in missing directory')

    end subroutine test_uninitialized_and_bad_files

!*****************************************************************************************
!>
!  Tokenizer edge cases: leading/trailing/empty cells, a single column,
!  a space delimiter, and skipped rows.

    subroutine test_split_edge_cases()

    type(csv_file) :: f
    logical :: status_ok
    character(len=10),dimension(:,:),allocatable :: cdata
    integer,dimension(:),allocatable :: ivals

    write(*,*) '--- test_split_edge_cases'

    call write_text('test5_split.csv', [',a,,b,', ',c,,d,'])
    call f%read('test5_split.csv', status_ok=status_ok)
    call check(status_ok, 'read split file')
    call f%get(cdata, status_ok)
    call check(size(cdata,2)==5, 'split: 5 columns')
    call check(all(cdata(1,:)==['  ','a ','  ','b ','  ']), 'split: row 1 cells')
    call check(all(cdata(2,:)==['  ','c ','  ','d ','  ']), 'split: row 2 cells')

    call write_text('test5_onecol.csv', ['10','20','30'])
    call f%read('test5_onecol.csv', skip_rows=[2,2], status_ok=status_ok)
    call check(status_ok, 'read single column')
    call f%get(1, ivals, status_ok)
    call check(status_ok .and. all(ivals==[10,30]), 'single column with skipped row')

    call write_text('test5_space.csv', ['1 2 3', '4 5 6'])
    call f%read('test5_space.csv', delimiter=' ', status_ok=status_ok)
    call check(status_ok, 'read space delimited')
    call f%get(3, ivals, status_ok)
    call check(status_ok .and. all(ivals==[3,6]), 'space delimited values')

    end subroutine test_split_edge_cases

    end program csv_test5
!*****************************************************************************************
