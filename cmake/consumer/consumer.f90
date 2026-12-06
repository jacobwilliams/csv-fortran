!*****************************************************************************************
!>
!  Minimal program using csv-fortran from a downstream CMake project.

    program consumer

    use csv_module

    implicit none

    type(csv_file) :: f
    logical :: status_ok
    integer,dimension(:),allocatable :: x

    call f%open('consumer.csv', n_cols=2, status_ok=status_ok)
    if (.not. status_ok) error stop 'open failed'
    call f%add(['a','b'])
    call f%next_row()
    call f%add([1,2])
    call f%next_row()
    call f%close(status_ok)

    call f%read('consumer.csv', header_row=1, status_ok=status_ok)
    if (.not. status_ok) error stop 'read failed'
    call f%get(2, x, status_ok)
    if (.not. status_ok .or. x(1)/=2) error stop 'wrong value'

    write(*,*) 'consumer: PASSED'

    end program consumer
!*****************************************************************************************
