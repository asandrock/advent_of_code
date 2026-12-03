program main
  use stdlib_io
  use iso_fortran_env, only: error_unit, output_unit
  implicit none
  character(len=80) :: filename, msg
  integer :: stat, u_input

  character(len=:), allocatable :: line
  logical, dimension(:,:), allocatable :: area
  integer :: x, y, j, k, n_squares, side_length

  ! Command line parsing to avoid hard-coding filenames
  if (command_argument_count() == 0) then
    filename = 'input'
  else
    call get_command_argument(1, msg)
    filename = trim(msg)
  end if

  ! Read text file into logical area, where tree = .true.
  open(newunit=u_input, file=filename, status='old', iostat=stat, iomsg=msg)
  if (stat /= 0) write (unit=error_unit, fmt='(A)') msg
  call get_line(u_input, line, stat)
  side_length = len(line)
  allocate(area(side_length, side_length))
  y = 1
  do while (stat == 0)
    do x = 1, side_length
      area(y, x) = (line(x:x) == '#')
    end do
    !write (output_unit, *) line, count(area(y, :))
    call get_line(u_input, line, stat)
    y = y + 1
  end do
  close(unit=u_input)

  ! Iterate through area to find all squares and rotated squares
  n_squares = 0
  do x = 1, side_length - 1
    do y = 1, side_length - 1
      if (area(x, y)) then ! start at a tree
        do j = 1, min(side_length - x, side_length - y)
          do k = 0, side_length
            if (y + k > side_length .or. x - k < 1 .or. x + j - k < 1 .or. y + j + k > side_length) cycle
            if (area(x + j, y + k) .and. area(x - k, y + j) .and. area(x + j - k, y + j + k)) then
              n_squares = n_squares + 1
            end if
          end do
        end do
      end if
    end do
  end do

  write (unit=output_unit, fmt=*) 'Number of squares', n_squares
end program main
