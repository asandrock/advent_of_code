program main
  use stdlib_string_type
  use stdlib_strings
  implicit none
  character(len=*), parameter :: filename = "input"
  integer :: u_input, stat
  character(len=80) :: msg
  !type(string_type) :: input
  character(len=1000) :: input

  type(string_type) :: pattern
  integer :: pos, current, j, step

  open(newunit=u_input, file=filename, iostat=stat, iomsg=msg)
  if (stat /= 0) print *, msg
  read(u_input, '(A)', iostat=stat, iomsg=msg) input
  if (stat /= 0) print *, msg
  close(u_input)
  print *, trim(input)

  pattern = 'roygbv'

  current = 1
  do j = 1, len(trim(input))
    !pos = find(pattern, slice(input, j, j))
    pos = find(pattern, input(j:j))
    step = pos - modulo(current, 6)
    if (step == 0) then
      step = 6
    else if (step < 0) then
      step = modulo(step, 6)
    end if
    current = current + step
    !print *, current, step, input(j:j)
  end do
  print *, current - 1
end program main
