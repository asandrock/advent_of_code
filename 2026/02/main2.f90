program main2
  use stdlib_string_type
  use stdlib_strings
  implicit none
  character(len=*), parameter :: filename = "input"
  integer :: u_input, stat
  character(len=80) :: msg
  character(len=1000) :: input_c

  type(string_type) :: pattern, input, reordered_input, current_color
  integer :: pos, current, j, k, step
  integer, allocatable :: counts(:)
 
  open(newunit=u_input, file=filename, iostat=stat, iomsg=msg)
  if (stat /= 0) print *, msg
  read(u_input, '(A)', iostat=stat, iomsg=msg) input_c
  if (stat /= 0) print *, msg
  close(u_input)
  input = trim(input_c)

  print *, input

  pattern = 'roygbv'

  allocate(counts(len(pattern)))
  do j = 1, len(pattern)
    counts(j) = count(input, slice(pattern, j, j))
  end do
  print *, counts

  reordered_input = ''
  current_color = 'r'
  if (counts(1) > 0) then
    do k = 1, counts(1)
      reordered_input = reordered_input // 'r'
    end do
  end if
  do j = len(pattern), 2, -1
    if (counts(j) > 0) then
      do k = 1, counts(j)
        reordered_input = reordered_input // slice(pattern, j, j)
      end do
    end if
  end do
  print *, reordered_input

  current = 1
  do j = 1, len(reordered_input)
    pos = find(pattern, slice(reordered_input, j, j))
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
end program main2
