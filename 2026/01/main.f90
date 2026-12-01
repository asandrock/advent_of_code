program main
  use stdlib_io
  use stdlib_logger, global => global_logger
  implicit none
  !character(len=*), parameter :: filename = "test_input"
  character(len=*), parameter :: filename = "input"
  integer, dimension(:,:), allocatable :: array_2d
  integer, dimension(:), allocatable :: ids, id_count, loc

  integer :: j, most_frequent(3)
  logical, dimension(:,:), allocatable :: masks

  call global%log_message('Opening ' // filename)
  call loadtxt(filename, array_2d)

  call global%log_debug('Convert IDs from 2D array to 1D array')
  ids = reshape(array_2d, [size(array_2d)])

  call global%log_message('Count frequency of IDs')
  allocate(id_count(size(ids)), masks(size(ids), 2))
  do j = 1, size(ids)
    id_count(j) = count(ids == ids(j))
    print *, ids(j), id_count(j)
  end do

  loc = maxloc(id_count)
  j = loc(1)
  most_frequent(1) = ids(j)
  print *, 'Most frequent: ', most_frequent(1)
  masks(:, 1) = ids /= most_frequent(1)

  loc = maxloc(id_count, mask=masks(:,1))
  j = loc(1)
  most_frequent(2) = ids(j)
  print *, 'Second most frequent: ', most_frequent(2)
  masks(:, 2) = ids /= most_frequent(2)

  loc = maxloc(id_count, mask=masks(:,1) .and. masks(:,2))
  j = loc(1)
  most_frequent(3) = ids(j)
  print *, 'Third most frequent: ', most_frequent(3)

  print *, 'Product of three most frequent IDs: ', product(most_frequent)
end program main
