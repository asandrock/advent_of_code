program main
  use stdlib_io
  use stdlib_logger, global => global_logger
  implicit none
  !character(len=*), parameter :: filename = "test_input"
  character(len=*), parameter :: filename = "input"
  integer, dimension(:,:), allocatable :: array_2d
  integer, dimension(:), allocatable :: ids, id_count, loc

  integer :: j, least_frequent(3)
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

  loc = minloc(id_count)
  j = loc(1)
  least_frequent(1) = ids(j)
  print *, 'Most frequent: ', least_frequent(1)
  masks(:, 1) = ids /= least_frequent(1)

  loc = minloc(id_count, mask=masks(:,1))
  j = loc(1)
  least_frequent(2) = ids(j)
  print *, 'Second least frequent: ', least_frequent(2)
  masks(:, 2) = ids /= least_frequent(2)

  loc = minloc(id_count, mask=masks(:,1) .and. masks(:,2))
  j = loc(1)
  least_frequent(3) = ids(j)
  print *, 'Third least frequent: ', least_frequent(3)

  print *, 'Product of three least frequent IDs: ', product(least_frequent)
end program main
