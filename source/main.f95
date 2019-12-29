program main

  use tools
  use output

  implicit none
  !===============variable declaration
  real, allocatable, dimension(:,:)                 :: obs, x, w, wn, a
  real, allocatable, dimension(:)                   :: z
  real, dimension(2)                                :: theta
  integer                                           :: tmax, kmax, i, io_error, unit

  !set global variables
  tmax = 500
  kmax = 5000
  theta = (/1.,1./)

  !output variables
  unit = 15

  !initialize arrays
  allocate(obs(tmax,kmax))
  allocate(x(tmax,kmax))
  allocate(w(tmax,kmax))
  allocate(wn(tmax,kmax))
  allocate(a(tmax,kmax))
  allocate(z(tmax))

  !===============INIT STARTING VALUES================
  !init initial x and observables
  do i=1, kmax
    x(1,i) = normal(0.0,2.0)
  end do

  do i=1, tmax
    obs(i,:) = normal(1.6,0.1)
  end do

  open(unit = unit, file='data/x0', iostat = io_error, status = 'replace')
  call  writeArrayCLEAN(unit, x(1,:), io_error)
  close(unit = unit, status='keep')

  !calculate weights
  do i=1, kmax
    w(1,i) = weight(x(1,:), obs(1,:), i, theta)
  end do

  !norm weights
  do i=1, kmax
    wn(1,i) = normweights(w(1,:),i)
  end do

  z(1) = zsmc(w,1)

  !===============SMC=================================
  do i=2, tmax
    call progInt(i, tmax)
    call smc(x, obs, a, w, wn, i, theta,z)
  end do

  !===============DATA OUTPUT=========================
  print*, "ML estimator: ", z

  do i=1, kmax
    obs(1,i) = normal(1.6,0.1)
  end do

  open(unit = unit, file='data/y0', iostat = io_error, status = 'replace')
  call writeArrayCLEAN(unit, obs(1,:), io_error)
  close(unit = unit, status='keep')

  open(unit = unit, file='data/xf', iostat = io_error, status = 'replace')
  call writeArrayCLEAN(unit, x(tmax,:), io_error)
  close(unit = unit, status='keep')

  open(unit = unit, file='data/z', iostat = io_error, status = 'replace')
  call writeArrayCLEAN(unit, z, io_error)
  close(unit = unit, status='keep')

  contains

end program
