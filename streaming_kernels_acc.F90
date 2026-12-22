module streaming_kernels_par
  implicit none

  integer, parameter :: dp = kind(1.0d0)

contains

!
! BS1 - entry-wise copy of an array
!

subroutine bs1_v1(n, a, b)
  integer, intent(in) :: n
  real(dp), intent(in) :: a(n)
  real(dp), intent(out) :: b(n)
  !$acc kernels copyin(a(1:n)) copyout(b(1:n))
  b = a
  !$acc end kernels
end subroutine

subroutine bs1_v2(n, a, b)
  integer, intent(in) :: n
  real(dp), intent(in) :: a(n)
  real(dp), intent(out) :: b(n)
  integer :: i
  !$acc parallel loop copyin(a(1:n)) copyout(b(1:n))
  do i = 1, n
    b(i) = a(i)
  end do
end subroutine

subroutine bs1_v3(n, a, b)
  integer, intent(in) :: n
  real(dp), intent(in) :: a(n)
  real(dp), intent(out) :: b(n)
  !$acc update device(a(1:n))
  !$acc update device(b(1:n))
  !$acc parallel loop present(a, b)
  do i = 1, n
    b(i) = a(i)
  end do
  !$acc update host(b(1:n))
end subroutine

!
! BS2 -- scaled in-place addition of two arrays
!

subroutine bs2_v1(n, alpha, x, beta, y)
  integer, intent(in) :: n
  real(dp), intent(in) :: alpha, x(n), beta
  real(dp), intent(inout) :: y(n)
  !$acc kernels copyin(x(1:n)) copy(y(1:n))
  y = alpha * x + beta * y
  !$acc end kernels
end subroutine

subroutine bs2_v2(n, alpha, x, beta, y)
  integer, intent(in) :: n
  real(dp), intent(in) :: alpha, x(n), beta
  real(dp), intent(inout) :: y(n)
  integer :: i
  !$acc parallel loop copyin(x(1:n)) copy(y(1:n))
  do i = 1, n
    y(i) = alpha * x(i) + beta * y(i)
  end do
end subroutine

!
! BS3 -- reduction kernel for computing vector norm
!

subroutine bs3_v1(n, a, nrm)
  integer, intent(in) :: n
  real(dp), intent(in) :: a(n)
  real(dp), intent(out) :: nrm
  !$acc data copyin(a(1:n))
  nrm = dot_product(a, a)
  !$acc end data
end subroutine

subroutine bs3_v2(n, a, nrm)
  integer, intent(in) :: n
  real(dp), intent(in) :: a(n)
  real(dp), intent(out) :: nrm
  !$acc data copyin(a(1:n))
  nrm = sum(a * a)
  !$acc end data
end subroutine

subroutine bs3_v3(n, a, nrm)
  integer, intent(in) :: n
  real(dp), intent(in) :: a(n)
  real(dp), intent(out) :: nrm
  integer :: i
  nrm = 0.0_dp
  !$acc parallel loop reduction(+:nrm) copyin(a(1:n))
  do i = 1, n
    nrm = nrm + a(i) * a(i)
  end do
end subroutine

!
! BS4 -- Vector Inner Product
!

subroutine bs4_v1(n, x, y, nrm)
  integer, intent(in) :: n
  real(dp), intent(in) :: x(n), y(n)
  real(dp), intent(out) :: nrm
  !$acc data copyin(x(1:n), y(1:n))
  nrm = dot_product(x, y)
  !$acc end data
end subroutine

subroutine bs4_v2(n, x, y, nrm)
  integer, intent(in) :: n
  real(dp), intent(in) :: x(n), y(n)
  real(dp), intent(out) :: nrm
  !$acc data copyin(x(1:n), y(1:n))
  nrm = sum(x * y)
  !$acc end data
end subroutine

subroutine bs4_v3(n, x, y, nrm)
  integer, intent(in) :: n
  real(dp), intent(in) :: x(n), y(n)
  real(dp), intent(out) :: nrm
  integer :: i
  nrm = 0.0_dp
  !$acc parallel loop reduction(+:nrm) copyin(x(1:n), y(1:n))
  do i = 1, n
    nrm = nrm + x(i) * y(i)
  end do
end subroutine

!
! BS5 -- Fused CG update
!

subroutine bs5_v1(n, Ap, alpha, r, rdr)
  integer, intent(in) :: n
  real(dp), intent(in) :: Ap(n), alpha
  real(dp), intent(out) :: r(n), rdr
  !$acc kernels copyin(Ap(1:n)) copy(r(1:n))
  r = r + alpha * Ap
  rdr = dot_product(r, r)
  !$acc end kernels
end subroutine

subroutine bs5_v3(n, Ap, alpha, r, rdr)
  integer, intent(in) :: n
  real(dp), intent(in) :: Ap(n), alpha
  real(dp), intent(out) :: r(n), rdr
  integer :: i
  rdr = 0.0_dp
  !$acc parallel loop reduction(+:rdr) copyin(Ap(1:n)) copy(r(1:n))
  do i = 1, n
    r(i) = r(i) + alpha * Ap(i)
    rdr = rdr + r(i) * r(i)
  end do
end subroutine

end module
