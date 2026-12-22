module streaming_kernels_par
implicit none

integer, parameter :: dp = kind(1.0d0)

contains

!
! BS1 - entry-wise copy of an array
!

subroutine bs1_v1(n,a,b)
integer, intent(in) :: n
real(dp), intent(in) :: a(n)
real(dp), intent(out) :: b(n)
!$omp target teams workdistribute map(to: a) map(from: b)
b = a
!$omp end target teams workdistribute
end subroutine

subroutine bs1_v2(n,a,b)
integer, intent(in) :: n
real(dp), intent(in) :: a(n)
real(dp), intent(out) :: b(n)
integer :: i
!$omp target teams loop map(to:a) map(from: b)
do i = 1, n
    b(i) = a(i)
end do
end subroutine

subroutine bs1_v3(n,a,b)

use, intrinsic :: omp_lib
use, intrinsic :: iso_c_binding

integer, intent(in) :: n
real(dp), intent(in), target :: a(n)
real(dp), intent(out), target :: b(n)

integer(c_int) :: stat
type(c_ptr) :: a_ptr, b_ptr
integer :: ddev

!$omp target data map(to: a) map(from: b)

ddev = omp_get_default_device()
a_ptr = c_loc(a)
b_ptr = c_loc(b)

stat = omp_target_memcpy(&
    c_loc(b), &
    c_loc(a), &
    c_sizeof(a), &
    0_c_size_t, &
    0_c_size_t,&
    ddev, ddev)

!$omp end target data

end subroutine

!
! BS2 -- scaled in-place addition of two arrays
!

subroutine bs2_v1(n,alpha,x,beta,y)
integer, intent(in) :: n
real(dp), intent(in) :: alpha, x(n), beta
real(dp), intent(inout) :: y(n)
!$omp target teams workdistribute map(to: x) map(tofrom: y)
y = alpha*x + beta*y
!$omp end target teams workdistribute
end subroutine

subroutine bs2_v2(n,alpha,x,beta,y)
integer, intent(in) :: n
real(dp), intent(in) :: alpha, x(n), beta
real(dp), intent(inout) :: y(n)
integer :: i
!$omp target teams loop map(to: x) map(tofrom: y)
do i = 1, n
y(i) = alpha*x(i) + beta*y(i)
end do
end subroutine

!
! BS3 -- reduction kernel for computing vector norm
!

subroutine bs3_v1(n,a,nrm)
integer, intent(in) :: n
real(dp), intent(in) :: a(n)
real(dp), intent(out) ::nrm
!$omp target teams workdistribute map(to: a)
nrm = dot_product(a,a)
!$omp end target teams workdistribute
end subroutine

subroutine bs3_v2(n,a,nrm)
integer, intent(in) :: n
real(dp), intent(in) :: a(n)
real(dp), intent(out) ::nrm
!$omp target teams workdistribute map(to: a)
nrm = sum(a*a)
!$omp end target teams workdistribute
end subroutine

subroutine bs3_v3(n,a,nrm)
integer, intent(in) :: n
real(dp), intent(in) :: a(n)
real(dp), intent(out) ::nrm
integer :: i
nrm = 0.0_dp
!$omp target teams loop reduce(+:nrm) map(to: a)
do i = 1, n
    nrm = nrm + a(i)*a(i)
end do
end subroutine

!
! BS4 -- Vector Inner Product
!
subroutine bs4_v1(n,x,y,nrm)
integer, intent(in) :: n
real(dp), intent(in) :: x(n), y(n)
real(dp), intent(out) ::nrm
!$omp target teams workdistribute map(to: x, y)
nrm = dot_product(x,y)
!$omp end target teams workdistribute
end subroutine

subroutine bs4_v2(n,x,y,nrm)
integer, intent(in) :: n
real(dp), intent(in) :: x(n), y(n)
real(dp), intent(out) ::nrm
!$omp target teams workdistribute map(to: x, y)
nrm = sum(x*y)
!$omp end target teams workdistribute
end subroutine

subroutine bs4_v3(n,x,y,nrm)
integer, intent(in) :: n
real(dp), intent(in) :: x(n), y(n)
real(dp), intent(out) ::nrm
integer :: i
nrm = 0.0_dp
!$omp target teams reduce(+:nrm) map(to: x, y)
do i = 1, n
    nrm = nrm + x(i)*y(i)
end do
end subroutine

!
! BS5 -- Fused CG update
!
subroutine bs5_v1(n,Ap,alpha,r,rdr)
integer, intent(in) :: n
real(dp), intent(in) :: Ap(n), alpha
real(dp), intent(out) :: r(n), rdr

!$omp target teams workdistribute
r = r + alpha*Ap
rdr = dot_product(r,r)
!$omp end target teams workdistribute
end subroutine

subroutine bs5_v3(n,Ap,alpha,r,rdr)
integer, intent(in) :: n
real(dp), intent(in) :: Ap(n), alpha
real(dp), intent(out) :: r(n), rdr
integer :: i
rdr = 0.0_dp
!$omp target teams loop reduce(+:rdr) map(to: Ap) map(tofrom: r)
do i = 1, n
    r(i) = r(i) + alpha*Ap(i)
    rdr = rdr + r(i)*r(i)
end do
end subroutine

end module


