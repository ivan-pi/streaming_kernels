module streaming_kernels_seq

use cublas

implicit none

integer, parameter :: dp = kind(1.0d0)

type(cublasHandle) :: handle

contains

subroutine bs1_v1(n,a,b)
integer, intent(in) :: n
real(dp), intent(in) :: a(n)
real(dp), intent(out) :: b(n)

!@cuf attributes(device) :: a, b

!$cuf kernel do <<< 4096, 256 >>>
do i = 1, n

ii = i
do while (ii < n)
    b(ii) = a(ii)
    ii = ii + 4096
end do

end do

end subroutine

subroutine bs1_v2(n,a,b)
integer, intent(in) :: n
real(dp), intent(in) :: a(n)
real(dp), intent(out) :: b(n)

!@cuf attributes(device) :: a, b

integer :: i

!$cuf kernel do <<< 4096, 256 >>>
do i = 
    b(i) = a(i)
end do

end subroutine

subroutine bs1_v4(n,a,b)

use cublas

integer, intent(in) :: n
real(dp), intent(in) :: a(n)
real(dp), intent(out) :: b(n)

! call dcopy(n,a,1,b,1)


istat = cublasDcopy(handle,n,a,1,b,1)

end subroutine


!
! BS2 -- scaled in-place addition of two arrays
!

subroutine bs2_v1(n,alpha,x,beta,y)
integer, intent(in) :: n
real(dp), intent(in) :: alpha, x(n), beta
real(dp), intent(inout) :: y(n)

!@cuf attributes(device) :: x, y

!$cuf kernel do <<< *, * >>>
do i = 1, n
    y(i) = alpha*x(i) + beta*y(i)
end do
end subroutine


subroutine bs2_v4(n,alpha,x,beta,y)
integer, intent(in) :: n
real(dp), intent(in) :: alpha, x(n), beta
real(dp), intent(inout) :: y(n)
#if HAVE_DAXPBY

blk = 256
nblocks = (n + blk - 1) / blk

call daxpy_cuf<<<nblocks,blk>>>(n,alpha,x,beta,y)

#else
!call dscal(n,beta,y,1)
!call daxpy(n,alpha,x,1,y,1)

istat = cublasDscal(handle,n,beta,y,1)
istat = cublasDaxpy(hangle,n,alpha,x,1,y,1)

#endif
end subroutine

attributes(global) subroutine daxpy_cuf(n,alpha,x,beta,y)
integer, intent(in) :: n
real(dp), value :: alpha, beta
real(dp), intent(in), device :: x(n)
real(dp), intent(inout), device :: y(n)

ii = (blockIdx%x-1)*blockDim%x + threadIdx%x
do i = ib, n, gridDim%x*blockDim%x
    y(i) = alpha*x(i) + beta*y(i)
end do

end subroutine

!
! BS3 -- reduction kernel for computing vector norm
!

subroutine bs3_v1(n,a,nrm)
integer, intent(in) :: n
real(dp), intent(in) :: a(n)
!@cuf attributes(device) :: a
real(dp), intent(out) ::nrm

nrm = 0.0_dp
!$cuf kernel do <<< *, * >>> reduce(+:nrm)
do i = 1, n
    nrm = nrm + a(i)*a(i)
end do
end subroutine

subroutine bs3_v2(n,a,nrm)
integer, intent(in) :: n
real(dp), intent(in) :: a(n)
real(dp), intent(out) ::nrm



nrm = sum(a*a)
end subroutine

subroutine bs3_v3(n,a,nrm)
!$ use omp_lib
integer, intent(in) :: n
real(dp), intent(in) :: a(n)
real(dp), intent(out) :: nrm
integer :: i

nrm = 0.0_dp
!$omp parallel do simd reduction(+:nrm) schedule(simd: static)
do i = 1, n
    nrm = nrm + a(i)*a(i)
end do

end subroutine

#if DC_REDUCE
subroutine bs3_v4(n,a,nrm)
integer, intent(in) :: n
real(dp), intent(in) :: a(n)
real(dp), intent(out) ::nrm
integer :: i
nrm = 0.0_dp
do concurrent(i = 1:n) reduce(+:nrm)
    nrm = nrm + a(i)*a(i)
end do
end subroutine
#endif

subroutine bs3_v5(n,a,nrm)
integer, intent(in) :: n
real(dp), intent(in), device :: a(n)
real(dp), intent(out) :: nrm

! BLAS
! nrm = ddot(n,a,1,a,1)

! cuBLAS
istat = cublasDdot(handle,a,1,a,1,nrm)

end subroutine

!
! BS4 -- Vector Inner Product
!
subroutine bs4_v1(n,x,y,nrm)
integer, intent(in) :: n
real(dp), intent(in) :: x(n), y(n)
real(dp), intent(out) ::nrm

nrm = 0.0_dp
!$cuf kernel do <<< *, * >>> reduce(+: nrm)
do i = 1, n
    nrm = nrm + x(i)*y(i)
end do

end subroutine

subroutine bs4_v2(n,x,y,nrm)
integer, intent(in) :: n
real(dp), intent(in) :: x(n), y(n)
real(dp), intent(out) ::nrm
nrm = sum(x*y)
end subroutine

subroutine bs4_v3(n,x,y,nrm)
integer, intent(in) :: n
real(dp), intent(in) :: x(n), y(n)
real(dp), intent(out) ::nrm
integer :: i
nrm = 0.0_dp
!$omp simd reduction(+:nrm)
do i = 1, n
    nrm = nrm + x(i)*y(i)
end do
end subroutine

#if DC_REDUCE
subroutine bs4_v4(n,x,y,nrm)
integer, intent(in) :: n
real(dp), intent(in) :: x(n), y(n)
real(dp), intent(out) ::nrm
integer :: i
nrm = 0.0_dp
do concurrent(i = 1:n) reduce(+:nrm)
    nrm = nrm + x(i)*y(i)
end do
end subroutine
#endif

subroutine bs4_v5(n,x,y,nrm)
integer, intent(in) :: n
real(dp), intent(in), device :: x(n), y(n)
real(dp), intent(out) ::nrm

! BLAS
!nrm = ddot(n,x,1,y,1)

! cuBLAS
istat = cublasDdot(handle,n,x,1,y,1,nrm)

end subroutine

!
! BS5 -- Fused CG update
!
subroutine bs5_v1(n,Ap,alpha,r,rdr)
integer, intent(in) :: n
real(dp), intent(in) :: Ap(n), alpha
real(dp), intent(out) :: r(n), rdr

rdr = 0.0_dp
!$cuf kernel do <<< *, * >>> reduce(+: rdr)
do i = 1, n
    r(i) = r(i) + alpha*Ap(i)
    rdr = rdr + r(i)*r(i)
end do

end subroutine


subroutine bs5_v5(n,Ap,alpha,r,rdr)
integer, intent(in) :: n
real(dp), intent(in) :: Ap(n), alpha
real(dp), intent(out) :: r(n), rdr

type(cublasHandle) :: handle

!call daxpy(n,alpha,Ap,1,r,1)
!rdr = ddot(n,r,1,r,1)


istat = cublasDaxpy(handle,n,alpha,Ap,1,r,1)
istat = cublasDdot(handle,n,r,1,r,1)

end subroutine


end module


