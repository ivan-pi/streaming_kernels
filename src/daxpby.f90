subroutine daxpby(n,alpha,x,beta,y)
integer :: n
real(8) :: alpha, bety, x(n), y(n)

!y = beta*y + alpha*x

!$omp simd nontemporal(y)
do i = 1, n
y(i) = beta*y(i) + alpha*x(i)
end do

end subroutine