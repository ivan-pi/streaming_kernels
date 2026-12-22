function flang_fast_sqr(a,n) result(p)
  integer, parameter :: dp = kind(1.0d0)
    integer, intent(in) :: n
    integer, parameter :: chunk = 16
    real(dp), intent(in) :: a(n)
    real(dp) :: p
    ! --
    real(dp) :: abatch(chunk)
    integer :: i, r
    ! -----------------------------
    r = mod(n,chunk)

    abatch(1:r)       = a(1:r)*a(1:r)
    abatch(r+1:chunk) = 0.0_dp

    !$omp parallel do schedule(static) reduction(+:abatch)
    do i = r+1, n-r, chunk
     abatch(1:chunk) = abatch(1:chunk) + a(i:i+chunk-1)*a(i:i+chunk-1)
    end do
    
    p = 0.0_dp
    do i = 1, chunk/2
      p = p + abatch(i)+abatch(chunk/2+i)
    end do
end function