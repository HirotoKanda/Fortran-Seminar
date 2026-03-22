program main
   implicit none

   integer n, i, j, k, fac_max
   real(8) :: x, t, denom
   real(8) :: ex, cx, sx

   x = 1.0d0
   n = 6

! exponential
   ex = 1.0d0
   do i = n, 1, -1
      ex = ex*x/dble(i) + 1.0d0
   end do

   print *, " x=", x
   print *, " Approximation of e^x =", ex, "at ", n, "-th term"
   print *, "Built-in value of e^x =", exp(x)

! cos x
   cx = 1.0d0
   do i = n, 1, -1
      denom = dble(2*i)*dble(2*i - 1)
      cx = -cx*(x**2)/denom + 1.0d0
   end do

   print *, " x=", x
   print *, " Approximation of cos x =", cx, "at ", n, "-th term"
   print *, "Built-in value of cos x =", cos(x)

! sin x
   sx = x
   do i = n, 1, -1
      denom = dble(2*i + 1)*dble(2*i)
      sx = -sx*(x**2)/denom + 1.0d0
   end do

   print *, " x=", x
   print *, " Approximation of sin x =", sx, "at ", n, "-th term"
   print *, "Built-in value of sin x =", sin(x)

end program main
