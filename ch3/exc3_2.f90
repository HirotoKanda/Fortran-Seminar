program main
   implicit none

   integer i, n
   real(8) :: error, eps
   real(8) :: x, x_new, x_old, dif

   x = 0.0d0
   n = 101
   eps = 1.0d-7

   ! Loop 100 times
   do i = 1, n
      x_old = x
      x_new = cos(x_old)
      x = x_new
   end do
   dif = x_new - x_old

   print *, "x_101 - x_100 =", dif

   ! Using error
   error = 10.0d0*eps
   i = 0
   x = 0; x_new = x; x_old = x
   do while (abs(error) > eps)
      i = i + 1
      x_new = cos(x)
      error = abs(x_new - x)
      x = x_new
   end do

   print *, "Loop number =", i
   print *, "        x_n =", x

end program main
