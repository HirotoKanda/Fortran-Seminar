program main
   implicit none

   integer :: i
   real(8) :: x0, x, x_old, x_new
   real(8) :: error, eps
   real(8) :: f, df

   ! Initialize
   eps = 1.0d-7
   error = 2*eps
   x0 = 1.0d0

   ! Newton method
   i = 0
   x = x0
   do while (.true.)
      call calc_f_df(x, f, df)
      if (error < eps) exit
      call newton_loop(x, f, df, error, i)
   end do

   print *, "loop # =", i
   print *, "     x =", x
   print *, "  f(x) =", f
   print *, " error =", error

end program main

subroutine calc_f_df(x, f, df)
   implicit none

   real(8) :: x, f, df
   f = x - cos(x); df = 1 + sin(x)
   !f = x**3 - 2.0d0; df = 3.0d0*x**2
end subroutine calc_f_df

subroutine newton_loop(x, f, df, error, i)
   implicit none

   real(8) :: x, x_old, x_new, f, df, error
   integer :: i
   i = i + 1
   x_old = x
   x_new = x_old - f/df
   x = x_new
   error = abs(x_new - x_old)
end subroutine newton_loop
