program main
   implicit none
   real(8) :: a, b, c
   real(8) :: D
   real(8) :: x1, x2
   real(8) :: eq1, eq2
   a = 1.0d0
   b = 2.0d0
   c = 1.0d0

   D = b**2 - 4.0d0*a*c
   x1 = 2.0d0*c/(-b - sqrt(D))
   x2 = c/(a*x1)

   eq1 = a*x1**2 + b*x1 + c
   eq2 = a*x2**2 + b*x2 + c

   print *, "D  =", D
   print *, "x1 =", x1
   print *, "x2 =", x2
   print *, "ax1^2 + bx1 + c =", eq1
   print *, "ax2^2 + bx2 + c =", eq2

end program main
