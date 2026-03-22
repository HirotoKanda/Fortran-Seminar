program main
   implicit none

   real(8) ::         a, b, c, D
   real(8) ::         x1, x2
   complex(kind(0d0)) z1, z2

   ! Quadratic: ax^2 + bx + c = 0
   a = 1
   b = 2
   c = -5

   ! Check determinant D
   D = b**2 - 4.0d0*a*c
   if (D > 0) then
      print *, "Two real roots :"
      x1 = 2.0d0*c/(-b - sqrt(D))
      x2 = c/(a*x1)
      print *, "x1 =", x1
      print *, "x2 =", x2
   else if (D == 0) then
      print *, "Degenerate real solution: "
      x1 = 2.0d0*c/(-b - sqrt(D))
      print *, "x1 = x2 = ", x1
   else
      print *, "Two complex solutions: "
      z1 = cmplx(-b/2.0d0*a, D/2.0d0*a)
      z2 = cmplx(-b/2.0d0*a, -D/2.0d0*a)
      print *, "x1 =", z1
      print *, "x2 =", z2
   end if

end program main
