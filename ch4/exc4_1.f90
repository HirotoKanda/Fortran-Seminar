program main
   implicit none

   real(8), parameter:: a = 1, b = -2, c = 1
   real(8) :: x1, x2, D
   ! ax^2 + bx + c = 0
   call calculate_root(a, b, c, x1, x2, D)
   print *, x1, x2

end program main

subroutine calculate_root(a, b, c, x1, x2, D)
   implicit none

   real(8) :: a, b, c
   real(8) :: x1, x2, D
   complex(kind(0d0)) :: z1, z2 ! Temporary variables

   D = b**2 - 4.0d0*a*c
   print *, D

   if (D > 0) then
      print *, "D > 0, two real roots"
      x1 = 2.0d0*c/(-b - sqrt(D))
      x2 = c/(a*x1)
   else if (D == 0) then
      print *, "D = 0, degenerate root"
      x1 = -0.5d0*b/a
      x2 = x1
   else if (D < 0) then
      print *, "D < 0, two complex solutions"
      print *, "real part", "imaginary part"
      x1 = -0.5d0*b/a
      x2 = 0.5d0*sqrt(-D)/a
   else
      print *, "error"
   end if

end subroutine calculate_root

