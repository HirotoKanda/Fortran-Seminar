program main
   implicit none

   real(8), parameter:: a = 3, b = 4, c = 5
   real(8) :: S, S_eq, helon, equil

   S = helon(a, b, c)
   S_eq = equil(a)

end program main

function helon(a, b, c) result(S)
   implicit none

   real(8) :: a, b, c, S
   real(8) :: p

   p = 0.5d0*(a + b + c)
   S = sqrt(p*(p - a)*(p - b)*(p - c))

   print *, "Area of triangle =", S

end function helon

function equil(a) result(S_eq)
   implicit none
   real(8) :: a, S_eq
   S_eq = sqrt(3.0d0)/4.0d0*a

   print *, "Area of equilateral triangle = ", S_eq

end function equil

