program main
   implicit none

   real(8) :: a, b, c
   real(8) :: p, S
   real(8) :: S_eq
   ! Helon's formula
   a = 1.0d0
   b = 1.0d0
   c = 1.0d0

   p = 0.5d0*(a + b + c)

   S = sqrt(p*(p - a)*(p - b)*(p - c))
   print *, "Area of triangle =", S

   ! Equilateral triangle
   S_eq = sqrt(3.0d0)/4.0d0*a**2

   print *, "Area of equilateral triangle =", S_eq

end program main
