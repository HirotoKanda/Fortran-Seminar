program main

   implicit none
   real(8) :: a, n
   real(8) :: pi
   real(8) :: S, V, D

   ! pi = 3.1415926535d0
   pi = acos(-1.0d0)
   print *, "pi using acos =", pi

   ! n-gon
   a = 1.0d0
   n = 3.0d0

   S = pi*a**2
   V = (4.0d0/3.0d0)*pi*a**3
   D = n*a**2/tan(4.0d0*tan(pi*n))

   print *, "a =", a
   print *, "n =", n

   print *, "S =", S
   print *, "V =", V
   print *, "D =", D

end program main
