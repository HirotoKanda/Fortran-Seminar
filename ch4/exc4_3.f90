program main
   implicit none

   integer, parameter :: n = 3
   real(8) :: E(n), B(n), v(n)
   real(8) :: dot_p, cross_p(n)

   call dot_product(v, E, n, dot_p)
   call cross_product(v, B, cross_p)

   print *, " v \cdot E =", dot_p
   print *, "v \times B =", cross_p

end program main

subroutine dot_product(a, b, n, P)
   implicit none
   real(8) :: a(*), b(*), P
   integer i, n

   P = 0d0
   do i = 1, n
      P = P + a(i)*b(i)
   end do
end subroutine dot_product

subroutine cross_product(a, b, c)
   implicit none
   real(8) :: a(3), b(3), c(3)

   c(1) = a(2)*b(3) - a(3)*b(2)
   c(2) = a(3)*b(1) - a(1)*b(3)
   c(3) = a(1)*b(2) - a(2)*b(1)
end subroutine cross_product

