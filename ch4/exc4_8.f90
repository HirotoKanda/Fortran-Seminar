program main
   implicit none

   !A x = b

   integer, parameter :: n = 3
   integer :: i, j
   real(8) :: a(n, n), a1(n), a2(n), a3(n), b(n)
   real(8) :: tmp(3), D, x(3)

   ! Initialize matrix a and vector b
!   call random_number(a)
   a = 0.0d0
   do i = 1, n
      a(i, i) = 1.0d0
   end do

   call random_number(b)

   print *, b

   a1 = a(1:n, 1)
   a2 = a(1:n, 2)
   a3 = a(1:n, 3)

   call determinant(a1, a2, a3, tmp, D)
   call determinant(b, a2, a3, tmp, x(1))
   call determinant(a1, b, a3, tmp, x(2))
   call determinant(a1, a2, b, tmp, x(3))

   x = x/D

   print *, x

end program main

subroutine print_sq_mat(n, mat)
   implicit none
   integer :: i, n
   real(8) :: mat(n, n)

   do i = 1, n
      print *, mat(i, 1:n)
   end do
end subroutine print_sq_mat

subroutine dot_product(a, b, n, P)
   implicit none
   real(8) :: a(*), b(*), P
   integer i, n

   P = 0d0
   do i = 1, 3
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

subroutine determinant(a, b, c, tmp, D)
   implicit none
   real(8) :: a(3), b(3), c(3), tmp(3), D

   call cross_product(b, c, tmp)
   call dot_product(tmp, a, 3, D)

end subroutine determinant

