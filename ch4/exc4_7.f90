
program main
   implicit none

   integer, parameter :: n = 3
   integer :: i
   real(8) :: u(n, n), v(n, n), w(n, n), tmp(n, n), D

   !print u, v w
   print *, "u ="
   call print_sq_mat(n, u)
   print *, "v ="
   call print_sq_mat(n, v)
   print *, "w ="
   call print_sq_mat(n, w)
   call determinant(u, v, w, tmp, D)

   print *, "Determinant =", D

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

