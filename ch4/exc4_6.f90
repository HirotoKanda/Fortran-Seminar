program main
   implicit none

   integer, parameter :: n = 2
   integer :: i, j
   real(8) :: a(n, n), b(n, n), c(n, n), d(n, n)

   do i = 1, n
      do j = 1, n

         a(i, j) = 2.0d0*dble(i + j - n) - 1.0d0

         if (i == j) then
            b(i, j) = 1.0d0
         else
            b(i, j) = 0d0
            !a(i, j) + dble
         end if
      end do
   end do

   ! Show matrix a and b
   print *, "a ="
   call print_sq_mat(n, a)

   print *, "b ="
   call print_sq_mat(n, b)

   ! Addition
   print *, "a + b  ="
   call add_mat(n, a, b, c)
   call print_sq_mat(n, c)

   ! Multiplication
   print *, "a * b ="
   call mult_mat(n, a, b, d)
   call print_sq_mat(n, d)

end program main

subroutine print_sq_mat(n, mat)
   implicit none
   integer :: i, n
   real(8) :: mat(n, n)

   do i = 1, n
      print *, mat(i, 1:n)
   end do
end subroutine print_sq_mat

subroutine add_mat(n, a, b, c)
   implicit none

   integer :: n, i, j, k
   real(8) :: a(n, n), b(n, n), c(n, n)

   do j = 1, n
      do i = 1, n
         c(i, j) = a(i, j) + b(i, j)
      end do
   end do

end subroutine add_mat

subroutine mult_mat(n, a, b, d)
   implicit none

   integer :: n, i, j, k
   real(8) :: a(n, n), b(n, n), d(n, n)

   do i = 1, n
      do j = 1, n
         d(i, j) = 0d0
         do k = 1, n
            d(i, j) = d(i, j) + a(i, k)*b(k, j)
         end do
      end do
   end do

end subroutine mult_mat
