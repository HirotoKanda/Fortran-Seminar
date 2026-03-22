program main
   implicit none
   real(8) :: a(2, 2), b(2, 2)
   real(8) :: c(2, 2), m(2, 2)
   real(8) :: D_A, D_B
   integer i, j, k

   ! Initialize A and B
   a(1, 1) = 1; a(2, 1) = 1; a(1, 2) = 2; a(2, 2) = 1
   b(1, 1) = 1; b(2, 1) = 0; b(1, 2) = 0; b(2, 2) = 1

   ! Print A and B
   print *, "A ="
   print *, a(1, 1), a(1, 2)
   print *, a(2, 1), a(2, 2)

   print *, "B ="
   print *, b(1, 1), b(1, 2)
   print *, b(2, 1), b(2, 2)

   ! Addition
   do j = 1, 2
      do i = 1, 2
         c(i, j) = a(i, j) + b(i, j)
      end do
   end do

   print *, "C ="
   print *, c(1, 1), c(1, 2)
   print *, c(2, 1), c(2, 2)

   ! Multiplication
   do i = 1, 2
      do j = 1, 2
         m(i, j) = 0
         do k = 1, 2
            m(i, j) = m(i, j) + A(i, k)*B(k, j)
         end do
      end do
   end do

   print *, "M ="
   print *, m(1, 1), m(1, 2)
   print *, m(2, 1), m(2, 2)

   ! Determinant
   D_A = a(1, 1)*a(2, 2) - a(1, 2)*a(2, 1)
   D_B = b(1, 1)*b(2, 2) - b(1, 2)*b(2, 1)

   print *, "D_A =", D_A
   print *, "D_B =", D_B

end program main
