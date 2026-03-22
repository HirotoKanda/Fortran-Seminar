program main
   implicit none

   real(8) :: a(3), b(3), A_dot_B, A_cross_B(3)
   integer i
   ! Initialize vectors A and B
   A(1) = 2; A(2) = 3; A(3) = 4
   B(1) = 1; B(2) = 2; B(3) = 3

   ! Inner product
   A_dot_B = 0
   do i = 1, 3
      A_dot_B = A_dot_B + A(i)*B(i)
   end do

   print *, "A \cdot B =", A_dot_B

   !Outer product
   A_cross_B(1) = A(2)*B(3) - A(3)*B(2)
   A_cross_B(2) = A(3)*B(1) - A(1)*B(3)
   A_cross_B(3) = A(1)*B(2) - A(2)*B(1)

   print *, "A \times B ="
   do i = 1, 3
      print *, A_cross_B(i)
   end do

end program main
