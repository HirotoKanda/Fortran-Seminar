program main
   implicit none

   integer n, i, j, k
   real(8) :: sum_a, sum_b
   real(8) :: a(5), b(5), A_bar, B_bar, s_A, s_B
   n = 5

   ! Calculate each term in the sequence
   a(1) = -1.0d0; b(1) = 3.0d0
   do i = 1, n - 1
      j = i + 1
      a(i + 1) = 3.0d0*a(i) + 2.0d0
      b(i + 1) = 2.0d0/3.0d0*b(i) - 4.0d0
   end do

   ! Mean
   A_bar = 0d0; B_bar = 0d0
   do i = 1, n
      A_bar = A_bar + a(i)
      B_bar = B_bar + b(i)
   end do
   A_bar = A_bar/dble(n)
   B_bar = B_bar/dble(n)

   print *, "Mean of a(n) =", A_bar
   print *, "Mean of b(n) =", B_bar

   ! Std. Deviation

   sum_a = 0d0; sum_b = 0d0
   do i = 1, n
      sum_a = sum_a + (a(i) - A_bar)**2
      sum_b = sum_b + (b(i) - B_bar)**2
   end do

   s_A = sqrt(sum_a/dble(n))
   s_B = sqrt(sum_b/dble(n))

   print *, "Standard deviation of a(n) =", s_A
   print *, "Standard deviation of b(n) =", s_B

end program main
