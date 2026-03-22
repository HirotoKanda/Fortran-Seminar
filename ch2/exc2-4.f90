program main
   implicit none
   integer n, i, j, k
   real(8) :: sum
   real(8) :: a(5), A_bar, s_A
   n = 5

   do i = 1, n
      a(i) = 2*i - 1
   end do

   ! Mean
   A_bar = 0
   do i = 1, n
      A_bar = A_bar + a(i)
   end do
   A_bar = A_bar/dble(n)

   print *, "Mean of a(n) =", A_bar

   ! Std. Deviation

   sum = 0
   do i = 1, n
      sum = sum + (a(i) - A_bar)**2
   end do

   s_A = sqrt(sum/dble(n))

   print *, "Standard deviation of a(n) =", s_A

end program main
