program main
   implicit none
   integer :: i
   integer, parameter :: n = 2
   real(8) :: a(n), mean, s

   ! Setup a(n)

   do i = 1, n
      a(i) = 2.0d0*dble(i) + 1.0d0
   end do

   call average(a, n, mean)
   call std_dev(a, n, mean, s)

   print *, "     Mean =", mean
   print *, "Std. Dev. =", s

end program main

subroutine average(a, n, mean)
   real(8) :: a(*), mean
   integer :: i, n

   ! initialize
   mean = 0

   ! loop to add up a(n)
   do i = 1, n
      mean = mean + a(i)
   end do

   ! Devide to get averge
   mean = mean/n
end subroutine average

subroutine std_dev(a, n, mean, s)
   implicit none
   real(8) :: a(*), mean, s
   integer :: i, n

   ! initialize
   s = 0

   ! loop to add (a(n) - mean)^2
   do i = 1, n
      s = s + (a(i) - mean)**2
   end do
   s = sqrt(s/n)

end subroutine std_dev

