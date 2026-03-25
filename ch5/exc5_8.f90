module gl_param
   implicit none

   integer, parameter :: L = 100, M = 100, N = 1000000
   real(8), parameter :: Xm = 1d0, Ym = 1d0
   real(8), parameter :: hx = Xm/dble(L), hy = Ym/dble(M)

   real(8) :: rho(0:L, 0:M), x(0:N), y(0:N)

end module gl_param

program main
   use gl_param
   implicit none

   integer :: i, j
   real(8) :: mean, stdev

   call gen_particles()
   call count_particles()

   mean = 0d0
   do j = 0, M
      do i = 0, L
         mean = mean + rho(i, j)
      end do
   end do
   mean = mean/dble((L + 1)*(M + 1))

   stdev = 0d0
   do j = 0, M
      do i = 0, L
         stdev = stdev + (rho(i, j) - mean)**2
      end do
   end do
   stdev = sqrt(stdev/dble(L*M))

   print *, mean, stdev

end program main

subroutine count_particles()
   use gl_param
   implicit none

   integer :: i, j, k
   real(8) :: n_mean

   do j = 0, M
      do i = 0, L
         rho(i, j) = 0d0
      end do
   end do

   do k = 1, N
      i = x(k)/hx
      j = y(k)/hy
      rho(i, j) = rho(i, j) + 1d0
   end do

   n_mean = dble(N)/dble((L + 1)*(M + 1))
   do j = 0, M
      do i = 0, L
         rho(i, j) = rho(i, j)/n_mean
      end do
   end do

end subroutine count_particles

subroutine gen_particles()
   use gl_param
   implicit none

   integer :: k

   call random_number(x)
   call random_number(y)

   do k = 0, N
      x(k) = Xm*x(k)
      y(k) = Ym*y(k)
   end do

end subroutine gen_particles

