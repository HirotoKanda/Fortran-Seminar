module gl_param
   implicit none

   real(8), parameter :: pi = acos(-1.0d0)

   integer, parameter :: L = 100, M = 100, N = 100000, NT = 10
   real(8), parameter :: Xm = 1d0, Ym = 1d0
   real(8), parameter :: hx = Xm/dble(L), hy = Ym/dble(M)

   real(8), parameter :: v = 1d2, dt = 1.0d-3

   real(8) :: rho(0:L, 0:M), x(N), y(N)
   integer :: skip(N), n_in

   !integer :: step_num

end module gl_param

program main
   use gl_param
   implicit none

   integer :: s

   call init_cond()
   do s = 1, NT
      call update_pos()
   end do
   call count_particles()

end program main

subroutine init_cond()
   use gl_param
   implicit none

   integer :: k
   real(8) :: start_x, start_y

   start_x = Xm/2d0
   start_y = Ym/2d0

   n_in = N
   do k = 1, N
      x(k) = start_x
      y(k) = start_y
      skip(k) = 0
   end do
end subroutine init_cond

subroutine update_pos()
   use gl_param
   implicit none

   real(8) :: theta
   integer :: k

   do k = 1, N
      ! skip if the particle is outside
      if (skip(k) == 1) cycle ! 1 = true, 0 = false

      ! generate a random angle
      call random_number(theta)
      theta = 2*pi*theta

      ! update position
      x(k) = x(k) + v*dt*cos(theta)
      y(k) = y(k) + v*dt*sin(theta)

      ! check if particle is outside
      if (0 > x(k) .or. x(k) > Xm .or. 0 > y(k) .or. y(k) > Ym) then
         skip(k) = 1
         n_in = n_in - 1

      end if
   end do
end subroutine update_pos

subroutine count_particles()
   use gl_param
   implicit none

   integer :: i, j, k
   real(8) :: n_mean_inv
   real(8) :: mean, stdev

   do j = 0, M
      do i = 0, L
         rho(i, j) = 0d0
      end do
   end do

   do k = 1, N
      if (skip(k) == 1) cycle
      i = x(k)/hx
      j = y(k)/hy
      rho(i, j) = rho(i, j) + 1d0
   end do

   n_mean_inv = dble(L*M)/dble(N)
   mean = 0d0
   do j = 0, M
      do i = 0, L
         rho(i, j) = rho(i, j)*n_mean_inv
         mean = mean + rho(i, j)
      end do
   end do
   mean = mean/dble(L*M)

   stdev = 0d0
   do j = 0, M
      do i = 0, L
         stdev = stdev + (rho(i, j) - mean)**2
      end do
   end do
   stdev = sqrt(stdev/dble(L*M))

   print *, mean, stdev

end subroutine count_particles
