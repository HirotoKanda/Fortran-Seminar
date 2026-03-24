module gl_param
   implicit none
   ! L: x ranges from 0 to L
   ! dt: time step
   ! h : x step
   ! kappa: heat conduction
   ! time_max: runs calculation up to t = time_max

   !Const.
   integer, parameter :: L = 100
   real(8), parameter :: dt = 1.0d-3, h = 1.0d-3, kappa = 1.0d-2
   real(8), parameter :: time_max = 1.0d2

   ! Parameter for stability check
   real(8) :: D = kappa*dt/h**2

   !Temperature list
   real(8) :: T1(0:L), T2(0:L), len
   ! time
   real(8) :: current_time

end module gl_param

program main
   use gl_param
   implicit none

   print *, "D =", D

   ! Initialization
   call init_con()

   ! main loop
   do while (current_time < time_max)
      call implicit_mthd()
      write (69, *) T1
      current_time = current_time + dt
   end do

end program main

! Set up T^0_i
subroutine init_con()
   use gl_param
   implicit none

   integer :: i

   current_time = 0d0

   len = dble(L)
   T1(0) = 0d0; T1(L) = 0d0
   do i = 1, L - 1
      if (i < L/2) then
         T1(i) = dble(i)
      else
         T1(i) = len - dble(i)
      end if
   end do

end subroutine init_con

! Calculates T^n+1_i
subroutine implicit_mthd()
   use gl_param
   implicit none

   real(8) :: a(0:N), b(0:N), c(0:N), d(0:N)

   ! set up coefficients
   do i = 1, L - 1
      a(i) = 0.5d0*D
      b(i) = D - 1.0d0
      c(i) = a(i)
      d(i) = -T1(i) - a(i)*(T1(i + 1) + T1(i - 1)) + D*T1(i)
   end do

   ! Calculate T^n+1 and update
   call sim_solve(L, T2, a, b, c, d)
   do i = 0, L
      T1(i) = T2(i)
   end do
end subroutine implicit_mthd

! Solve the simultaneous eq.
subroutine sim_solve(N, x, a, b, c, d)
   implicit none

   integer :: i, N
   real(8) :: x(0:N)
   real(8) :: a(0:N), b(0:N), c(0:N), d(0:N)
   real(8) :: G(0:N), H(0:N)

   G(0) = 0; H(0) = x(0)
   do i = 1, N - 1
      G(i) = -c(i)/(b(i) + a(i)*G(i - 1))
      H(i) = (d(i) - a(i)*H(i - 1))/(b(i) + a(i)*G(i - 1))
   end do

   do i = N - 1, 1, -1
      x(i) = G(i)*x(i + 1) + H(i)
   end do

end subroutine sim_solve
