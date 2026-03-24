module gl_param
   implicit none
   ! L: x ranges from 0 to L
   ! dt: time step
   ! h : x step
   ! kappa: heat conduction
   ! time_max: runs calculation up to t = time_max

   !Const.
   integer, parameter :: L = 100
   real(8), parameter :: dt = 1.0d-3, h = 1.0d-3, kappa = 1.0d-4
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
      call explicit_mthd()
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
subroutine explicit_mthd()
   use gl_param
   implicit none

   integer :: i

!   D = kappa*dt/h**2
   do i = 1, L - 1
      T2(i) = T1(i) + D*(T1(i + 1) - 2*T1(i) + T1(i - 1))
      T1(i) = T2(i)
   end do

end subroutine explicit_mthd
