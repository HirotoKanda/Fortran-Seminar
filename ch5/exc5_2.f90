module gl_param
   implicit none
   ! Math const.
   real(8), parameter :: pi = acos(-1.0d0)

   ! Const. in this problem
   integer, parameter :: N = 100, p = 5, L = 2
   real(8), parameter :: T_max = 2.0d0 ! Time
   real(8), parameter :: m = 2.0d0, k = 100.0d0, g = 10.0d0, dt = 1d-3

!   real(8) :: fz(0:N), fv(0:N), gz(0:N), gv(0:N)
   real(8) :: w2, kp
end module gl_param

program main
   use gl_param
   implicit none

   integer :: loop_number, i, j
   real(8) :: current_time
   real(8) :: z(0:N), v(0:N), h

   ! Paramters
   kp = 2.0d0*pi*dble(p)/dble(N)
   h = 2.0d0/sqrt(dble(N))

   ! iInitialize
   current_time = 0d0

   ! Initial state
   do i = 0, N
      z(i) = h*dble(i) + g*sin(kp*i)
      v(i) = 0d0
   end do

   !write (69, *) "z", "v", "current time"

   ! Loop RK
   loop_number = 1
   do while (current_time < T_max)
      ! RK
      call RK_4(z, v)
      write (70, *) z, v, current_time

      ! Record time and # of loops
      loop_number = loop_number + 1
      current_time = current_time + dt
   end do

end program main

subroutine RK_2(z, v)
   ! 1 loop for RK2
   use gl_param
   implicit none

   integer :: i, j

   real(8) :: z(0:N), v(0:N)
   real(8) :: k1(0:2*N + 1), k2(0:2*N + 1), zp(0:N), vp(0:N)
   real(8) :: fz(0:N), fv(0:N), gz(0:N), gv(0:N)

   ! calculate k1 and x'_n
   call EoM_RHS(z, v, fz, fv)
   do i = 0, N
      j = i + N + 1
      !k_1

      k1(i) = fz(i)
      k1(j) = fv(i)

      ! x'_n
      zp(i) = z(i) + dt*k1(i)
      vp(i) = v(i) + dt*k1(j)
   end do

! calculate k2 and x_n+1
   call EoM_RHS(zp, vp, gz, gv)
   do i = 0, N
      j = i + N + 1
      ! k_2
      k2(i) = gz(i)
      k2(j) = gv(i)

      z(i) = z(i) + 0.5d0*dt*(k1(i) + k2(i))
      v(i) = v(i) + 0.5d0*dt*(k1(j) + k2(j))
   end do

end subroutine RK_2

subroutine RK_4(z, v)
   use gl_param
   implicit none

   integer :: i, j

   real(8) :: z(0:N), v(0:N)
   real(8) :: k1(0:2*N + 1), k2(0:2*N + 1), k3(0:2*N + 1), k4(0:2*N + 1)
   real(8) :: zp(0:N), vp(0:N)
   real(8) :: fz(0:N), fv(0:N), gz(0:N), gv(0:N)

   ! calculate k1 and x'_n
   call EoM_RHS(z, v, fz, fv)
   do i = 0, N
      j = i + N + 1

      ! k1
      k1(i) = fz(i)
      k1(j) = fv(i)

      !x'_n
      zp(i) = z(i) + 0.5d0*dt*k1(i)
      vp(i) = v(i) + 0.5d0*dt*k1(j)
   end do

   ! calculate k2 and x'_n
   call EoM_RHS(zp, vp, gz, gv)
   do i = 0, N
      j = i + N + 1

      ! k2
      k2(i) = gz(i)
      k2(j) = gv(i)

      !x'_n
      zp(i) = z(i) + 0.5d0*dt*k2(i)
      vp(i) = v(i) + 0.5d0*dt*k2(j)
   end do

   ! calculate k3 and x'_n
   call EoM_RHS(zp, vp, gz, gv)
   do i = 0, N
      j = i + N + 1

      ! k3
      k3(i) = gz(i)
      k3(j) = gv(i)

      !x'_n
      zp(i) = z(i) + dt*k3(i)
      vp(i) = v(i) + dt*k3(j)
   end do

   ! calculate k4 and x_n+1
   call EoM_RHS(zp, vp, gz, gv)
   do i = 0, N
      j = i + N + 1

      ! k4
      k4(i) = gz(i)
      k4(j) = gv(i)

      !x'_n
      z(i) = z(i) + dt/6.0d0*(k1(i) + 2*(k2(i) + k3(i)) + k4(i))
      v(i) = v(i) + dt/6.0d0*(k1(j) + 2*(k2(j) + k3(j)) + k4(j))
   end do
end subroutine RK_4

subroutine EoM_RHS(z, v, fz, fv)
   ! Calculate f for RK2
   use gl_param
   implicit none

   integer :: i, j

   real(8) :: z(0:N), v(0:N), fz(0:N), fv(0:N)

   w2 = k/m

   ! To keep z_0 and v_0 unchanged, we just set corresponding component of f to 0
   fz(0) = 0d0; fz(N) = 0d0
   fv(0) = 0d0; fv(N) = 0d0

   ! Main loop for every other component
   do i = 1, N - 1
      fz(i) = v(i)
      fv(i) = w2*(z(i - 1) + z(i + 1) - 2.0d0*z(i))
   end do

end subroutine EoM_RHS
