program main
   implicit none
   integer N, i
   real(8) :: pi, w_c, dt, T
   real(8) :: u0, v0
   real(8) :: u_new, v_new, u, v

   ! Initialization
   w_c = 10.0d0
   N = 10.d0
   T = 2.0*pi/w_c !Period
   dt = T/dble(N)

   u0 = 1; v0 = 0

   ! Main Loop 1: Euler method
   print *, "Euler method:"
   u = u0; v = v0
   ! 1 Period
   do i = 1, N
      ! Require u and v
      u_new = u + w_c*v*dt
      v_new = v - w_c*u*dt
      u = u_new
      v = v_new
   end do

   print *, "u (1T) =", u
   print *, "v (1T) =", v

   do i = 1, 10*N
      ! Require u and v
      u_new = u + w_c*v*dt
      v_new = v - w_c*u*dt
      u = u_new
      v = v_new
   end do

   print *, "u (10T) =", u
   print *, "v (10T) =", v

   ! Main loop 2: Symplectic method
   print *, "Symplectic method"

   ! 1 period
   u = u0; v = v0
   do i = 1, N
      ! Require u and v
      u_new = u + w_c*v*dt
      v_new = v - w_c*u_new*dt
      u = u_new
      v = v_new
   end do

   print *, "u (1T) =", u
   print *, "v (1T) =", v

   ! 10 periods
   u = u0; v = v0
   do i = 1, N
      ! Require u and v
      u_new = u + w_c*v*dt
      v_new = v - w_c*u_new*dt
      u = u_new
      v = v_new
   end do

   print *, "u (10T) =", u
   print *, "v (10T) =", v
end program main
