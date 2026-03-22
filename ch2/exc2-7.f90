program main
   implicit none
   integer N, i, j, k
   real(8) :: pi
   real(8) :: V(0:100), G(0:100), H(0:100)
   real(8) :: h2, a, b, c, d(100)
   real(8) :: G0, V0

   N = 100
   ! Solve a V_(i-1) + b V_i + c V_(i+1) = d_i
   a = 1.0d0
   b = -2.0d0
   c = 1.0d0

   ! Difference
   h2 = 1.0d0/dble(N)**2

   !Initial voltage
   V0 = 0d0

   ! Initialize with boundary conditions
   pi = acos(-1.0d0)
   G(0) = 0.0d0; H(0) = dble(V0)
   V(0) = dble(V0)

   ! Substitute charge density into d = ρ
   ! 1:　ρ = 0
   V(N) = 0.0d0
   do i = 1, N
      !  d(i) = -0.0*h2
      ! 2: ρ = - sin(2πi/ N) * h2
      d(i) = -sin(2.0d0*pi*dble(i)*sqrt(h2))*h2

   end do

   ! V(N) = 1
   !

   do i = 1, N - 1
      G(i) = -c/(b + a*G(i - 1))
      H(i) = (d(i) - a*H(i - 1))/(b + a*G(i - 1))
   end do

   do j = N - 1, 1, -1
      V(j) = G(j)*V(j + 1) + H(j)
   end do

   ! Print results

   do i = 0, N
      print *, i, dble(i)/dble(N), V(i), G(i), H(i)
   end do

end program main
