program main
   implicit none

   ! Parameters
   integer, parameter :: L = 100, n = 200, i1 = 40, i2 = 60

   real(8), parameter :: h = 1.0d0, u = -1.0d0, dt = 0.5d0
   real(8) :: f1(0:L), g1(0:L)
   real(8) :: f2(0:L), g2(0:L)

   integer :: m, i

   !Initialize
   call init_cond(f1, g1, L, i1, i2)

   !Main loop
   do n = 1, m
      call cip_update(f1, g1, f2, g2, L, h, u, dt)
      ! Update f1
      do i = 0, L
         f1(i) = f2(i)
         g1(i) = g2(i)
      end do
   end do

end program main

! initial conditions
subroutine init_cond(f, g, L, i1, i2)
   implicit none
   integer, intent(in)    :: L, i1, i2
   real(8), intent(out)   :: f(0:L), g(0:L)
   integer :: i

   do i = 0, L
      if (i > i1 .and. i < i2) then
         f(i) = 1.0d0
      else
         f(i) = 0.0d0
      end if
      g(i) = 0.0d0
   end do

end subroutine init_cond

! cip
subroutine cip(f1, g1, f2, g2, L, h, u, dt)
   implicit none
   integer :: L
   real(8) :: f1(0:L), g1(0:L)
   real(8) :: f2(0:L), g2(0:L)
   real(8) :: h, u, dt

   real(8) :: ai, bi, x
   integer :: i

   x = -u*dt

   ! Boundary condition
   f2(L) = 0.0d0
   g2(L) = 0.0d0

   do i = 0, L - 1
      ! Calculate coefficients a_i and b_i
      ai = (g1(i) + g1(i + 1))/(h**2) + 2.0d0*(f1(i) - f1(i + 1))/(h**3)
      bi = 3.0d0*(f1(i + 1) - f1(i))/(h**2) - (2.0d0*g1(i) + g1(i + 1))/h

      ! CIP interpolation
      f2(i) = ai*x**3 + bi*x**2 + g1(i)*x + f1(i)
      g2(i) = 3.0d0*ai*x**2 + 2.0d0*bi*x + g1(i)
   end do

end subroutine cip
