program cip_1d_advection
   implicit none

   ! Parameters
   integer, parameter :: L = 100
   integer, parameter :: NT = 200
   real(8), parameter :: h = 1.0d0
   real(8), parameter :: u = -1.0d0
   real(8), parameter :: dt = 0.5d0

   ! Arrays
   real(8) :: f1(0:L), f2(0:L)
   real(8) :: g1(0:L), g2(0:L)

   integer :: n

   ! Initialize
   call init(f1, g1)

   ! Time stepping
   do n = 1, NT
      call cip_step(f1, g1, f2, g2)

      ! Swap arrays
      f1 = f2
      g1 = g2
   end do

   ! Output result
   call output(f1)

end program cip_1d_advection

subroutine init(f, g)
   implicit none
   integer, parameter :: L = 100
   real(8) :: f(0:L), g(0:L)
   integer :: i

   integer :: i1, i2

   ! Define region where f = 1
   i1 = 30
   i2 = 70

   do i = 0, L
      if (i > i1 .and. i < i2) then
         f(i) = 1.0d0
      else
         f(i) = 0.0d0
      end if

      g(i) = 0.0d0   ! initial derivative
   end do

end subroutine init

subroutine cip_step(f1, g1, f2, g2)
   implicit none
   integer, parameter :: L = 100
   real(8), parameter :: h = 1.0d0
   real(8), parameter :: u = -1.0d0
   real(8), parameter :: dt = 0.5d0

   real(8) :: f1(0:L), g1(0:L)
   real(8) :: f2(0:L), g2(0:L)

   real(8) :: a, b, X
   integer :: i

   X = -u*dt

   do i = 0, L - 1

      ! Calculate coefficients
      a = (g1(i) + g1(i + 1))/(h*h) + 2.0d0*(f1(i) - f1(i + 1))/(h*h*h)
      b = 3.0d0*(f1(i + 1) - f1(i))/(h*h) - (2.0d0*g1(i) + g1(i + 1))/h

      ! Update f
      f2(i) = a*X**3 + b*X**2 + g1(i)*X + f1(i)

      ! Update g
      g2(i) = 3.0d0*a*X**2 + 2.0d0*b*X + g1(i)

   end do

   ! Boundary condition
   f2(L) = 0.0d0
   g2(L) = 0.0d0

end subroutine cip_step
