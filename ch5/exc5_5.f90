module gl_var
   implicit none

   ! Const.
   real(8), parameter :: pi = acos(-1d0)

   ! Parameters
   integer, parameter :: M = 100, N = 100
   real(8), parameter :: h = 1.0d-3, eps = 1.0d-12

   real(8) :: V1(0:M, 0:N), V2(0:M, 0:N), rho(0:M, 0:N)
   real(8) :: max_err, dif, w
end module gl_var

program main
   use gl_var
   implicit none

   integer :: loop_number, l
   do l = 1, 10
      loop_number = 0
      w = 1d0 + dble(l)/10d0
      max_err = 1d2
      call init_vals()
      do while (max_err > eps)
         call GS_SOR()
         loop_number = loop_number + 1
      end do
      write (70, *) w, loop_number
      print *, w, loop_number
   end do

end program main

subroutine init_vals()
   use gl_var
   implicit none

   integer :: i, j

   do i = 0, M
      do j = 0, N
         V1(i, j) = 0d0
         V2(i, j) = 0d0

         rho(i, j) = sin(2*pi*i/M)*sin(2*pi*j/N)
      end do
   end do

end subroutine init_vals

subroutine GS_SOR()
   use gl_var
   implicit none

   integer :: i, j

   !V1 = V^k, V2 = V^k+1, V_tmp = V^k+1^\prime
   real(8) :: V_tmp(0:M, 0:N), err

   ! main step for GS/ SOR
   max_err = 0d0
   do i = 1, M - 1
      do j = 1, N - 1
         V_tmp(i, j) = 0.25d0*(V2(i - 1, j) + V2(i, j - 1) + V1(i + 1, j) + V1(i, j + 1) + rho(i, j)*h**2)
         ! err = V2 - V1
         err = w*(V_tmp(i, j) - V1(i, j))
         V2(i, j) = V1(i, j) + err
         max_err = max(abs(err), max_err) ! return value in 2nd input
         V1(i, j) = V2(i, j)
      end do
   end do

end subroutine GS_SOR
