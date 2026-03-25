module gl_param
   implicit none

   integer, parameter :: N = 2
   real(8), parameter :: sigma = 1.0d-3, eps = 1.0d-9, ep = 1.0d-9
   real(8), parameter :: dt = 1.0d-3

   real(8) :: r(3, N), v(3, N), F(3, N), m(N)
   real(8) :: current_time

end module gl_param

program main
   use gl_param
   implicit none

   print *, "hello"

   call init_cond()

   print *, r

   current_time = 0d0
   do while (current_time <= 1.0d0)
      call verlet1()
      call verlet2()

      current_time = current_time + dt
   end do

   print *, r

end program main

subroutine init_cond()
   use gl_param
   implicit none

   integer :: i, k

   do i = 1, N
      m(i) = 1.0d0
      do k = 1, 3
         if (k == 1) then
            r(k, i) = dble(i)*1d-3
         else
            r(k, i) = 0d0
         end if

         v(k, i) = 0d0
      end do
   end do
   call calc_F()

end subroutine init_cond

subroutine vec_diff(d, i, j, r_ij)
   use gl_param
   implicit none

   integer :: i, j, k
   real(8) :: d(3), r_ij

   r_ij = 0d0
   do k = 1, 3
      d(k) = r(k, i) - r(k, j)
      r_ij = r_ij + d(k)**2
   end do
   r_ij = sqrt(r_ij)
end subroutine vec_diff

subroutine calc_F()
   use gl_param
   implicit none

   integer :: i, j, k
   real(8) :: s, r_ij, inv_r_ij_sq
   real(8) :: d(3)

   s = 4d0*eps/sigma**2
   do i = 1, N
      do k = 1, 3
         F(k, i) = 0d0
      end do
      do j = 1, N
         if (i == j) cycle
         call vec_diff(d, i, j, r_ij)
         inv_r_ij_sq = 1/(r_ij**2 + ep**2)
         do k = 1, 3
            F(k, i) = F(k, i) + &
                      s*(12*(inv_r_ij_sq*sigma**2)**7 &
                         - 6*(inv_r_ij_sq*sigma**2)**4)*d(k)
         end do
      end do
   end do

end subroutine calc_F

subroutine verlet1()
   use gl_param
   implicit none

   integer :: i, k

   do i = 1, N
      do k = 1, 3
         r(k, i) = r(k, i) + v(k, i)*dt + dt**2/(2d0*m(i))*F(k, i)
      end do
   end do

end subroutine verlet1

subroutine verlet2()
   use gl_param
   implicit none

   integer :: i, k

   real(8) :: F_tmp(3, N)

   ! Save F^n
   do i = 1, N
      do k = 1, 3
         F_tmp(k, i) = F(k, i)
      end do
   end do

   call calc_F()

   ! Calculate v^n+1
   do i = 1, N
      do k = 1, 3
         v(k, i) = v(k, i) + dt/m(i)*0.5d0*(F(k, i) + F_tmp(k, i))
      end do
   end do

end subroutine verlet2
