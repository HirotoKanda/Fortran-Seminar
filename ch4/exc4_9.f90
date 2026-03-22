program main
   implicit none
   integer, parameter :: dims = 2
   real(8), parameter :: r = 1.0d0, pi = acos(-1.0d0)

   integer :: N, N1, i
   real(8) :: coord(dims), p, dist

   do i = 1, 7
      N = 10**i
      call pi_by_mc(N, r, pi, dims, N1, coord, p, dist)
   end do

   print *, "Value of pi by arccos            =", pi

end program main

subroutine distance(dims, dist, coord)
   implicit none

   integer ::dims, i
   real(8) :: coord(*), dist

   dist = 0.0d0
   do i = 1, dims
      dist = dist + coord(i)**2
   end do

   ! not needed if r = 1
   ! dist = sqrt(dist)
end subroutine distance

subroutine pi_by_mc(N, r, pi, dims, N1, coord, p, dist)
   implicit none

   integer :: N1, i, N, dims
   real(8) :: coord(dims), p, dist, r, pi

   N1 = 0
   do i = 1, N
      call random_number(coord)
      call distance(dims, dist, coord)
      if (dist < r) then
         N1 = N1 + 1
      else
         continue
      end if
   end do
   !print *, "# of points generated          N =", N
   ! print *, "# of points inside the circle N1 =", N1

   p = dble(4*N1)/dble(N)

   print *, "Estimated value of pi          p =", p, "N =", N

end subroutine pi_by_mc
