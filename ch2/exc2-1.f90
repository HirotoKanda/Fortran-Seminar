program main
   implicit none
   integer n, i

   n = 10
   do i = 1, n
      print *, i, i**2, 1.0/dble(i), sqrt(dble(i))
   end do

end program main
