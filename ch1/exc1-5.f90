program main
   implicit none

   real(8) :: pi
   complex(kind(0d0)) :: r2, r10 ! Declare each component as double precision
   complex(kind(0d0)) :: w2, w10

   pi = acos(-1.0d0)
   i = cmplx(0.0d0, 1.0d0)
   t2 = 2.0d0*pi/5.0d0

   w2 = cmplx(cos(t2), sin(t2))
   w10 = cmplx(cos(pi/5.0d0), sin(pi/5.0d0))

   r2 = 2.0d0**0.2.0d0
   r10 = 10.0d0**0.1.0d0

   print *, " 5th roots of 2  ="
   print *, r2*w2, r2*w2**2, r2*w2**3, r2*w2**4, r2*w2**5
   print *, "10th roots of 10 ="
   print *, r10*w10, r10*w10**2, r10*w10**3, r10*w10**4, r10*w10**5

end program main
