program main
   implicit none
   real(8) :: pi
   real(8) :: E
   complex(kind(0d0)) I, Z
   complex(kind(0d0)) Z_R, Z_L, Z_C
   real(8) :: R, R_L, L, f, w, C
   complex(kind(0d0)) Z_s, Z_p
   complex(kind(0d0)) I_s, I_p
   complex(kind(0d0)) Z_p_recip
   complex(kind(0d0)) EI_s, EI_p
   real(8) :: P_s, P_p, pr_s, pr_p

   pi = acos(-1.0d0)
   f = 60.0d0 !Hz
   w = 2.0d0*pi*f
   E = 100.0d0 ! 100V

   R = 100.0d0  ! 100   Ω
   R_L = 10.0d0 ! 10    Ω
   L = 0.04d-3  ! 0.04 mH
   C = 100.0d-6 ! 100  μF

   Z_R = cmplx(R, 0d0)
   Z_L = cmplx(R_L, w*L)
   Z_C = cmplx(0d0, -1.0d0/(w*C))

! debugging lines
   print *, "ω   =", w

   print *, "Z_R =", Z_R
   print *, "Z_L =", Z_L
   print *, "Z_C =", Z_C

   Z_s = Z_R + Z_L + Z_C

   ! 逆数
   Z_p_recip = 1.0d0/Z_R + 1.0d0/Z_L + 1.0d0/Z_C
   Z_p = 1.0d0/Z_p_recip

   print *, "Complex impedance for series   =", Z_s, "Ω"
   print *, "Complex impedance for parallel =", Z_p, "Ω"

   I_s = E/Z_s
   I_p = E/Z_p

   print *, "Complex current for series     =", I_s, "A"
   print *, "Complex current for parallel   =", I_p, "A"

   EI_s = E*I_s
   EI_p = E*I_p
   P_s = real(EI_s)
   P_p = real(EI_p)
   pr_s = P_s/abs(EI_s)
   pr_p = P_p/abs(EI_p)

   print *, "Effective power for series     =", P_s, "W"
   print *, "Effective power for parallel   =", P_p, "W"
   print *, "Power rate for series          =", pr_s
   print *, "Power rate for parallel        =", pr_p

end program main
