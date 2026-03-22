program main
   implicit none

   real(8) :: c, m_p, m_e, q
   real(8) :: m, v
   ! Lorentz factor
   real(8) :: gamma_01, gamma_90
   ! Kinetic Energy
   real(8) :: K_p_01, K_e_01
   real(8) :: K_p_09, K_e_09

   ! Constants
   c = 2.99792458d8      ! m /s
   m_p = 1.672621898d-27 ! kg
   m_e = 9.10938356d-31  ! kg
   q = 1.6021766208d-19  ! J / eV

   print *, "Rest energy of electron m_e c^2 [eV] =", m_e*c**2/q
   print *, "Rest energy of proton   m_p c^2 [eV] =", m_p*c**2/q

   ! Calculation of Kinetic Energy at v = 0.01c, 0.9c
   gamma_01 = 1.0d0/sqrt(1 - 0.01d0**2)
   gamma_90 = 1.0d0/sqrt(1 - 0.90d0**2)

   K_p_01 = m_p*(gamma_01 - 1.0d0)*c**2 ! J
   K_e_01 = m_e*(gamma_01 - 1.0d0)*c**2 ! J

   print *, "Kinetic energy of electron at 0.01c [eV] =", K_e_01/q
   print *, "Kinetic energy of proton at 0.01c   [eV] =", K_p_01/q

end program main
