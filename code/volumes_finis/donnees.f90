module donnees
    implicit none

    integer, parameter :: PR=8
    real(PR), parameter :: pi = 4.0_PR*atan(1.0_PR)
    real(PR), parameter :: eps=1.0e-10_PR
    integer, parameter :: Nmax = 1000
    !Propiétés du matériau
    real(PR), parameter :: lambda_acier = 50.0_PR     
    real(PR), parameter :: rho_acier    = 7850.0_PR    
    real(PR), parameter :: cp_acier     = 490.0_PR     


    real(PR), parameter :: beta_pertes = 10.0_PR    
    real(PR), parameter :: u_ext = 20.0_PR 
    real(PR), parameter :: Tinit = 20.0_PR
    
end module donnees