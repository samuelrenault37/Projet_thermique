module systeme
    use donnees
    use type
    implicit none
    
contains

    subroutine creation_systeme(n_cellules, n_aretes, cellules, aretes, dt, A, b)
        integer, intent(in) :: n_cellules, n_aretes
        type(Cellule), dimension(n_cellules), intent(in) :: cellules
        type(Arete), dimension(n_aretes), intent(in) :: aretes
        real(PR), intent(in) :: dt
        real(PR), dimension(n_cellules, n_cellules), intent(out) :: A
        real(PR), dimension(n_cellules), intent(out) :: b
        integer :: i, c1, c2
        real(PR) :: aire_K, tau

        A= 0.0_PR
        b= 0.0_PR

        do i = 1, n_cellules
            aire_K= cellules(i)%aire

            A(i, i)= rho_acier*cp_acier*aire_K/dt + beta_pertes*aire_K

            b(i)= rho_acier*cp_acier*aire_K/dt*cellules(i)%temperature &
                    + aire_K*(cellules(i)%source + beta_pertes*u_ext)
        end do

        do i= 1, n_aretes
            c1= aretes(i)%Cellule_1
            c2= aretes(i)%Cellule_2
            tau= aretes(i)%tau

            select case (aretes(i)%type_cl)
            case (0)   ! arête interne
                A(c1, c1)= A(c1, c1)+tau
                A(c2, c2)= A(c2, c2)+tau
                A(c1, c2)= A(c1, c2)-tau
                A(c2, c1)= A(c2, c1)-tau
            case (1)   ! Dirichlet
                A(c1, c1)= A(c1, c1)+tau
                b(c1)= b(c1)+tau*aretes(i)%valeur_cl
            case (2)   ! Neumann 
                b(c1)= b(c1)-aretes(i)%valeur_cl*aretes(i)%longueur
            end select
        end do

    end subroutine creation_systeme
    
end module systeme