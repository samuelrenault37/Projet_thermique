program main
    use donnees
    use type
    use systeme
    use solveur
    implicit none

    integer :: n_cellules, n_aretes, n, n_pas
    real(PR) :: dt, t, t_final
    type(Cellule), allocatable :: cellules(:)
    type(Arete), allocatable :: aretes(:)
    real(PR), allocatable :: A(:,:), x(:), b(:)
    character(len=40) :: nom_fichier

    dt = 1.0_PR
    t_final = 600.0_PR
    n_pas = nint(t_final/dt)
    t = 0.0_PR

    allocate(cellules(n_cellules), aretes(n_aretes))
    allocate(A(n_cellules, n_cellules), x(n_cellules), b(n_cellules))

    x = cellules%temperature
    do n = 1, n_pas
        call creation_systeme(n_cellules, n_aretes, cellules, aretes, dt, A, b)
        call gradient_conjugue(n_cellules, A, b, x)
        cellules%temperature = x
        t = t + dt

        if (mod(n, 100) == 0) then
            write(nom_fichier, '(A,I6.6,A)') 'resultat_', n, '.dat'
            call ecrire_resultats(nom_fichier, n_cellules, cellules)
        end if
    end do

end program main