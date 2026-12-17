module type
    use donnees
    implicit none

    type Cellule
        real(PR) :: xc, yc
        real(PR):: aire
        real(PR):: temperature
        real(PR):: source
    end type Cellule

    type Arete
        integer::Cellule_1
        integer:: Cellule_2
        real(PR):: tau
        real(PR) :: longueur
        integer :: type_cl          
        real(PR) :: valeur_cl         
    end type Arete

contains

    function calcul_aire(n_sommets,x, y) result(aire)
        integer, intent(in) :: n_sommets
        real(PR), dimension(n_sommets), intent(in) :: x, y
        real(PR) :: aire, s
        integer:: i, v

        s= 0.0_PR
        do i = 1, n_sommets
            if (i < n_sommets) then
                v= i+1
            else
                v= 1
            end if
            s= s + (x(i)*y(v)-x(v)*y(i))
        end do
        aire= 0.5_PR*abs(s)

    end function calcul_aire

    subroutine Initialisation(n_cellules, n_aretes, nmax_som, cellules, aretes, x_coords, y_coords, &
                          voisins_arete, sommets_arete_x, sommets_arete_y, xc, yc, nb_sommets)
        integer, intent(in) :: n_cellules, n_aretes, nmax_som
        type(Cellule), dimension(n_cellules), intent(inout) :: cellules
        integer, dimension(n_cellules), intent(in) :: nb_sommets
        type(Arete), dimension(n_aretes), intent(inout) :: aretes
        integer, dimension(n_aretes, 2), intent(in) :: voisins_arete
        real(PR), dimension(n_aretes, 2), intent(in) :: sommets_arete_x, sommets_arete_y
        real(PR), dimension(n_cellules, nmax_som), intent(in) :: x_coords, y_coords
        integer :: i, c1, c2, ns
        real(PR), dimension(n_cellules), intent(in) :: xc, yc
        real(PR) :: xa, ya, xb, yb, l_arete, de
        

        do i=1, n_cellules
            ns= nb_sommets(i)
            cellules(i)%xc= xc(i)
            cellules(i)%yc= yc(i)
            cellules(i)%aire= calcul_aire(ns, x_coords(i,1:ns), y_coords(i,1:ns))
            
            cellules(i)%temperature= Tinit

            cellules(i)%source= 0.0_PR
        end do

        do i=1, n_aretes
            aretes(i)%Cellule_1= voisins_arete(i, 1)
            aretes(i)%Cellule_2= voisins_arete(i, 2)

            xa= sommets_arete_x(i, 1)
            ya= sommets_arete_y(i, 1)
            xb= sommets_arete_x(i, 2)
            yb= sommets_arete_y(i, 2)
            l_arete= sqrt((xb-xa)**2+(yb-ya)**2)
            aretes(i)%longueur= l_arete
            c1= aretes(i)%Cellule_1
            c2= aretes(i)%Cellule_2

            if (c2 == 0) then
                de= abs((xb-xa)*(ya-cellules(c1)%yc) - (xa-cellules(c1)%xc)*(yb-ya))/l_arete
                aretes(i)%type_cl= 2         
                aretes(i)%valeur_cl= 0.0_PR
            else
                de= sqrt((cellules(c2)%xc-cellules(c1)%xc)**2+(cellules(c2)%yc-cellules(c1)%yc)**2)
                aretes(i)%type_cl= 0
                aretes(i)%valeur_cl= 0.0_PR
            end if
            aretes(i)%tau= lambda_acier*l_arete/de
        end do
    end subroutine Initialisation

    subroutine ecrire_resultats(nom, n_cellules, cellules)
        character(len=*), intent(in) :: nom
        integer, intent(in) :: n_cellules
        type(Cellule), intent(in) :: cellules(n_cellules)
        integer :: i, u
        open(newunit=u, file=nom, status='replace')
        do i = 1, n_cellules
            write(u, *) cellules(i)%xc, cellules(i)%yc, cellules(i)%temperature
        end do
        close(u)
    end subroutine ecrire_resultats
    
end module type