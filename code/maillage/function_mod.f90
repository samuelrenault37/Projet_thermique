module function_mod
    
    use precision_mod
    use donnees_mod
    
    implicit none
    
    contains
    
    subroutine init()
        
        ! call init_mesh()
        
        call init_vertices()
        
        mesh%triangles%num = 0
        
        ! il faudra modifier nb_vertices en nb_triangle quand on saura le calculer à l'avance
        
        allocate(mesh%triangles%vertex_ID(nb_vertices,0:2))
        allocate(mesh%triangles%neighbor_ID(nb_vertices,0:2))
        allocate(mesh%triangles%sub_determinant(nb_vertices,0:2))
        mesh%triangles%allocated_num = nb_vertices
        
    end subroutine init
    
    ! initialise le contenu de vertices
    ! c'est ici que le tri se fera si on peut l'implementer.
    ! pour le moment on se contente de lire les points dans l'ordre du fichier 
    subroutine init_vertices()
        integer :: i, ID
        
        open(1,file="../data/generated_points.dat")
        read (1,*) nb_vertices
        mesh%vertices%num = nb_vertices
        
        allocate(mesh%vertices%vertex(nb_vertices))
        mesh%vertices%allocated_num = nb_vertices
        
        do i = 1, nb_vertices
            read (1,*) ID, mesh%vertices%vertex(ID)%coord(1), mesh%vertices%vertex(ID)%coord(2)
            mesh%vertices%vertex(ID)%padding = 0 ! dans le doute on initialise à zéro
        end do
        
        close(1)
    end subroutine init_vertices
    
    function det_2V(u,v) result(det)
        real(pr), dimension(2), intent(in) :: u, v
        real(pr) :: det
        
        det = u(1)*v(2) - v(1)*u(2)
        
    end function det_2V
    
    subroutine first_triangle()
        type(point_2D_t) :: p1, p2, p3
        integer :: ID_p1, ID_p2, ID_p3, ID_t1, ID_t2, ID_t3, ID_t4
        real(pr), dimension(2) :: u, v
        
        ID_p1 = 1
        ID_p2 = 2
        ID_p3 = 3
        
        p1 = mesh%vertices%vertex(ID_p1)
        p2 = mesh%vertices%vertex(ID_p2)
        p3 = mesh%vertices%vertex(ID_p3)
        
        ! methode avec l'equation de la droite engendré par les deux premier points (pas très général)
        ! a = (p1%coord(2) -p2%coord(2))/(p1%coord(1) - p2%coord(1))
        ! b = p1%coord(2) - a*p1%coord(1)
        
        ! do while (abs(p3%coord(2) - a*p3%coord(1) + b) < 1d-5)
        !     ID_p3 = ID_p3 + 1
        !     p3 = mesh%vertices%vertex(ID_p3)
        ! end do
        
        u = p2%coord - p1%coord
        v = p3%coord - p1%coord
        
        do while (0.5_PR * abs(det_2V(u, v)) < 1d-5)
            ID_p3 = ID_p3 + 1
            p3 = mesh%vertices%vertex(ID_p3)
            v = p3%coord - p1%coord
        end do
        
        ! print *, "ID_p3 = ", ID_p3, " et det(u,v) = ", det_2V(u, v)
        ! print *, det_2V([0._PR,2._PR],[3._PR,0._PR])


        ID_t1 = 1
        ID_t2 = 2
        ID_t3 = 3
        ID_t4 = 4
        
        ! print *,"quel cas ? :", det_2V(u, v)

        if (det_2V(u, v) > 0) then
            ! sens u
            mesh%triangles%vertex_ID(ID_t1, 0) = ID_p1
            mesh%triangles%vertex_ID(ID_t1, 1) = ID_p2
            mesh%triangles%vertex_ID(ID_t1, 2) = ID_p3
            
            ! creation des trois premiers ghost_triangles (à contre sens)
            mesh%triangles%vertex_ID(ID_t2, 0) = ID_p2
            mesh%triangles%vertex_ID(ID_t2, 1) = ID_p1
            mesh%triangles%vertex_ID(ID_t2, 2) = 0      ! ID_p_inf

            mesh%triangles%vertex_ID(ID_t3, 0) = ID_p3
            mesh%triangles%vertex_ID(ID_t3, 1) = ID_p2
            mesh%triangles%vertex_ID(ID_t3, 2) = 0

            mesh%triangles%vertex_ID(ID_t4, 0) = ID_p1
            mesh%triangles%vertex_ID(ID_t4, 1) = ID_p3
            mesh%triangles%vertex_ID(ID_t4, 2) = 0

            ! on etablie les voisins (les index sont associé aux faces du maillage exprimé en fonction du numero de la face [1,2,3] et de l'ID des triangles)
            ! on recupère les informations qui nous interesse par division euclidienne
            mesh%triangles%neighbor_ID(ID_t1, 0) = 3*ID_t3 + 2
            mesh%triangles%neighbor_ID(ID_t1, 1) = 3*ID_t4 + 2
            mesh%triangles%neighbor_ID(ID_t1, 2) = 3*ID_t2 + 2

            mesh%triangles%neighbor_ID(ID_t2, 0) = 3*ID_t4 + 1
            mesh%triangles%neighbor_ID(ID_t2, 1) = 3*ID_t3 + 0
            mesh%triangles%neighbor_ID(ID_t2, 2) = 3*ID_t1 + 2

            mesh%triangles%neighbor_ID(ID_t3, 0) = 3*ID_t2 + 1
            mesh%triangles%neighbor_ID(ID_t3, 1) = 3*ID_t4 + 0
            mesh%triangles%neighbor_ID(ID_t3, 2) = 3*ID_t1 + 0

            mesh%triangles%neighbor_ID(ID_t4, 0) = 3*ID_t3 + 1
            mesh%triangles%neighbor_ID(ID_t4, 1) = 3*ID_t2 + 0
            mesh%triangles%neighbor_ID(ID_t4, 2) = 3*ID_t1 + 1

        else
            ! sens v
            mesh%triangles%vertex_ID(3*ID_t1, 0) = ID_p1
            mesh%triangles%vertex_ID(3*ID_t1, 1) = ID_p3
            mesh%triangles%vertex_ID(3*ID_t1, 2) = ID_p2

            ! creation des trois premiers ghost_triangles (à contre sens)
            mesh%triangles%vertex_ID(ID_t2, 0) = ID_p1
            mesh%triangles%vertex_ID(ID_t2, 1) = ID_p2
            mesh%triangles%vertex_ID(ID_t2, 2) = 0

            mesh%triangles%vertex_ID(ID_t3, 0) = ID_p2
            mesh%triangles%vertex_ID(ID_t3, 1) = ID_p3
            mesh%triangles%vertex_ID(ID_t3, 2) = 0

            mesh%triangles%vertex_ID(ID_t4, 0) = ID_p3
            mesh%triangles%vertex_ID(ID_t4, 1) = ID_p1
            mesh%triangles%vertex_ID(ID_t4, 2) = 0

            ! on etablie les voisins (les index sont associés aux faces du maillage exprimé en fonction du numero de la face [1,2,3] et de l'ID des triangles)
            ! on recupère les informations qui nous interesse par division euclidienne
            mesh%triangles%neighbor_ID(ID_t1, 0) = 3*ID_t3 + 2
            mesh%triangles%neighbor_ID(ID_t1, 1) = 3*ID_t2 + 2
            mesh%triangles%neighbor_ID(ID_t1, 2) = 3*ID_t4 + 2

            mesh%triangles%neighbor_ID(ID_t2, 0) = 3*ID_t3 + 1
            mesh%triangles%neighbor_ID(ID_t2, 1) = 3*ID_t4 + 0
            mesh%triangles%neighbor_ID(ID_t2, 2) = 3*ID_t1 + 1

            mesh%triangles%neighbor_ID(ID_t3, 0) = 3*ID_t4 + 1
            mesh%triangles%neighbor_ID(ID_t3, 1) = 3*ID_t2 + 0
            mesh%triangles%neighbor_ID(ID_t3, 2) = 3*ID_t1 + 0

            mesh%triangles%neighbor_ID(ID_t4, 0) = 3*ID_t2 + 1
            mesh%triangles%neighbor_ID(ID_t4, 1) = 3*ID_t3 + 0
            mesh%triangles%neighbor_ID(ID_t4, 2) = 3*ID_t1 + 2

        end if

        ! calcul et initialisation des sub-determinant dans le triangle normal (pas de sens pour les ghost_triangles)
        
        ! on recupère les vrais index associé aux points du premier triangle (pris dans l'ordre associé au triangle)
        ID_p1 = mesh%triangles%vertex_ID(ID_t1, 0)
        ID_p2 = mesh%triangles%vertex_ID(ID_t1, 1)
        ID_p3 = mesh%triangles%vertex_ID(ID_t1, 2)

        
        
        
        
    end subroutine first_triangle
    
    ! subroutine add_first_triangle_in_mesh(ID_p1, ID_p2, ID_p3)
    !     integer, intent(in) :: ID_p1, ID_p2, ID_p3
        
    !     type(point_2D_t) :: p1, p2, p3
    !     integer :: ID_t
    !     real(pr), dimension(2) :: u, v
        
        
    !     p1 = mesh%vertices%vertex(ID_p1)
    !     p2 = mesh%vertices%vertex(ID_p2)
    !     p3 = mesh%vertices%vertex(ID_p3)
        
    !     u = p2%coord - p1%coord
    !     v = p3%coord - p1%coord
        
        
    !     ID_t = mesh%triangles%num
        
    !     if (det_2V(u, v) > 0) then
    !         mesh%triangles%vertex_ID(3*ID_t+1) = ID_p1
    !         mesh%triangles%vertex_ID(3*ID_t+2) = ID_p2
    !         mesh%triangles%vertex_ID(3*ID_t+3) = ID_p3
    !     else
    !         mesh%triangles%vertex_ID(3*ID_t+1) = ID_p1
    !         mesh%triangles%vertex_ID(3*ID_t+2) = ID_p3
    !         mesh%triangles%vertex_ID(3*ID_t+3) = ID_p2
    !     end if
        
    ! end subroutine add_triangle_in_mesh
    
    
    !pas utile à priori
    subroutine reallocate_tab(tab, new_size)
        integer, allocatable, intent(inout) :: tab(:)
        integer, intent(in) :: new_size
        integer, allocatable :: tmp(:)
        integer :: n
        
        n = size(tab)
        allocate(tmp(new_size))
        tmp = 0
        tmp(1:min(n, new_size)) = tab(1:min(n, new_size))
        call move_alloc(tmp, tab)
        
    end subroutine reallocate_tab
    
end module function_mod