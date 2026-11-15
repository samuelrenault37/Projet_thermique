module function_mod
    
    use precision_mod
    use donnees_mod
    
    implicit none
    
    contains
    
    subroutine init()
        
        ! call init_mesh()
        
        call init_vertices()
        
        mesh%triangles%num = 0
        
        allocate(mesh%triangles%vertex_ID(nb_vertices))
        allocate(mesh%triangles%neighbor_ID(nb_vertices))
        allocate(mesh%triangles%sub_determinant(nb_vertices))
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
        integer :: ID_3
        real(pr), dimension(2) :: u, v

        ID_3 = 3

        p1 = mesh%vertices%vertex(1)
        p2 = mesh%vertices%vertex(2)
        p3 = mesh%vertices%vertex(ID_3)
        
        ! methode avec l'equation de la droite engendré par les deux premier points (pas très général)
        ! a = (p1%coord(2) -p2%coord(2))/(p1%coord(1) - p2%coord(1))
        ! b = p1%coord(2) - a*p1%coord(1)
        
        ! do while (abs(p3%coord(2) - a*p3%coord(1) + b) < 1d-5)
        !     ID_3 = ID_3 + 1
        !     p3 = mesh%vertices%vertex(ID_3)
        ! end do

        u = p2%coord - p1%coord
        v = p3%coord - p1%coord
        
        do while (1._PR/2 * abs(det_2V(u, v)) < 1d-5)
            ID_3 = ID_3 + 1
            p3 = mesh%vertices%vertex(ID_3)
            v = p3%coord - p1%coord
        end do

        ! print *, "ID_3 = ", ID_3, " et det(u,v) = ", det_2V(u, v)
        ! print *, det_2V([0._PR,2._PR],[3._PR,0._PR])

    end subroutine first_triangle
    
    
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