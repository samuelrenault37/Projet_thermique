module init_mod
    
    use precision_mod
    use donnees_mod
    use function_mod
    
    implicit none
    
    contains
    
    ! initialise la structure du maillage en allouant les tableaux nécéssaires
    ! et en recopiant les coordonnées des points du fichier de donnée dans la structure du maillage
    subroutine init_mesh()
        
        call init_vertices()
        
        mesh%triangles%num = 0
        
        ! il faudra modifier nb_vertices en nb_triangle quand on saura le calculer à l'avance
        allocate(mesh%triangles%vertex_ID(nb_vertices,0:2))
        allocate(mesh%triangles%neighbor_ID(nb_vertices,0:2))
        allocate(mesh%triangles%sub_determinant(nb_vertices,0:2))
        mesh%triangles%allocated_num = nb_vertices
        
    end subroutine init_mesh
    
    
    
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
    
    
    
    ! met dans le maillage le premier triangle ainsi que les 3 ghost_triangles qu'il engendre
    subroutine firsts_triangles()
        type(point_2D_t) :: p1, p2, p3, temp_p
        integer :: ID_p1, ID_p2, ID_p3, ID_t1, ID_t2, ID_t3, ID_t4
        real(pr), dimension(2) :: u, v
        
        ! on utilise des variables pour que le code soit plus général et lisible 
        ! mais on connait ici les identifiants des sommets car ce sont les premiers: on les assigne
        ID_p1 = 1
        ID_p2 = 2
        ID_p3 = 3
        
        ! pour choisir les points, on prend les trois premiers non alignés
        p1 = mesh%vertices%vertex(ID_p1)
        p2 = mesh%vertices%vertex(ID_p2)
        p3 = mesh%vertices%vertex(ID_p3)
        
        u = p2%coord - p1%coord
        v = p3%coord - p1%coord
        
        ! verification du non alignement, et modification si ce n'est pas le cas
        do while (0.5_PR * abs(det_2V(u, v)) < 1d-5)
            ID_p3 = ID_p3 + 1
            p3 = mesh%vertices%vertex(ID_p3)
            v = p3%coord - p1%coord
        end do
        
        ! on remet les sommets du premier triangle dans les trois premiers emplacement de vertex (car ca permet d'avoir tout les points à insérer après)
        temp_p = mesh%vertices%vertex(3)
        mesh%vertices%vertex(3) = p3
        mesh%vertices%vertex(ID_p3) = temp_p
        ID_p3 = 3
        
        
        ! on utilise des variables pour que le code soit plus général et lisible 
        ! mais on connait ici les identifiants des triangles car ce sont les premiers: on les assigne
        ID_t1 = 1
        ID_t2 = 2
        ID_t3 = 3
        ID_t4 = 4
        
        
        ! on verifie dans quel ordre associé les points pour orienté le triangle dans le sens trigo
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
        mesh%triangles%sub_determinant(ID_t1, :) = sub_det(ID_t1)
        
        ! on oublie pas de mettre a jour le nombre de triangles dans le maillage
        mesh%triangles%num = 4
        
        ! print *, is_oriented(1, 1, mesh%vertices%vertex(5))
        
    end subroutine firsts_triangles
    
    subroutine init_cavity(ID_new_t)
        integer :: ID_new_t
        
        cavity%deleted_vertices%num=1
        cavity%deleted_vertices%allocated_num = 20

        cavity%new_triangles%num=0
        cavity%new_triangles%allocated_num=30

        allocate(cavity%deleted_vertices%old_triangle_ID(20))
        allocate(cavity%new_triangles%boundary_edges(30))

        cavity%deleted_vertices%old_triangle_ID(1) = ID_new_t

    end subroutine init_cavity

    subroutine clear_mesh()
        deallocate(mesh%triangles%vertex_ID, mesh%triangles%neighbor_ID, mesh%triangles%sub_determinant, mesh%vertices%vertex, cavity%deleted_vertices%old_triangle_ID)
    end subroutine clear_mesh
    
end module init_mod
