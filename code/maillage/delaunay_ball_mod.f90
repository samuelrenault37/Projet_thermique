module delaunay_ball_mod
    
    use precision_mod
    use donnees_mod
    use function_mod
    
    contains
    
    function get_ID_in_mesh(ID_in_cavity) result(ID_in_mesh)
        integer, intent(in) :: ID_in_cavity
        integer :: ID_in_mesh
        
        if (ID_in_cavity == cavity%deleted%num + 1) then
            ID_in_mesh = mesh%triangles%num +1
        else if (ID_in_cavity == cavity%deleted%num + 2) then
            ID_in_mesh = mesh%triangles%num +2
        else
            ID_in_mesh = cavity%deleted%old_triangle_ID(ID_in_cavity)
        end if
        
    end function get_ID_in_mesh
    
    function union_delaunay_ball() result(ID_next_t)
        integer :: num_new_triangle, ID_p0, ID_p1, ID_p2, ID_neighbor_in_cavity, ID_t_to_create, ID_t_neigbor_in_mesh
        integer :: i, ID_next_t
        
        num_new_triangle = cavity%new_triangles%num
        ID_next_t = -1
        
        do i = 1,num_new_triangle
            
            ID_p0 = cavity%new_triangles%boundary_edges(i)%triangle_vertices(0)
            ID_p1 = cavity%new_triangles%boundary_edges(i)%triangle_vertices(1)
            ID_p2 = cavity%new_triangles%boundary_edges(i)%triangle_vertices(2)
            
            ID_t_to_create = get_ID_in_mesh(i)
            ! modifiaction des points associé aux triangles à delete

            ! on recupère le triangle si c'est le premier non fantome
            if (ID_next_t == -1 .AND. ID_p2 /= 0) then
                ID_next_t = ID_t_to_create
            end if
            
            mesh%triangles%vertex_ID(ID_t_to_create, 0) = ID_p0
            mesh%triangles%vertex_ID(ID_t_to_create, 1) = ID_p1
            mesh%triangles%vertex_ID(ID_t_to_create, 2) = ID_p2
            
            ! maintenant que les sommets sont à jour, on peut recalculer les sub_determinants
            if (ID_p2 /= 0) then
                mesh%triangles%sub_determinant(ID_t_to_create, :) = sub_det(ID_t_to_create)
            end if
            
            !modification des voisins dont on peut faire les associations
            if (cavity%new_triangles%boundary_edges(i)%is_swip) then
                ! le voisin extérieur à la cavité sens 1
                mesh%triangles%neighbor_ID(ID_t_to_create, 1) = cavity%new_triangles%boundary_edges(i)%adjacent_triangle_ID
                
                ! le voisin extérieur à la cavité sens 2
                ID_t_neigbor_in_mesh = cavity%new_triangles%boundary_edges(i)%adjacent_triangle_ID
                mesh%triangles%neighbor_ID(ID_t_neigbor_in_mesh/3, modulo(ID_t_neigbor_in_mesh,3)) = ID_t_to_create*3 + 1
                
                
                
                ! le voisin de "gauche" intérieur à la cavité sens 1
                ID_neighbor_in_cavity = cavity%adjacency_map(mesh%vertices%vertex(ID_p0)%index_cavity)
                ID_t_neigbor_in_mesh = get_ID_in_mesh(ID_neighbor_in_cavity/3)
                mesh%triangles%neighbor_ID(ID_t_to_create, 2) = ID_t_neigbor_in_mesh*3 + modulo(ID_neighbor_in_cavity,3)
                
                ! le voisin de "gauche" intérieur à la cavité sens 2
                if(cavity%new_triangles%boundary_edges(ID_neighbor_in_cavity/3)%is_swip) then 
                    mesh%triangles%neighbor_ID(ID_t_neigbor_in_mesh, 0) = ID_t_to_create*3 + 2
                else
                    mesh%triangles%neighbor_ID(ID_t_neigbor_in_mesh, 2) = ID_t_to_create*3 + 2
                end if
                
            else
                ! le voisin extérieur à la cavité sens 1
                mesh%triangles%neighbor_ID(ID_t_to_create, 0) = cavity%new_triangles%boundary_edges(i)%adjacent_triangle_ID
                
                ! le voisin extérieur à la cavité sens 2
                ID_t_neigbor_in_mesh = cavity%new_triangles%boundary_edges(i)%adjacent_triangle_ID
                mesh%triangles%neighbor_ID(ID_t_neigbor_in_mesh/3, modulo(ID_t_neigbor_in_mesh,3)) = ID_t_to_create*3 + 0
                
                
                
                ! le voisin de "gauche" intérieur à la cavité sens 1
                ID_neighbor_in_cavity = cavity%adjacency_map(mesh%vertices%vertex(ID_p2)%index_cavity)
                ID_t_neigbor_in_mesh = get_ID_in_mesh(ID_neighbor_in_cavity/3)
                mesh%triangles%neighbor_ID(ID_t_to_create, 1) = ID_t_neigbor_in_mesh*3 + modulo(ID_neighbor_in_cavity,3)
                
                ! le voisin de "gauche" intérieur à la cavité sens 2
                if(cavity%new_triangles%boundary_edges(ID_neighbor_in_cavity/3)%is_swip) then 
                    mesh%triangles%neighbor_ID(ID_t_neigbor_in_mesh, 0) = ID_t_to_create*3 + 1
                else
                    mesh%triangles%neighbor_ID(ID_t_neigbor_in_mesh, 2) = ID_t_to_create*3 + 1
                end if
            end if
        end do
        
        mesh%triangles%num = mesh%triangles%num + 2
        
    end function union_delaunay_ball
    
end module delaunay_ball_mod
