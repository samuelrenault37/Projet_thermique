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
    
    ! subroutine recup_ID(ID_current_p)
    !     integer,intent(in)::ID_current_p
    !     integer ::current_ID_t, ID_p0, ID_p1, neighbor_1, neighbor_2, neighbor_3, arrete_1, arrete_2, arrete_3, i, j
    
    !     do i=1,cavity%deleted_vertices%num
    
    !         current_ID_t=cavity%deleted_vertices%old_triangle_ID(i)
    
    !         current_ID_t = cavity%deleted_vertices%old_triangle_ID(i)
    !         arrete_1 = mesh%triangles%neighbor_ID(current_ID_t, 0)
    !         arrete_2 = mesh%triangles%neighbor_ID(current_ID_t, 1)
    !         arrete_3 = mesh%triangles%neighbor_ID(current_ID_t, 2)
    
    !         neighbor_1 = arrete_1 / 3
    !         neighbor_2 = arrete_2 / 3
    !         neighbor_3 = arrete_3 / 3
    
    !         if (is_in_circle(neighbor_1, ID_current_p).EQV. .FALSE.) then
    
    !             cavity%new_triangles%num = cavity%new_triangles%num + 1
    !             j = cavity%new_triangles%num
    
    !             ! Face de neighbor_1 qui touche current_ID_t
    !             select case (mod(arrete_1, 3))
    !             case (0)
    !                 ID_p0 = mesh%triangles%vertex_ID(neighbor_1, 1)
    !                 ID_p1 = mesh%triangles%vertex_ID(neighbor_1, 2)
    !             case (1)
    !                 ID_p0 = mesh%triangles%vertex_ID(neighbor_1, 0)
    !                 ID_p1 = mesh%triangles%vertex_ID(neighbor_1, 2)
    !             case (2)
    !                 ID_p0 = mesh%triangles%vertex_ID(neighbor_1, 0)
    !                 ID_p1 = mesh%triangles%vertex_ID(neighbor_1, 1)
    !             end select
    
    !             cavity%new_triangles%boundary_edges(j)%triangle_vertices(0) = cavity%deleted_vertices%old_triangle_ID(i)
    !             cavity%new_triangles%boundary_edges(j)%triangle_vertices(1) = ID_p0
    !             cavity%new_triangles%boundary_edges(j)%triangle_vertices(2) = ID_p1
    !             cavity%new_triangles%boundary_edges(j)%triangle_vertices(3) = ID_current_p
    !             cavity%new_triangles%boundary_edges(j)%adjacent_triangle_ID = neighbor_1
    
    !         end if
    
    !         if (is_in_circle(neighbor_2, ID_current_p).EQV. .FALSE.) then 
    
    !             cavity%new_triangles%num = cavity%new_triangles%num + 1
    !             j = cavity%new_triangles%num
    
    !             ! Face de neighbor_2 qui touche current_ID_t
    !             select case (mod(arrete_2, 3))
    !             case (0)
    !                 ID_p0 = mesh%triangles%vertex_ID(neighbor_2, 1)
    !                 ID_p1 = mesh%triangles%vertex_ID(neighbor_2, 2)
    !             case (1)
    !                 ID_p0 = mesh%triangles%vertex_ID(neighbor_2, 0)
    !                 ID_p1 = mesh%triangles%vertex_ID(neighbor_2, 2)
    !             case (2)
    !                 ID_p0 = mesh%triangles%vertex_ID(neighbor_2, 0)
    !                 ID_p1 = mesh%triangles%vertex_ID(neighbor_2, 1)
    !             end select
    
    !             cavity%new_triangles%boundary_edges(j)%triangle_vertices(0) = cavity%deleted_vertices%old_triangle_ID(i)
    !             cavity%new_triangles%boundary_edges(j)%triangle_vertices(1) = ID_p0
    !             cavity%new_triangles%boundary_edges(j)%triangle_vertices(2) = ID_p1
    !             cavity%new_triangles%boundary_edges(j)%triangle_vertices(3) = ID_current_p
    !             cavity%new_triangles%boundary_edges(j)%adjacent_triangle_ID = neighbor_2
    
    !         end if
    
    !         if (is_in_circle(neighbor_3, ID_current_p).EQV. .FALSE.) then
    
    !             cavity%new_triangles%num = cavity%new_triangles%num + 1
    !             j = cavity%new_triangles%num
    
    !             ! Face de neighbor_3 qui touche current_ID_t
    !             select case (mod(arrete_3, 3))
    !             case (0)
    !                 ID_p0 = mesh%triangles%vertex_ID(neighbor_3, 1)
    !                 ID_p1 = mesh%triangles%vertex_ID(neighbor_3, 2)
    !             case (1)
    !                 ID_p0 = mesh%triangles%vertex_ID(neighbor_3, 0)
    !                 ID_p1 = mesh%triangles%vertex_ID(neighbor_3, 2)
    !             case (2)
    !                 ID_p0 = mesh%triangles%vertex_ID(neighbor_3, 0)
    !                 ID_p1 = mesh%triangles%vertex_ID(neighbor_3, 1)
    !             end select
    
    !             cavity%new_triangles%boundary_edges(j)%triangle_vertices(0) = cavity%deleted_vertices%old_triangle_ID(i)
    !             cavity%new_triangles%boundary_edges(j)%triangle_vertices(1) = ID_p0
    !             cavity%new_triangles%boundary_edges(j)%triangle_vertices(2) = ID_p1
    !             cavity%new_triangles%boundary_edges(j)%triangle_vertices(3) = ID_current_p
    !             cavity%new_triangles%boundary_edges(j)%adjacent_triangle_ID = neighbor_3
    
    !         end if
    
    !     end do 
    
    ! end subroutine recup_ID
    
    ! subroutine new_tri(ID_current_p)
    !     integer, intent(in) :: ID_current_p
    !     integer :: i, ID_p1, ID_p2, ID_p3, ID_t1, ID_t_prec
    !     type(point_2D_t) :: p1, p2, p3
    !     real(pr), dimension(2) :: u, v
    
    !     call recup_ID(ID_current_p)
    
    !     do i = 1, cavity%new_triangles%num
    !         ID_p1 = cavity%new_triangles%boundary_edges(i)%triangle_vertices(1)
    !         ID_p2 = cavity%new_triangles%boundary_edges(i)%triangle_vertices(2)
    !         ID_p3 = cavity%new_triangles%boundary_edges(i)%triangle_vertices(3)
    
    !         ID_t1 = cavity%new_triangles%boundary_edges(i)%triangle_vertices(0)
    
    !         if (i /= 1) then
    !             ID_t_prec = cavity%new_triangles%boundary_edges(i-1)%triangle_vertices(0)
    !             if (ID_t1 == ID_t_prec) then
    !                 mesh%triangles%num = mesh%triangles%num + 1
    !                 ID_t1 = mesh%triangles%num
    !                 cavity%new_triangles%boundary_edges(i)%triangle_vertices(0) = ID_t1
    !             end if
    !         end if
    
    !         if (ID_p1 == 0 .or. ID_p2 == 0 .or. ID_p3 == 0) then
    !             !Ghost
    !         else
    !             p1 = mesh%vertices%vertex(ID_p1)
    !             p2 = mesh%vertices%vertex(ID_p2)
    !             p3 = mesh%vertices%vertex(ID_p3)
    
    !             u = p2%coord - p1%coord
    !             v = p3%coord - p1%coord
    
    !             if (det_2V(u, v) > 0.0_pr) then
    !                 mesh%triangles%vertex_ID(ID_t1, 0) = ID_p1
    !                 mesh%triangles%vertex_ID(ID_t1, 1) = ID_p2
    !                 mesh%triangles%vertex_ID(ID_t1, 2) = ID_p3
    !             else
    !                 mesh%triangles%vertex_ID(ID_t1, 0) = ID_p1
    !                 mesh%triangles%vertex_ID(ID_t1, 1) = ID_p3
    !                 mesh%triangles%vertex_ID(ID_t1, 2) = ID_p2
    !             end if
    !         end if
    !     end do
    ! end subroutine new_tri
    
end module delaunay_ball_mod
