module cavity_mod
    
    use precision_mod
    use donnees_mod
    use function_mod
    
    implicit none
    
    contains
    
    subroutine insert_new_t_in_cavity(adjacent_triangle_ID, edge_ID, ID_new_p)
        integer, intent(in) :: adjacent_triangle_ID, edge_ID, ID_new_p
        integer :: num, allocated_num, ID_p1, ID_p2
        type(cavityBoundaryEdge_t), dimension(:), allocatable :: tmp
        integer, dimension(:), allocatable :: tmp_adjacency
        
        allocated_num = cavity%new_triangles%allocated_num
        cavity%new_triangles%num =  cavity%new_triangles%num + 1
        num = cavity%new_triangles%num
        
        if (num > allocated_num) then
            if (allocated_num == 0)then
                allocate(cavity%new_triangles%boundary_edges(1))
                cavity%new_triangles%allocated_num = 1
                allocate(cavity%adjacency_map(1))
            else
                allocate(tmp(2 * allocated_num))
                tmp(1:allocated_num) = cavity%new_triangles%boundary_edges  ! copie de l'ancien contenu
                call move_alloc(from=tmp, to=cavity%new_triangles%boundary_edges)   ! boundary_edges prend l'allocation de tmp, tmp est désalloué
                cavity%new_triangles%allocated_num = 2 * allocated_num
                
                allocate(tmp_adjacency(2 * allocated_num))
                tmp_adjacency(1:allocated_num) = cavity%adjacency_map
                call move_alloc(from=tmp_adjacency, to=cavity%adjacency_map)
            end if
        end if
        
        ID_p1 = mesh%triangles%vertex_ID(adjacent_triangle_ID, modulo(edge_ID-1,3))
        ID_p2 = mesh%triangles%vertex_ID(adjacent_triangle_ID, modulo(edge_ID-2,3))
        
        if (ID_p1 == 0) then
            cavity%new_triangles%boundary_edges(num)%triangle_vertices(0) = ID_p2
            cavity%new_triangles%boundary_edges(num)%triangle_vertices(1) = ID_new_p
            cavity%new_triangles%boundary_edges(num)%triangle_vertices(2) = ID_p1
            
            cavity%new_triangles%boundary_edges(num)%is_swip = .TRUE.
            
            cavity%adjacency_map(num) = 3*(num) + 0
        else
            cavity%new_triangles%boundary_edges(num)%triangle_vertices(0) = ID_new_p
            cavity%new_triangles%boundary_edges(num)%triangle_vertices(1) = ID_p1
            cavity%new_triangles%boundary_edges(num)%triangle_vertices(2) = ID_p2
            
            cavity%new_triangles%boundary_edges(num)%is_swip = .FALSE.
            
            cavity%adjacency_map(num) = 3*(num) + 2
        end if
        
        cavity%new_triangles%boundary_edges(num)%adjacent_triangle_ID = adjacent_triangle_ID*3 + edge_ID
        mesh%vertices%vertex(ID_p1)%index_cavity = num
        
    end subroutine insert_new_t_in_cavity
    
    
    subroutine insert_deleted_t_in_cavity(ID_t)
        integer, intent(in) :: ID_t
        integer :: num, allocated_num
        integer, dimension(:), allocatable :: tmp
        
        allocated_num = cavity%deleted%allocated_num
        cavity%deleted%num = cavity%deleted%num + 1
        num = cavity%deleted%num
        
        if (num > allocated_num) then
            if (allocated_num == 0)then
                allocate(cavity%deleted%old_triangle_ID(1))
                cavity%deleted%allocated_num = 1
            else
                allocate(tmp(2 * allocated_num))
                tmp(1:allocated_num) = cavity%deleted%old_triangle_ID  ! copie de l'ancien contenu
                call move_alloc(from=tmp, to=cavity%deleted%old_triangle_ID)   ! boundary_edges prend l'allocation de tmp, tmp est désalloué
                cavity%deleted%allocated_num = 2 * allocated_num
            end if
        end if
        
        cavity%deleted%old_triangle_ID(num) = ID_t
        mesh%triangles%vertex_ID(ID_t, 0) = 0
        
    end subroutine insert_deleted_t_in_cavity
    
    ! on fait l'hypothèse qu'il n'éxiste pas de cavité de trois triangles qui sont voisin entre eux
    recursive subroutine fill_cavity(current_ID_t, ID_new_p, from_edge)
    integer, intent(in)  :: current_ID_t, ID_new_p, from_edge
    integer              :: neighbor_1, neighbor_2, neighbor_0
    
    if (from_edge == -1) then
        neighbor_0 = mesh%triangles%neighbor_ID(current_ID_t, 0)
        neighbor_1 = mesh%triangles%neighbor_ID(current_ID_t, 1)
        neighbor_2 = mesh%triangles%neighbor_ID(current_ID_t, 2)
        
        if (is_in_circle(neighbor_0/3,ID_new_p)) then
            call insert_deleted_t_in_cavity(neighbor_0/3)
            call fill_cavity(neighbor_0/3, ID_new_p, modulo(neighbor_0,3))
        else
            call insert_new_t_in_cavity(neighbor_0/3, modulo(neighbor_0,3), ID_new_p)
        end if
        
        if (is_in_circle(neighbor_1/3,ID_new_p)) then
            call insert_deleted_t_in_cavity(neighbor_1/3)
            call fill_cavity(neighbor_1/3, ID_new_p, modulo(neighbor_1,3))
        else
            call insert_new_t_in_cavity(neighbor_1/3, modulo(neighbor_1,3), ID_new_p)
        end if 
        
        if (is_in_circle(neighbor_2/3,ID_new_p)) then
            call insert_deleted_t_in_cavity(neighbor_2/3)
            call fill_cavity(neighbor_2/3, ID_new_p, modulo(neighbor_2,3))
        else
            call insert_new_t_in_cavity(neighbor_2/3, modulo(neighbor_2,3), ID_new_p)
        end if
        
    else
        
        neighbor_1 = mesh%triangles%neighbor_ID(current_ID_t, modulo(from_edge+1, 3))
        neighbor_2 = mesh%triangles%neighbor_ID(current_ID_t, modulo(from_edge+2, 3))
        
        if (mesh%triangles%vertex_ID(neighbor_1/3, 0) /= 0) then
            if (is_in_circle(neighbor_1/3,ID_new_p)) then
                call insert_deleted_t_in_cavity(neighbor_1/3)
                call fill_cavity(neighbor_1/3, ID_new_p, modulo(neighbor_1,3))
            else
                call insert_new_t_in_cavity(neighbor_1/3, modulo(neighbor_1,3), ID_new_p)
            end if
        end if
        
        if (mesh%triangles%vertex_ID(neighbor_2/3, 0) /= 0) then
            if (is_in_circle(neighbor_2/3,ID_new_p)) then
                call insert_deleted_t_in_cavity(neighbor_2/3)
                call fill_cavity(neighbor_2/3, ID_new_p, modulo(neighbor_2,3))
            else
                call insert_new_t_in_cavity(neighbor_2/3, modulo(neighbor_2,3), ID_new_p)
            end if
        end if
    end if
    
end subroutine fill_cavity


subroutine reset_and_fill_cavity(ID_t, ID_new_p)
    integer, intent(in) :: ID_t, ID_new_p
    
    cavity%deleted%num = 0
    ! cavity%deleted%allocated_num = 0
    
    cavity%new_triangles%num = 0
    ! cavity%new_triangles%allocated_num = 0 ! attention ça fait pleins d'opérations inutiles
    
    call insert_deleted_t_in_cavity(ID_t)
    
    call fill_cavity(ID_t, ID_new_p, -1)
    
end subroutine reset_and_fill_cavity

end module cavity_mod
