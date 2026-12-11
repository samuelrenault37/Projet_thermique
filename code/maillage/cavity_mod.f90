module cavity_mod
    
    use precision_mod
    use donnees_mod
    use function_mod
    
    implicit none
    
    contains

    recursive function cavity_function(current_ID_t, ID_new_p) result(ID_t_to_delete)
        integer, intent(in)  :: current_ID_t, ID_new_p
        integer              :: ID_t_to_delete, neighbor_1, neighbor_2, neighbor_3
        
        neighbor_1 = mesh%triangles%neighbor_ID(current_ID_t, 0)/3
        neighbor_2 = mesh%triangles%neighbor_ID(current_ID_t, 1)/3
        neighbor_3 = mesh%triangles%neighbor_ID(current_ID_t, 2)/3
        
        if (is_in_circle(neighbor_1,ID_new_p)) then
            cavity%deleted_vertices%num = cavity%deleted_vertices%num + 1
            cavity%deleted_vertices%old_triangle_ID(cavity%deleted_vertices%num) = neighbor_1
            ID_t_to_delete = cavity_function(neighbor_1, ID_new_p)
        end if 
            
        if (is_in_circle(neighbor_2,ID_new_p)) then
            cavity%deleted_vertices%num = cavity%deleted_vertices%num + 1
            cavity%deleted_vertices%old_triangle_ID(cavity%deleted_vertices%num) = neighbor_2
            ID_t_to_delete = cavity_function(neighbor_2, ID_new_p)
        end if

        if (is_in_circle(neighbor_3,ID_new_p)) then
            cavity%deleted_vertices%num = cavity%deleted_vertices%num + 1
            cavity%deleted_vertices%old_triangle_ID(cavity%deleted_vertices%num) = neighbor_3
            ID_t_to_delete = cavity_function(neighbor_2, ID_new_p)
        end if 
        
    end function cavity_function


end module cavity_mod
