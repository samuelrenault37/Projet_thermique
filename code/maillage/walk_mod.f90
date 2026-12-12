module walk_mod
    
    use precision_mod
    use donnees_mod
    use function_mod
    
    implicit none
    
    contains
    
    recursive function walk(current_ID_t, first_try, ID_new_p) result(new_ID_t)
        integer, intent(in) :: current_ID_t, first_try, ID_new_p
        integer ::  new_ID_t, next_ID_t, second_try, third_try, next_first_try, info_neighbor
        ! vérifie si on est pas dans une ghost_triangle
        ! (pour que ça fonctionne bien, il ne faut jamais débuter l'appel de walk depuis un ghost_triangle,
        ! ce qui est toujours évitable normalement)
        
        second_try = modulo(first_try+1,3)
        third_try = modulo(first_try+2,3)
        if (mesh%triangles%vertex_ID(current_ID_t, 2) == 0) then
            
            new_ID_t = current_ID_t
            
        else if (is_oriented(current_ID_t, first_try, ID_new_p)) then
            
            info_neighbor = mesh%triangles%neighbor_ID(current_ID_t, first_try)
            next_ID_t = info_neighbor/3
            next_first_try = modulo(modulo(info_neighbor,3)+1, 3)
            new_ID_t = walk(next_ID_t, next_first_try, ID_new_p)
            
        else if (is_oriented(current_ID_t, second_try, ID_new_p)) then
            
            info_neighbor = mesh%triangles%neighbor_ID(current_ID_t, second_try)
            next_ID_t = info_neighbor/3
            next_first_try = modulo(modulo(info_neighbor,3)+1, 3)
            new_ID_t = walk(next_ID_t, next_first_try, ID_new_p)
            
        else if (is_oriented(current_ID_t, third_try, ID_new_p)) then
            
            info_neighbor = mesh%triangles%neighbor_ID(current_ID_t, third_try)
            next_ID_t = info_neighbor/3
            next_first_try = modulo(modulo(info_neighbor,3)+1, 3)
            new_ID_t = walk(next_ID_t, next_first_try, ID_new_p)
            
        else
            
            new_ID_t = current_ID_t
        end if
        
    end function walk

end module walk_mod