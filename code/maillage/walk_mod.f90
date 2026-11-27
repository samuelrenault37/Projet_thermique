module walk_mod

    use precision_mod
    use donnees_mod
    use function_mod

    implicit none
    
contains

function walk(current_ID_t, new_p) result(new_ID_t)
    integer, intent(in) :: current_ID_t, new_ID_t
    type(point_2D_t), intent(in) :: new_p

    do while()
        if stop 
    end do
    
end function walk
    
end module walk_mod