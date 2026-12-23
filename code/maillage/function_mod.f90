module function_mod
    
    use precision_mod
    use donnees_mod
    
    implicit none
    
    
    contains
    
    ! calcul le determinant formé par les vecteurs u et v
    function det_2V(u,v) result(det)
        real(pr), dimension(2), intent(in) :: u, v
        real(pr) :: det
        
        det = u(1)*v(2) - v(1)*u(2)
        
    end function det_2V
    
    ! calcul la norme d'un vecteur de taille 2
    function norm_Vs2(u) result(norm)
        real(pr), dimension(2), intent(in) :: u
        real(pr) :: norm
        norm = SQRT(u(1)**2 + u(2)**2)
    end function norm_Vs2
    
    function is_oriented(ID_t, ID_arete, ID_current_p) result(result)
        integer, intent(in) :: ID_t, ID_arete, ID_current_p
        integer :: ID_p1, ID_p2
        type(point_2D_t) :: current_p, p1, p2
        real(pr), dimension(2) :: u, v
        logical :: result
        
        current_p = mesh%vertices%vertex(ID_current_p)
        
        ID_p1 = mesh%triangles%vertex_ID(ID_t, modulo(ID_arete+1,3))
        ID_p2 = mesh%triangles%vertex_ID(ID_t, modulo(ID_arete+2,3))
        
        p1 = mesh%vertices%vertex(ID_p1)
        p2 = mesh%vertices%vertex(ID_p2)
        
        u = current_p%coord - p1%coord
        v = p2%coord - p1%coord
        
        result = det_2V(u,v) > 0 ! le stricte permet d'être sûr que walk fini (pas de boucle inf si un point est rigoureusement sur une arrete)
        
    end function is_oriented
    
    ! renvoie les sous-determinants associé au triangle d'indentifiant ID_t (dans l'ordre attendu) : ce sera utile plus tard pour is_in_circle()
    function sub_det(ID_t) result(sub_dets)
        integer, intent(in) :: ID_t
        real(pr), dimension(3) :: sub_dets
        real(pr), dimension(2) :: u, v
        integer :: ID_p0, ID_p1, ID_p2
        type(point_2D_t) :: p0, p1, p2
        real(pr) :: sd0, sd1, sd2
        
        ! on recupère les vrais index associé aux points du triangle (pris dans l'ordre associé au triangle)
        ID_p0 = mesh%triangles%vertex_ID(ID_t, 0)
        ID_p1 = mesh%triangles%vertex_ID(ID_t, 1)
        ID_p2 = mesh%triangles%vertex_ID(ID_t, 2)
        
        ! on recupère les points associés à ces indices
        p0 = mesh%vertices%vertex(ID_p0)
        p1 = mesh%vertices%vertex(ID_p1)
        p2 = mesh%vertices%vertex(ID_p2)
        
        
        ! on construit les vecteurs associé au determinant à calculer
        u(1) = p1%coord(2) - p0%coord(2)
        u(2) = p2%coord(2) - p0%coord(2)
        v(1) = norm_Vs2(p1%coord - p0%coord)**2
        v(2) = norm_Vs2(p2%coord - p0%coord)**2
        ! on calcule le determinant avec la fonction faite pour
        sd0 = det_2V(u,v)
        
        u(1) = p1%coord(1) - p0%coord(1)
        u(2) = p2%coord(1) - p0%coord(1)
        sd1 = det_2V(u,v)
        
        u = p1%coord - p0%coord
        v = p2%coord - p0%coord
        sd2 = det_2V(u,v)
        
        sub_dets = [sd0, sd1, sd2]
        
    end function sub_det
    
    
    function is_in_circle(ID_t, ID_current_p) result(result)
        integer, intent(in)              :: ID_t, ID_current_p 
        logical                          :: result
        type(point_2D_t)                 :: current_p, p0, p1, p2
        integer                          :: ID_p0, ID_p1, ID_p2
        real(pr),dimension(0:2)          :: sub_det
        real(pr)                         :: significant_value
        
        if (mesh%triangles%vertex_ID(ID_t, 2) == 0)  then
            
            result = .NOT.is_oriented(ID_t, 2, ID_current_p)
            
        else
            
            ID_p0 = mesh%triangles%vertex_ID(ID_t, 0)
            ID_p1 = mesh%triangles%vertex_ID(ID_t, 1)
            ID_p2 = mesh%triangles%vertex_ID(ID_t, 2)
            
            current_p = mesh%vertices%vertex(ID_current_p)
            p0 = mesh%vertices%vertex(ID_p0)
            p1 = mesh%vertices%vertex(ID_p1)
            p2 = mesh%vertices%vertex(ID_p2)
            
            sub_det = mesh%triangles%sub_determinant(ID_t, :)
            
            significant_value = (current_p%coord(1) - p0%coord(1)) * sub_det(0) - (current_p%coord(2) - p0%coord(2)) * sub_det(1) + norm_Vs2(current_p%coord - p0%coord)**2 * sub_det(2)
            
            result = 0 >= significant_value
            
        end if
    end function is_in_circle
    
    function center_triangle(ID_t) result(res)
        integer, intent(in)    ::ID_t
        integer                ::ID_p0, ID_p1, ID_p2
        real(pr)               ::A, B, C, A_x, A_y, B_x, B_y, C_x, C_y, D
        type(point_2D_t)       ::p0, p1, p2
        real(pr), dimension(2) ::res
        
        ID_p0 = mesh%triangles%vertex_ID(ID_t, 0)
        ID_p1 = mesh%triangles%vertex_ID(ID_t, 1)
        ID_p2 = mesh%triangles%vertex_ID(ID_t, 2)
        
        p0 = mesh%vertices%vertex(ID_p0)
        p1 = mesh%vertices%vertex(ID_p1)
        p2 = mesh%vertices%vertex(ID_p2)
        
        A = p0%coord(1)**2+p0%coord(2)**2
        B = p1%coord(1)**2+p1%coord(2)**2
        C = p2%coord(1)**2+p2%coord(2)**2        
        A_x = p0%coord(1)-p2%coord(1)
        B_x = p1%coord(1)-p0%coord(1)
        C_x = p2%coord(1)-p1%coord(1)
        A_y = p0%coord(2)-p1%coord(2)
        B_y = p1%coord(2)-p2%coord(2)
        C_y = p2%coord(2)-p0%coord(2)
        D = 2 * (p0%coord(1) * B_y + p1%coord(1) * C_y + p2%coord(1) * A_y)
        
        res(1) = (A * B_y + B * C_y + C * A_y)/D
        res(2) = (A * C_x + B * A_x + C * B_x)/D
        
    end function center_triangle
    
    function is_degenerate_triangle(ID_t) result(result)
        integer, intent(in) :: ID_t
        integer ::ID_p0, ID_p1, ID_p2
        type(point_2D_t) ::p0, p1, p2
        real(pr), dimension(2) :: u, v
        logical :: result
        
        result = .FALSE.
        
        ID_p0 = mesh%triangles%vertex_ID(ID_t, 0)
        ID_p1 = mesh%triangles%vertex_ID(ID_t, 1)
        ID_p2 = mesh%triangles%vertex_ID(ID_t, 2)
        
        p0 = mesh%vertices%vertex(ID_p0)
        p1 = mesh%vertices%vertex(ID_p1)
        p2 = mesh%vertices%vertex(ID_p2)
        
        u = p1%coord - p0%coord
        v = p2%coord - p0%coord
        
        ! verification du non alignement
        if (0.5_PR * abs(det_2V(u, v)) < 1d-5) then
            result = .TRUE.
        end if
        
    end function is_degenerate_triangle
    
    ! function is_on_board_triangle(ID_t) result(result)
    !     integer, intent(in) :: ID_t
    !     integer :: i, neighbor_ID
    !     logical :: result
        
    !     result = .FALSE.
        
    !     if (mesh%triangles%vertex_ID(ID_t, 2) == 0)then
    !         result = .TRUE.
    !     end if
    !     do i = 0,2
    !         neighbor_ID = mesh%triangles%neighbor_ID(ID_t, i)/3
    !         if(mesh%triangles%vertex_ID(neighbor_ID, 2) == 0)then
    !             result = .TRUE.
    !         end if
    !     end do
    ! end function is_on_board_triangle
    
end module function_mod
