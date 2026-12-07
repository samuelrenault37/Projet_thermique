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
    
    function check_circom(ID_t, ID_current_p) result(bool)
        integer, intent(in)              :: ID_t, ID_current_p 
        logical                          :: bool
        type(point_2D_t)                 :: current_p, p0, p1, p2, p_c
        integer                          ::ID_p0, ID_p1, ID_p2
        real(pr),dimension(2)            ::u,v
        
        current_p = mesh%vertices%vertex(ID_current_p)
        ID_p0 = mesh%triangles%vertex_ID(ID_t, 0)
        ID_p1 = mesh%triangles%vertex_ID(ID_t, 1)
        ID_p2 = mesh%triangles%vertex_ID(ID_t, 2)
        
        p0 = mesh%vertices%vertex(ID_p0)
        p1 = mesh%vertices%vertex(ID_p1)
        p2 = mesh%vertices%vertex(ID_p2)
        
        ! Calcul du centre du cercle circonscrit. Non là c'est le barycentre
        p_c%coord(1)=(p0%coord(1)+p1%coord(1)+p2%coord(1))*1._pr/3
        p_c%coord(2)=(p0%coord(2)+p1%coord(2)+p2%coord(2))*1._pr/3
        
        !Calcul de u et v
        u(1)=current_p%coord(1)-p_c%coord(1)
        u(2)=current_p%coord(2)-p_c%coord(2) 
        
        v(1)=p0%coord(1)-p_c%coord(1)
        v(2)=p0%coord(2)-p_c%coord(2) 
        
        if (norm_Vs2(u)-norm_Vs2(v)<= 1d-16) then
            bool=.true.       !P appartient au cercle circonscrit
        else 
            bool=.false.      !P n'appartient pas au cercle circonsrit
        end if 
    end function check_circom
    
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
    
end module function_mod
