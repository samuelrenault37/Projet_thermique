module delaunay_ball_mod

    use precision_mod
    use donnees_mod
    use function_mod

    contains

    subroutine recup_ID(ID_current_p)
        integer,intent(in)::ID_current_p
        integer ::current_ID_t, ID_p0, ID_p1, neighbor_1, neighbor_2, neighbor_3, arrete_1, arrete_2, arrete_3, i, j

        do i=1,cavity%deleted_vertices%num

            current_ID_t=cavity%deleted_vertices%old_triangle_ID(i)
            neighbor_1 = mesh%triangles%neighbor_ID(current_ID_t, 0)/3
            neighbor_2 = mesh%triangles%neighbor_ID(current_ID_t, 1)/3
            neighbor_3 = mesh%triangles%neighbor_ID(current_ID_t, 2)/3
            
            if (is_in_circle(neighbor_1, ID_current_p).EQV. .FALSE.) then

                !Pour savoir si le triangle a 1 ou 2 arrète commune avec le non-cavity
                if (is_in_circle(neighbor_2, ID_current_p).EQV. .FALSE. .OR. is_in_circle(neighbor_3, ID_current_p).EQV. .FALSE.) then 
                    j=2*i-1
                else 
                    j=i
                end if 

                arrete_1 = mesh%triangles%neighbor_ID(current_ID_t, 0)
                ID_p0 = mesh%triangles%vertex_ID(neighbor_1,1)
                ID_p1 = mesh%triangles%vertex_ID(neighbor_1,2)
                
                cavity%new_triangles%boundary_edges(j)%triangle_vertices(0) = cavity%deleted_vertices%old_triangle_ID(i)
                cavity%new_triangles%boundary_edges(j)%triangle_vertices(1) = ID_p0
                cavity%new_triangles%boundary_edges(j)%triangle_vertices(2) = ID_p1
                cavity%new_triangles%boundary_edges(j)%triangle_vertices(3) = ID_current_p
                cavity%new_triangles%boundary_edges(j)%adjacent_tirangle_ID = neighbor_1
                cavity%new_triangles%num = cavity%new_triangles%num + 1

            end if
            
            if (is_in_circle(neighbor_2, ID_current_p).EQV. .FALSE.) then

                !Pour savoir si le triangle a 1 ou 2 arrète commune avec le non-cavity
                if (is_in_circle(neighbor_1, ID_current_p).EQV. .FALSE.) then 
                    j=2*i
                else if (is_in_circle(neighbor_3, ID_current_p).EQV. .FALSE.) then 
                    j=2*i-1
                else 
                    j=i
                end if 

                arrete_2 = mesh%triangles%neighbor_ID(current_ID_t, 1)
                ID_p0 = mesh%triangles%vertex_ID(neighbor_1,0)
                ID_p1 = mesh%triangles%vertex_ID(neighbor_1,2)
                
                cavity%new_triangles%boundary_edges(j)%triangle_vertices(0) = cavity%deleted_vertices%old_triangle_ID(i)
                cavity%new_triangles%boundary_edges(j)%triangle_vertices(1) = ID_p0
                cavity%new_triangles%boundary_edges(j)%triangle_vertices(2) = ID_p1
                cavity%new_triangles%boundary_edges(j)%triangle_vertices(3) = ID_current_p
                cavity%new_triangles%boundary_edges(j)%adjacent_tirangle_ID = neighbor_2
                cavity%new_triangles%num = cavity%new_triangles%num + 1

            end if

            if (is_in_circle(neighbor_3, ID_current_p).EQV. .FALSE.) then

                !Pour savoir si le triangle a 1 ou 2 arrète commune avec le non-cavity
                if (is_in_circle(neighbor_1, ID_current_p).EQV. .FALSE. .OR. is_in_circle(neighbor_2, ID_current_p).EQV. .FALSE.) then 
                    j=2*i
                else
                    j=i
                end if 

                arrete_3 = mesh%triangles%neighbor_ID(current_ID_t, 1)
                ID_p0 = mesh%triangles%vertex_ID(neighbor_1,0)
                ID_p1 = mesh%triangles%vertex_ID(neighbor_1,1)
                
                cavity%new_triangles%boundary_edges(j)%triangle_vertices(0) = cavity%deleted_vertices%old_triangle_ID(i)
                cavity%new_triangles%boundary_edges(j)%triangle_vertices(1) = ID_p0
                cavity%new_triangles%boundary_edges(j)%triangle_vertices(2) = ID_p1
                cavity%new_triangles%boundary_edges(j)%triangle_vertices(3) = ID_current_p
                cavity%new_triangles%boundary_edges(j)%adjacent_tirangle_ID = neighbor_3
                cavity%new_triangles%num = cavity%new_triangles%num + 1

            end if

        end do 

    end subroutine recup_ID

    subroutine new_tri(ID_current_p)
        integer, intent(in) ::ID_current_p
        integer          :: i, ID_p1, ID_p2, ID_p3, ID_t1
        type(point_2D_t) :: p1, p2, p3
        real(pr), dimension(2) :: u, v

        call recup_ID(ID_current_p)

        do i = 1, cavity%new_triangles%num
            ID_p1 = cavity%new_triangles%boundary_edges(i)%triangle_vertices(1)
            ID_p2 = cavity%new_triangles%boundary_edges(i)%triangle_vertices(2)
            ID_p3 = cavity%new_triangles%boundary_edges(i)%triangle_vertices(3)

            p1 = mesh%vertices%vertex(ID_p1)
            p2 = mesh%vertices%vertex(ID_p2)
            p3 = mesh%vertices%vertex(ID_p3)

            u = p2%coord - p1%coord
            v = p3%coord - p1%coord

            ID_t1 = cavity%new_triangles%boundary_edges(i)%triangle_vertices(0)

            ! Check si on ecrase ou crée une nouvel ligne
            if (i/=1) then 

                ID_t_prec = cavity%new_triangles%boundary_edges(i-1)%triangle_vertices(0)

                if (ID_t1 == ID_t_prec) then 

                    mesh%triangles%num = mesh%triangles%num +1
                    ID_t1 = mesh%triangles%num
                    cavity%new_triangles%boundary_edges(i)%triangle_vertices(0) = ID_t1

                end if 

            end if 

            if (det_2V(u,v) > 0) then 

                !sens u & les points sont triés dans le sens trigo
                mesh%triangles%vertex_ID(ID_t1, 0) = ID_p1
                mesh%triangles%vertex_ID(ID_t1, 1) = ID_p2
                mesh%triangles%vertex_ID(ID_t1, 2) = ID_p3

            else 

                !sens v & les points sont triés dans le sens trigo
                mesh%triangles%vertex_ID(ID_t1, 0) = ID_p1
                mesh%triangles%vertex_ID(ID_t1, 1) = ID_p3
                mesh%triangles%vertex_ID(ID_t1, 2) = ID_p2
            end if 
            
        end do 

    end subroutine new_tri

end module delaunay_ball_mod
