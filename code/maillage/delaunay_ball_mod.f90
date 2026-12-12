module delaunay_ball_mod

    use precision_mod
    use donnees_mod
    use function_mod

    contains

    subroutine new_tri(ID_current_p)
        integer,intent(in)::ID_current_p
        integer ::current_ID_t, ID_p0, ID_p1, neighbor_1, neighbor_2, neighbor_3, arrete_1, arrete_2, arrete_3, i, j

        do i=1,cavity%deleted_vertices%num

            current_ID_t=cavity%deleted_vertices%old_triangle_ID(i)
            neighbor_1 = mesh%triangles%neighbor_ID(current_ID_t, 0)/3
            neighbor_2 = mesh%triangles%neighbor_ID(current_ID_t, 1)/3
            neighbor_3 = mesh%triangles%neighbor_ID(current_ID_t, 2)/3
            
            if (is_in_circle(neighbor_1, ID_current_p).EQV. .FALSE.) then

                if (is_in_circle(neighbor_2, ID_current_p).EQV. .FALSE. .OR. is_in_circle(neighbor_3, ID_current_p).EQV. .FALSE.) then 
                    j=2*i-1
                else 
                    j=i
                end if 

                arrete_1 = mesh%triangles%neighbor_ID(current_ID_t, 0)
                ID_p0 = mesh%triangles%vertex_ID(neighbor_1,1)
                ID_p1 = mesh%triangles%vertex_ID(neighbor_1,2)
                ! PB de ecrasé en i
                cavity%new_triangles%boundary_edges(j)%triangle_vertices(1) = ID_p0
                cavity%new_triangles%boundary_edges(j)%triangle_vertices(2) = ID_p1
                cavity%new_triangles%boundary_edges(j)%triangle_vertices(3) = ID_current_p
                cavity%new_triangles%boundary_edges(j)%adjacent_tirangle_ID = neighbor_1

            end if
            
            if (is_in_circle(neighbor_2, ID_current_p).EQV. .FALSE.) then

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
                ! PB de ecrasé en i
                cavity%new_triangles%boundary_edges(j)%triangle_vertices(1) = ID_p0
                cavity%new_triangles%boundary_edges(j)%triangle_vertices(2) = ID_p1
                cavity%new_triangles%boundary_edges(j)%triangle_vertices(3) = ID_current_p
                cavity%new_triangles%boundary_edges(j)%adjacent_tirangle_ID = neighbor_2

            end if

            if (is_in_circle(neighbor_3, ID_current_p).EQV. .FALSE.) then

                if (is_in_circle(neighbor_1, ID_current_p).EQV. .FALSE. .OR. is_in_circle(neighbor_2, ID_current_p).EQV. .FALSE.) then 
                    j=2*i
                else
                    j=i
                end if 

                arrete_3 = mesh%triangles%neighbor_ID(current_ID_t, 1)
                ID_p0 = mesh%triangles%vertex_ID(neighbor_1,0)
                ID_p1 = mesh%triangles%vertex_ID(neighbor_1,1)
                ! PB de ecrasé en i
                cavity%new_triangles%boundary_edges(j)%triangle_vertices(1) = ID_p0
                cavity%new_triangles%boundary_edges(j)%triangle_vertices(2) = ID_p1
                cavity%new_triangles%boundary_edges(j)%triangle_vertices(3) = ID_current_p
                cavity%new_triangles%boundary_edges(j)%adjacent_tirangle_ID = neighbor_3

            end if

        end do 

    end subroutine new_tri

end module delaunay_ball_mod
