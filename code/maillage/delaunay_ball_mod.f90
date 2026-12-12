module delaunay_ball_mod

    use precision_mod
    use donnees_mod
    use function_mod

    contains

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
