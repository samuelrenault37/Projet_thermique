program main
    
    use init_mod
    use precision_mod
    use donnees_mod
    use walk_mod
    use cavity_mod
    use delaunay_ball_mod
    use post_treatment_mod
    
    implicit none
    integer ::ID_t_starting_cavity, ID_t_starting_walk, ID_new_p
    
    cavity%new_triangles%allocated_num = 0
    cavity%deleted%allocated_num = 0

    call init_mesh()
    
    call firsts_triangles()
    
    ! on part du premier et seul triangle normal (d'indice 1 par construction) pour faire la marche

    ID_t_starting_walk = 1

    do ID_new_p = 4,nb_vertices
        ID_t_starting_cavity = walk(ID_t_starting_walk, 0, ID_new_p)
        
        call reset_and_fill_cavity(ID_t_starting_cavity, ID_new_p)
        
        ID_t_starting_walk = union_delaunay_ball()

    end do
    
    call create_vtk_delaunay("../post_traitement/delaunay_mesh.vtk")

    call get_V_mesh_from_D_mesh();

    call create_vtk_voronoi("../post_traitement/voronoi_mesh.vtk")

    ! print *, V_mesh%triangle_in_cell
    
    ! print *, mesh%triangles%num
    
    ! print *, "éléments associé au point p1 de Voronoï :"
    ! print *, "coord du sommet : ", V_mesh%vertex_coord(1, :)
    ! print *, "génrateurs de ce point : ", V_mesh%vertex_forming_points(1, :)
    ! print *, "sommets voisins :", V_mesh%neighbouring_vertices(1, :)
    ! print *, ""
    ! print *, "éléments associé au point p2 de Voronoï :"
    ! print *, "coord du sommet : ", V_mesh%vertex_coord(2, :)
    ! print *, "génrateurs de ce point : ", V_mesh%vertex_forming_points(2, :)
    ! print *, "sommets voisins :", V_mesh%neighbouring_vertices(2, :)
    ! print *, ""
    ! print *, "éléments associé au point p3 de Voronoï :"
    ! print *, "coord du sommet : ", V_mesh%vertex_coord(3, :)
    ! print *, "génrateurs de ce point : ", V_mesh%vertex_forming_points(3, :)
    ! print *, "sommets voisins :", V_mesh%neighbouring_vertices(3, :)
    ! print *, ""
    ! print *, "éléments associé au point p4 de Voronoï :"
    ! print *, "coord du sommet : ", V_mesh%vertex_coord(4, :)
    ! print *, "génrateurs de ce point : ", V_mesh%vertex_forming_points(4, :)
    ! print *, "sommets voisins :", V_mesh%neighbouring_vertices(4, :)
    ! print *, ""
    ! print *, "éléments associé au point p5 de Voronoï :"
    ! print *, "coord du sommet : ", V_mesh%vertex_coord(5, :)
    ! print *, "génrateurs de ce point : ", V_mesh%vertex_forming_points(5, :)
    ! print *, "sommets voisins :", V_mesh%neighbouring_vertices(5, :)
    ! print *, ""
    ! print *, "éléments associé au point p6 de Voronoï :"
    ! print *, "coord du sommet : ", V_mesh%vertex_coord(6, :)
    ! print *, "génrateurs de ce point : ", V_mesh%vertex_forming_points(6, :)
    ! print *, "sommets voisins :", V_mesh%neighbouring_vertices(6, :)
 



    ! test du tout
    
    ! print *, "élements du 1er triangle (normal)"
    ! print *, "ID des sommets : ", mesh%triangles%vertex_ID(1,:)
    ! print *, "voisins et face concerné (obtenable par div eucli) : ", mesh%triangles%neighbor_ID(1,:)
    ! print *, "sub_determinant utiles pout is_in_circle : ", mesh%triangles%sub_determinant(1,:)
    ! print *, ""
    ! print *, "élements du 2eme triangle"
    ! print *, "ID des sommets : ", mesh%triangles%vertex_ID(2,:)
    ! print *, "voisins et face concerné (obtenable par div eucli) : ", mesh%triangles%neighbor_ID(2,:)
    ! print *, "sub_determinant utiles pout is_in_circle : ", mesh%triangles%sub_determinant(2,:)
    ! print *, ""
    ! print *, "élements du 3eme triangle"
    ! print *, "ID des sommets : ", mesh%triangles%vertex_ID(3,:)
    ! print *, "voisins et face concerné (obtenable par div eucli) : ", mesh%triangles%neighbor_ID(3,:)
    ! print *, "sub_determinant utiles pout is_in_circle : ", mesh%triangles%sub_determinant(3,:)
    ! print *, ""
    ! print *, "élements du 4eme triangle "
    ! print *, "ID des sommets : ", mesh%triangles%vertex_ID(4,:)
    ! print *, "voisins et face concerné (obtenable par div eucli) : ", mesh%triangles%neighbor_ID(4,:)
    ! print *, "sub_determinant utiles pout is_in_circle : ", mesh%triangles%sub_determinant(4,:)
    ! print *, ""
    ! print *, "élements du 5eme triangle "
    ! print *, "ID des sommets : ", mesh%triangles%vertex_ID(5,:)
    ! print *, "voisins et face concerné (obtenable par div eucli) : ", mesh%triangles%neighbor_ID(5,:)
    ! print *, "sub_determinant utiles pout is_in_circle : ", mesh%triangles%sub_determinant(5,:)
    ! print *, ""
    ! print *, "élements du 6eme triangle "
    ! print *, "ID des sommets : ", mesh%triangles%vertex_ID(6,:)
    ! print *, "voisins et face concerné (obtenable par div eucli) : ", mesh%triangles%neighbor_ID(6,:)
    ! print *, "sub_determinant utiles pout is_in_circle : ", mesh%triangles%sub_determinant(6,:)
    
    ! print *, "nombres de points: ", mesh%vertices%num
    ! print *, "nombre de triangles (actuellement dans le maillage): ", mesh%triangles%num
    ! print *, "infos des 4 premiers sommets (coord et index_cavity)", mesh%vertices%vertex(1:4)
    
    
    
    
    ! test walk
    
    ! print *, walk(1, 0, 4)
    ! print *, walk(1, 1, 4)
    ! print *, walk(1, 2, 4)
    ! print *, walk(1, 0, 5)
    ! print *, walk(1, 1, 5)
    ! print *, walk(1, 2, 5)
    ! print *, walk(1, 0, 6)
    ! print *, walk(1, 1, 6)
    ! print *, walk(1, 2, 6)
    
    
    
    
    ! test is_in_circle
    
    ! print *, is_in_circle(1, 6)
    ! print *, is_in_circle(1, 7)
    ! print *, is_in_circle(1, 5)
    ! print *, is_in_circle(1, 8) ! precision pas dingue (les points rigoureusement où presque sur le cercle sont toujours exclu alors qu'on voudrait pas)
    ! print *, is_in_circle(1, 9)
    ! print *, is_in_circle(2, 5)
    ! print *, is_in_circle(2, 4)
    ! print *, is_in_circle(2, 7)
    
    
    ! call reset_and_fill_cavity(3, 7)
    
    ! ! test cavity
    
    ! print *, cavity%deleted%old_triangle_ID
    ! print *, cavity%deleted%num
    ! print *, cavity%deleted%allocated_num
    
    ! print *, ""
    ! print *, cavity%new_triangles%boundary_edges(1)%triangle_vertices
    ! print *, cavity%new_triangles%boundary_edges(1)%adjacent_triangle_ID
    ! print *, ""
    ! print *, cavity%new_triangles%boundary_edges(2)%triangle_vertices
    ! print *, cavity%new_triangles%boundary_edges(2)%adjacent_triangle_ID
    ! print *, ""
    ! print *, cavity%new_triangles%boundary_edges(3)%triangle_vertices
    ! print *, cavity%new_triangles%boundary_edges(3)%adjacent_triangle_ID
    ! print *, ""
    ! print *, cavity%new_triangles%boundary_edges(4)%triangle_vertices
    ! print *, cavity%new_triangles%boundary_edges(4)%adjacent_triangle_ID
    ! print *, ""
    ! print *, cavity%new_triangles%num
    ! print *, cavity%new_triangles%allocated_num
    
    ! print *, ""
    ! print *, cavity%adjacency_map
    
    call clear_mesh()

    call clear_cavity()

    call clear_V_mesh()
    
end program main
