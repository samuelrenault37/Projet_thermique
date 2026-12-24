module post_treatment_mod
    
    use precision_mod
    use donnees_mod
    
    implicit none
    
    contains
    
    subroutine create_vtk_delaunay(vtk_file)
        character(len=*), intent(in) :: vtk_file
        integer :: i, real_nb_triangles
        
        open (unit = 1, file = vtk_file)
        
        write(1,'(A)') "# vtk DataFile Version 3.0"
        write(1,'(A)') "Maillage de Delaunay 2D"
        write(1,'(A)') "ASCII"
        write(1,'(A)') "DATASET UNSTRUCTURED_GRID"
        
        
        write(1,'(A)') ""
        write(1,'(A,I0,A)') "POINTS ", nb_vertices, " float"
        do i = 1,nb_vertices
            
            write(1,'(3(ES15.7,1X))') mesh%vertices%vertex(i)%coord(1), mesh%vertices%vertex(i)%coord(2), 0.0
            
        end do
        
        
        
        real_nb_triangles = mesh%triangles%num
        do i = 1,mesh%triangles%num
            if (mesh%triangles%vertex_ID(i, 2) == 0) then
                real_nb_triangles = real_nb_triangles - 1
            end if
        end do
        
        write(1,'(A)') ""
        write(1,'(A,I0,1X,I0)') "CELLS ", real_nb_triangles, 4*real_nb_triangles
        do i = 1,mesh%triangles%num
            
            if (mesh%triangles%vertex_ID(i, 2) /= 0) then
                write(1,'(4(I0,1X))') 3, mesh%triangles%vertex_ID(i, 0)-1 , mesh%triangles%vertex_ID(i, 1)-1 , mesh%triangles%vertex_ID(i, 2)-1 ! -1 pour revenir à une numérotation partant de 0
            end if
            
        end do
        
        write(1,'(A,I0)') "CELL_TYPES ", real_nb_triangles
        do i = 1,real_nb_triangles
            
            write(1,'(I0)') 5
            
        end do
        
        close(1)
        
    end subroutine create_vtk_delaunay
    
    subroutine create_vtk_voronoi(vtk_file)
        character(len=*), intent(in) :: vtk_file
        character(len=10000) :: tmp_cell, tmp
        character(len=10000), dimension(nb_vertices) :: tmp_all_cells, tmp_all_types_cells
        integer :: i, k, sum_vertices, nb_vertices_in_cell, first_vertex_of_cell, next_vertex_of_cell, ID_generator_in_triangle, ID_generator
        
        open (unit = 1, file = vtk_file)
        
        write(1,'(A)') "# vtk DataFile Version 3.0"
        write(1,'(A)') "Maillage de Voronoi 2D"
        write(1,'(A)') "ASCII"
        write(1,'(A)') "DATASET UNSTRUCTURED_GRID"
        
        write(1,'(A)') ""
        write(1,'(A,I0,A)') "POINTS ", mesh%triangles%num, " float"
        do i = 1,mesh%triangles%num

            write(1,'(3(ES15.7,1X))') V_mesh%vertex_coord(i, 1), V_mesh%vertex_coord(i, 2), 0.0

        end do
        
        
        sum_vertices = 0
        do ID_generator = 1,nb_vertices ! correspond au nb de cellule
            nb_vertices_in_cell = 0
            tmp_cell = ""
            first_vertex_of_cell = V_mesh%triangle_in_cell(ID_generator, 1)
            do k = 0, 2
                if (V_mesh%vertex_forming_points(first_vertex_of_cell, k) == ID_generator)then
                    ID_generator_in_triangle = k
                end if
            end do
            write(tmp, '(1X,I0)') first_vertex_of_cell - 1
            tmp_cell = trim(tmp_cell) // trim(tmp)
            nb_vertices_in_cell = nb_vertices_in_cell +1
            next_vertex_of_cell = V_mesh%neighbouring_vertices(first_vertex_of_cell, modulo(ID_generator_in_triangle+1, 3))
            
            if (V_mesh%triangle_in_cell(ID_generator, 2) == 0 ) then
                
                do while (next_vertex_of_cell /= first_vertex_of_cell)
                    do k = 0, 2
                        if (V_mesh%vertex_forming_points(next_vertex_of_cell, k) == ID_generator)then
                            ID_generator_in_triangle = k
                        end if
                    end do
                    write(tmp, '(1X,I0)') next_vertex_of_cell - 1
                    tmp_cell = trim(tmp_cell) // trim(tmp)
                    nb_vertices_in_cell = nb_vertices_in_cell +1
                    next_vertex_of_cell = V_mesh%neighbouring_vertices(next_vertex_of_cell, modulo(ID_generator_in_triangle+1, 3))
                end do
                
            else
                do while (V_mesh%vertex_forming_points(next_vertex_of_cell, 0) /= 0)
                    do k = 0, 2
                        if (V_mesh%vertex_forming_points(next_vertex_of_cell, k) == ID_generator)then
                            ID_generator_in_triangle = k
                        end if
                    end do
                    write(tmp, '(1X,I0)') next_vertex_of_cell - 1
                    tmp_cell = trim(tmp_cell) // trim(tmp)
                    nb_vertices_in_cell = nb_vertices_in_cell +1
                    next_vertex_of_cell = V_mesh%neighbouring_vertices(next_vertex_of_cell, modulo(ID_generator_in_triangle+1, 3))
                end do
            end if

            write(tmp_all_cells(ID_generator), '(I0,A)') nb_vertices_in_cell, trim(tmp_cell)

            if(nb_vertices_in_cell == 1) then

                write(tmp_all_types_cells(ID_generator), '(I0)') 1

            else if (nb_vertices_in_cell == 2) then
                
                write(tmp_all_types_cells(ID_generator), '(I0)') 2

            else
                
                write(tmp_all_types_cells(ID_generator), '(I0)') 7
                
            end if

            sum_vertices = sum_vertices + nb_vertices_in_cell +1
            
        end do
        
        write(1,'(A)') ""
        write(1,'(A,I0,1X,I0)') "CELLS ", nb_vertices, sum_vertices
        do ID_generator = 1,nb_vertices
            
            write(1,'(A)') tmp_all_cells(ID_generator)
            
        end do
        
        write(1,'(A,I0)') "CELL_TYPES ", nb_vertices
        do ID_generator = 1,nb_vertices
            
            write(1,'(A)') tmp_all_types_cells(ID_generator)
            
        end do
        
        close(1)
        
    end subroutine create_vtk_voronoi
    
end module post_treatment_mod
