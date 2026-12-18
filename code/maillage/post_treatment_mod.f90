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
        write(1,'(A)') "Maillage de Voronoi 2D"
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
    
end module post_treatment_mod