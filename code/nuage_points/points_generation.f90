program points_generation
    
    implicit none
    
    integer :: i, N, nb_edge_point
    real(8) :: x, y, a, b, c, d, dx, dy
    real(8) :: point(2)
    
    ! initailisation des bornes
    
    a = -1
    b = 1
    c = -1
    d = 3
    
    ! nombres de points
    
    N = 10000
    nb_edge_point = 1000
    
    
    ! appel de la subroutine
    
    call rectangular_area()
    
    contains
    
    subroutine rectangular_area()
        if(N<4*nb_edge_point)then
            print *, 'Trop de points sur les bords'
            stop
        else
            open (unit = 1, file = "../data/generated_points.dat")
            write(1,*) N
            write(1,*) 0, 0, 0

            dx = (b-a)/nb_edge_point
            dy = (d-c)/nb_edge_point

            do i = 1, nb_edge_point
                write(1,*) i, a, d - dy*i
            end do
            do i = 1, nb_edge_point
                write(1,*) nb_edge_point + i, a + dx*i, c
            end do
            do i = 1, nb_edge_point
                write(1,*) 2*nb_edge_point + i, b, c + dy*i
            end do
            do i = 1, nb_edge_point
                write(1,*) 3*nb_edge_point + i, b - dx*i, d
            end do
            
            call random_seed()  
            do i = 4*nb_edge_point+1,N
                call random_number(point)
                x = (point(1)*(b-a)) + a
                y = (point(2)*(d-c)) + c
                
                write(1,*) i, x, y
                
            end do
            close(1)
        end if
    end subroutine rectangular_area
    
end program points_generation
