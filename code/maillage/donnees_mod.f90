module donnees_mod
    
    use precision_mod
    
    implicit none
    integer ::nb_vertices
    
    type point_2D_t
    real(pr), dimension(2) :: coord
    integer  :: padding ! utilité un peu floue pour le moment, mais c'est pour l'alignement mémoire (ça nous sera pas forcement utile pour le moment)
    end type point_2D_t
    
    type triangles_t
    integer , dimension(:, :), allocatable ::  vertex_ID
    integer , dimension(:, :), allocatable ::  neighbor_ID
    real(pr), dimension(:, :), allocatable ::  sub_determinant
    integer :: num  ! number of triangles
    integer :: allocated_num    ! capacity [in triangles]
    end type triangles_t
    
    type vertices_t
    type(point_2D_t), dimension(:), allocatable :: vertex
    integer :: num  ! number of vertices
    integer :: allocated_num    ! capacity [in vertices]
    end type vertices_t
    
    type mesh_t
    type(triangles_t) :: triangles
    type(vertices_t) :: vertices
    end type mesh_t

    type  cavityBoundaryEdge_t
<<<<<<< HEAD
    integer, dimension(0:2) :: triangle_vertices
    integer :: adjacent_triangle_ID
=======
    integer(pr),dimension(0:3) :: triangle_vertices    ! nouveau triangle :ID_nouveau triangle; sommet1 ; sommet2 ; p_k+1
    integer(pr) :: adjacent_tirangle_ID
>>>>>>> 5d83477e2327d1ecdf049e3f27d4644f1cf7697a
    end type  cavityBoundaryEdge_t

    type to_create_t
    type(cavityBoundaryEdge_t), dimension(:), allocatable :: boundary_edges
    integer :: num  ! number of boundary edges
    integer :: allocated_num    ! capacity [in cavityBoundaryEdge_t]
    end type to_create_t

    type to_delete_t
    integer, dimension(:), allocatable :: old_triangle_ID
    integer :: num  ! number of deleted triangles
    integer :: allocated_num    ! capacity
    end type to_delete_t

    type cavity_t
    integer(pr),dimension(32,32)::adjacency_map  ! sais pas encore à quoi ça sert
    type(to_create_t) :: new_triangles
    type(to_delete_t) :: deleted
    end type cavity_t

    type(mesh_t) :: mesh
    type(cavity_t) :: cavity
    

    
    contains
    
end module donnees_mod
