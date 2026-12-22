module donnees_mod
    
    use precision_mod
    
    implicit none
    integer :: nb_vertices
    
    type point_2D_t
    real(pr), dimension(2) :: coord
    integer  :: index_cavity ! utilité un peu floue pour le moment, mais c'est pour l'alignement mémoire (ça nous sera pas forcement utile pour le moment)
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
    integer, dimension(0:2) :: triangle_vertices
    integer :: adjacent_triangle_ID
    logical :: is_swip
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
    integer, dimension(:), allocatable ::adjacency_map  ! sais pas encore à quoi ça sert
    type(to_create_t) :: new_triangles
    type(to_delete_t) :: deleted
    end type cavity_t

    type point_2D_v
    real(pr), dimension(2) :: coord
    end type point_2D_v 

    type polygones_t
    integer , dimension(:, :), allocatable ::  vertex_ID
    integer , dimension(:, :), allocatable ::  neighbor_ID
    integer :: num !number of hexagone
    integer :: allocated_num !capacity
    end type polygones_t

    type vertices_v
    type(point_2D_v), dimension(:), allocatable :: vertex
    integer :: num  ! number of vertices
    integer :: allocated_num    ! capacity [in vertices]
    end type vertices_v

    type voronoi_t
    type(polygones_t):: polygones
    type(vertices_v):: vertices_p
    end type voronoi_t

    type(mesh_t) :: mesh
    type(cavity_t) :: cavity
    type(voronoi_t) :: voronoi
    

    
    contains
    
end module donnees_mod
