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




    ! type polygones_t
    ! integer , dimension(:, :), allocatable ::  vertex_ID
    ! integer , dimension(:, :), allocatable ::  neighbor_ID
    ! integer :: num !number of hexagone
    ! integer :: allocated_num !capacity
    ! end type polygones_t

    ! type V_vertices_t
    ! real(pr), dimension(:, 2), allocatable :: vertex
    ! integer :: num  ! number of vertices
    ! integer :: allocated_num    ! capacity [in vertices]
    ! end type V_vertices_t

    type V_mesh_t
    ! type(polygones_t):: polygones
    ! type(V_vertices_t):: vertices_p
    real(pr), dimension(:, :), allocatable :: vertex_coord
    integer, dimension(:, :), allocatable :: vertex_forming_points
    integer, dimension(:, :), allocatable :: neighbouring_vertices
    integer, dimension(:), allocatable :: triangle_in_cell
    integer :: num
    integer :: allocated_num
    end type V_mesh_t

    type(mesh_t) :: mesh
    type(cavity_t) :: cavity
    type(V_mesh_t) :: V_mesh
    

    
    contains
    
end module donnees_mod
