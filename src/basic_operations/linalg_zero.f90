module linalg_zero
    implicit none

    interface zero_matrix
        module procedure zero_matrix
        module procedure zero_matrix_square
    end interface zero_matrix
contains

pure function zero_vector(dim) result(vector)
    integer, intent(in) :: dim
    real, dimension(dim) :: vector

    integer :: i

    do i = 1, dim
        vector(i) = 0
    end do
end function zero_vector

pure function zero_matrix(rows, columns) result(matrix)
    integer, intent(in) :: rows
    integer, intent(in) :: columns
    real, dimension(rows, columns) :: matrix

    integer :: i
    integer :: j

    do i = 1, rows
        do j = 1, columns
            matrix(i, j) = 0
        end do
    end do
end function zero_matrix

pure function zero_matrix_square(dim) result(matrix)
    integer, intent(in) :: dim
    real, dimension(dim, dim) :: matrix

    integer :: i
    integer :: j

    do i = 1, dim
        do j = 1, dim
            matrix(i, j) = 0
        end do
    end do
end function zero_matrix_square

end module linalg_zero
