module linalg_subtract
    implicit none
    private

    public :: subtract

    interface subtract
        module procedure real_vector_subtract
        module procedure complex_vector_subtract
        module procedure real_matrix_subtract
        module procedure complex_matrix_subtract
    end interface subtract
contains

pure function real_vector_subtract(vector1, vector2) result(out_vector)
    real, dimension(:), intent(in) :: vector1
    real, dimension(:), intent(in) :: vector2
    real, dimension(size(vector1)) :: out_vector

    integer :: i

    if (size(vector1) /= size(vector2)) error stop "Dimension mismatch between input vectors."

    do i = 1, size(vector1)
        out_vector(i) = vector1(i) - vector2(i)
    end do
end function real_vector_subtract

pure function complex_vector_subtract(vector1, vector2) result(out_vector)
    complex, dimension(:), intent(in) :: vector1
    complex, dimension(:), intent(in) :: vector2
    complex, dimension(size(vector1)) :: out_vector

    integer :: i

    if (size(vector1) /= size(vector2)) error stop "Dimension mismatch between input vectors."

    do i = 1, size(vector1)
        out_vector(i) = vector1(i) - vector2(i)
    end do
end function complex_vector_subtract

pure function real_matrix_subtract(matrix1, matrix2) result(out_matrix)
    real, dimension(:,:), intent(in) :: matrix1
    real, dimension(:,:), intent(in) :: matrix2
    real, dimension(size(matrix1, 1), size(matrix1, 2)) :: out_matrix

    integer :: i
    integer :: j

    if (any(shape(matrix1) /= shape(matrix2))) error stop "Dimension mismatch between input matrices."

    do i = 1, size(matrix1, 1)
        do j = 1, size(matrix1, 2)
            out_matrix(i, j) = matrix1(i, j) - matrix2(i, j)
        end do
    end do
end function real_matrix_subtract

pure function complex_matrix_subtract(matrix1, matrix2) result(out_matrix)
    complex, dimension(:,:), intent(in) :: matrix1
    complex, dimension(:,:), intent(in) :: matrix2
    complex, dimension(size(matrix1, 1), size(matrix1, 2)) :: out_matrix

    integer :: i
    integer :: j

    if (any(shape(matrix1) /= shape(matrix2))) error stop "Dimension mismatch between input matrices."

    do i = 1, size(matrix1, 1)
        do j = 1, size(matrix1, 2)
            out_matrix(i, j) = matrix1(i, j) - matrix2(i, j)
        end do
    end do
end function complex_matrix_subtract

end module linalg_subtract
