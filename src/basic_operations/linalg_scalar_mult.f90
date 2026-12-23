module linalg_scalar_mult
    implicit none
    private

    public :: scalar_mult

    interface scalar_mult
        module procedure real_vector_scalar_multiply
        module procedure complex_vector_scalar_multiply
        module procedure real_matrix_scalar_multiply
        module procedure complex_matrix_scalar_multiply
    end interface scalar_mult
contains

pure function real_vector_scalar_multiply(vector, scalar) result(out_vector)
    real, dimension(:), intent(in) :: vector
    real, intent(in) :: scalar
    real, dimension(size(vector)) :: out_vector

    integer :: i

    if (size(vector) /= size(out_vector)) error stop "Dimension mismatch between input vectors."

    do i = 1, size(vector)
        out_vector(i) = vector(i) * scalar
    end do
end function real_vector_scalar_multiply

pure function complex_vector_scalar_multiply(vector, scalar) result(out_vector)
    complex, dimension(:), intent(in) :: vector
    complex, intent(in) :: scalar
    complex, dimension(size(vector)) :: out_vector

    integer :: i

    if (size(vector) /= size(out_vector)) error stop "Dimension mismatch between input vectors."

    do i = 1, size(vector)
        out_vector(i) = vector(i) * scalar
    end do
end function complex_vector_scalar_multiply

pure function real_matrix_scalar_multiply(matrix, scalar) result(out_matrix)
    real, dimension(:,:), intent(in) :: matrix
    real, intent(in) :: scalar
    real, dimension(size(matrix, 1), size(matrix, 2)) :: out_matrix

    integer :: i
    integer :: j

    if (any(shape(matrix) /= shape(out_matrix))) error stop "Dimension mismatch between input matrices."

    do i = 1, size(matrix, 1)
        do j = 1, size(matrix, 2)
            out_matrix(i, j) = matrix(i, j) * scalar
        end do
    end do
end function real_matrix_scalar_multiply

pure function complex_matrix_scalar_multiply(matrix, scalar) result(out_matrix)
    complex, dimension(:,:), intent(in) :: matrix
    complex, intent(in) :: scalar
    complex, dimension(size(matrix, 1), size(matrix, 2)) :: out_matrix

    integer :: i
    integer :: j

    if (any(shape(matrix) /= shape(out_matrix))) error stop "Dimension mismatch between input matrices."

    do i = 1, size(matrix, 1)
        do j = 1, size(matrix, 2)
            out_matrix(i, j) = matrix(i, j) * scalar
        end do
    end do
end function complex_matrix_scalar_multiply

end module linalg_scalar_mult
