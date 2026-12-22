module linalg_scalar_mult
    implicit none

    interface scalar_mult
        module procedure real_vector_scalar_multiply
        module procedure real_vector_scalar_multiply_inplace
        module procedure complex_vector_scalar_multiply
        module procedure complex_vector_scalar_multiply_inplace

        module procedure real_matrix_scalar_multiply
        module procedure real_matrix_scalar_multiply_inplace
        module procedure complex_matrix_scalar_multiply
        module procedure complex_matrix_scalar_multiply_inplace
    end interface scalar_mult
contains

pure subroutine real_vector_scalar_multiply(vector, scalar, out_vector)
    real, dimension(:), intent(in) :: vector
    real, intent(in) :: scalar
    real, dimension(:), intent(out) :: out_vector

    integer :: i

    if (size(vector) /= size(out_vector)) error stop "Dimension mismatch between input vectors."

    do i = 1, size(vector)
        out_vector(i) = vector(i) * scalar
    end do
end subroutine real_vector_scalar_multiply

pure subroutine real_vector_scalar_multiply_inplace(vector, scalar)
    real, dimension(:), intent(inout) :: vector
    real, intent(in) :: scalar

    integer :: i

    do i = 1, size(vector)
        vector(i) = vector(i) * scalar
    end do
end subroutine real_vector_scalar_multiply_inplace


pure subroutine complex_vector_scalar_multiply(vector, scalar, out_vector)
    complex, dimension(:), intent(in) :: vector
    complex, intent(in) :: scalar
    complex, dimension(:), intent(out) :: out_vector

    integer :: i

    if (size(vector) /= size(out_vector)) error stop "Dimension mismatch between input vectors."

    do i = 1, size(vector)
        out_vector(i) = vector(i) * scalar
    end do
end subroutine complex_vector_scalar_multiply

pure subroutine complex_vector_scalar_multiply_inplace(vector, scalar)
    complex, dimension(:), intent(inout) :: vector
    complex, intent(in) :: scalar

    integer :: i

    do i = 1, size(vector)
        vector(i) = vector(i) * scalar
    end do
end subroutine complex_vector_scalar_multiply_inplace

pure subroutine real_matrix_scalar_multiply(matrix, scalar, out_matrix)
    real, dimension(:, :), intent(in) :: matrix
    real, intent(in) :: scalar
    real, intent(out), dimension(:, :) :: out_matrix

    integer :: i
    integer :: j

    if (any(shape(matrix) /= shape(out_matrix))) error stop "Dimension mismatch between input matrices."

    do i = 1, size(matrix, 1)
        do j = 1, size(matrix, 2)
            out_matrix(i, j) = matrix(i, j) * scalar
        end do
    end do
end subroutine real_matrix_scalar_multiply

pure subroutine real_matrix_scalar_multiply_inplace(matrix, scalar)
    real, dimension(:, :), intent(inout) :: matrix
    real, intent(in) :: scalar

    integer :: i
    integer :: j

    do i = 1, size(matrix, 1)
        do j = 1, size(matrix, 2)
            matrix(i, j) = matrix(i, j) * scalar
        end do
    end do
end subroutine real_matrix_scalar_multiply_inplace

pure subroutine complex_matrix_scalar_multiply(matrix, scalar, out_matrix)
    complex, dimension(:, :), intent(in) :: matrix
    complex, intent(in) :: scalar
    complex, intent(out), dimension(:, :) :: out_matrix

    integer :: i
    integer :: j

    if (any(shape(matrix) /= shape(out_matrix))) error stop "Dimension mismatch between input matrices."

    do i = 1, size(matrix, 1)
        do j = 1, size(matrix, 2)
            out_matrix(i, j) = matrix(i, j) * scalar
        end do
    end do
end subroutine complex_matrix_scalar_multiply

pure subroutine complex_matrix_scalar_multiply_inplace(matrix, scalar)
    complex, dimension(:, :), intent(inout) :: matrix
    complex, intent(in) :: scalar

    integer :: i
    integer :: j

    do i = 1, size(matrix, 1)
        do j = 1, size(matrix, 2)
            matrix(i, j) = matrix(i, j) * scalar
        end do
    end do
end subroutine complex_matrix_scalar_multiply_inplace

end module linalg_scalar_mult
