module linalg_matmul
    use linalg_dot
    implicit none
    private

    public :: matmul

    interface matmul
        module procedure real_matrix_vector_multiply
        module procedure complex_matrix_vector_multiply
        module procedure real_matrix_matrix_multiply
        module procedure complex_matrix_matrix_multiply
    end interface matmul
contains

pure function real_matrix_vector_multiply(matrix, vector) result(out_vector)
    real, dimension(:,:), intent(in) :: matrix
    real, dimension(:), intent(in) :: vector
    real, dimension(size(vector)) :: out_vector

    real, dimension(size(matrix, 2)) :: matrix_row_vector

    integer :: i

    if (size(vector) /= size(matrix, 1)) error stop "Dimension mismatch between input vector and matrix."

    do i = 1, size(vector)
        matrix_row_vector = matrix(i, :)
        out_vector(i) = dot(vector, matrix_row_vector)
    end do
end function real_matrix_vector_multiply

pure function complex_matrix_vector_multiply(matrix, vector) result(out_vector)
    complex, dimension(:,:), intent(in) :: matrix
    complex, dimension(:), intent(in) :: vector
    complex, dimension(size(vector)) :: out_vector

    complex, dimension(size(matrix, 2)) :: matrix_row_vector

    integer :: i

    if (size(vector) /= size(matrix, 1)) error stop "Dimension mismatch between input vector and matrix."

    do i = 1, size(vector)
        matrix_row_vector = matrix(i, :)
        out_vector(i) = dot(vector, matrix_row_vector)
    end do
end function complex_matrix_vector_multiply

pure function real_matrix_matrix_multiply(matrix1, matrix2) result(out_matrix)
    real, dimension(:,:), intent(in) :: matrix1
    real, dimension(:,:), intent(in) :: matrix2
    real, dimension(size(matrix1, 1), size(matrix2, 2)) :: out_matrix

    ! Column count represents row length, and vice versa
    real, dimension(size(matrix1, 2)) :: row_vector
    real, dimension(size(matrix2, 1)) :: column_vector

    integer :: i ! ROW index
    integer :: j ! COLUMN index

    ! If the size of these derived vectors (representing rows and columns of the two matrices)
    ! do not match, then the matrices are incompatable.
    if (size(row_vector) /= size(column_vector)) error stop "Dimension mismatch between input matrices."

    do i = 1, size(matrix1, 1)
        do j = 1, size(matrix2, 2)
            row_vector = matrix1(i, :)
            column_vector = matrix2(:, j)
            out_matrix(i, j) = dot(row_vector, column_vector)
        end do
    end do
end function real_matrix_matrix_multiply

pure function complex_matrix_matrix_multiply(matrix1, matrix2) result(out_matrix)
    complex, dimension(:,:), intent(in) :: matrix1
    complex, dimension(:,:), intent(in) :: matrix2
    complex, dimension(size(matrix1, 1), size(matrix2, 2)) :: out_matrix

    complex, dimension(size(matrix1, 2)) :: row_vector
    complex, dimension(size(matrix2, 1)) :: column_vector

    integer :: i
    integer :: j

    if (size(matrix2, 1) /= size(matrix1, 2)) error stop "Dimension mismatch between input matrices."

    do i = 1, size(matrix1, 1)
        do j = 1, size(matrix2, 2)
            row_vector = matrix1(i, :)
            column_vector = matrix2(:, j)
            out_matrix(i, j) = dot(row_vector, column_vector)
        end do
    end do
end function complex_matrix_matrix_multiply

end module linalg_matmul
