module linalg_zero
    implicit none
    private

    public :: zero_vector
    public :: complex_zero_vector
    public :: zero_matrix
    public :: complex_zero_matrix

    interface zero_matrix
        module procedure zero_matrix
        module procedure zero_matrix_square
    end interface zero_matrix
    interface complex_zero_matrix
        module procedure complex_zero_matrix
        module procedure complex_zero_matrix_square
    end interface complex_zero_matrix
contains

pure function zero_vector(dim) result(vector)
    integer, intent(in) :: dim
    real, dimension(dim) :: vector

    integer :: i

    do i = 1, dim
        vector(i) = 0
    end do
end function zero_vector

pure function complex_zero_vector(dim) result(vector)
    integer, intent(in) :: dim
    complex, dimension(dim) :: vector

    integer :: i

    do i = 1, dim
        vector(i) = cmplx(0, 0)
    end do
end function complex_zero_vector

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

pure function complex_zero_matrix(rows, columns) result(matrix)
    integer, intent(in) :: rows
    integer, intent(in) :: columns
    complex, dimension(rows, columns) :: matrix

    integer :: i
    integer :: j

    do i = 1, rows
        do j = 1, columns
            matrix(i, j) = cmplx(0, 0)
        end do
    end do
end function complex_zero_matrix

pure function complex_zero_matrix_square(dim) result(matrix)
    integer, intent(in) :: dim
    complex, dimension(dim, dim) :: matrix

    integer :: i
    integer :: j

    do i = 1, dim
        do j = 1, dim
            matrix(i, j) = cmplx(0, 0)
        end do
    end do
end function complex_zero_matrix_square

end module linalg_zero
