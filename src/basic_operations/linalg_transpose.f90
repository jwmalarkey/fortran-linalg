module linalg_transpose
    implicit none
    private

    public :: transpose

    interface transpose
        module procedure real_transpose
        module procedure complex_transpose
    end interface transpose
contains

pure function real_transpose(matrix) result(out_matrix)
    real, dimension(:,:), intent(in) :: matrix
    real, dimension(size(matrix, 2), size(matrix, 1)) :: out_matrix

    integer :: i
    integer :: j

    do i = 1, size(matrix, 1)
        do j = 1, size(matrix, 2)
            out_matrix(j, i) = matrix(i, j)
        end do
    end do
end function real_transpose

pure function complex_transpose(matrix) result(out_matrix)
    complex, dimension(:,:), intent(in) :: matrix
    complex, dimension(size(matrix, 2), size(matrix, 1)) :: out_matrix

    integer :: i
    integer :: j

    do i = 1, size(matrix, 1)
        do j = 1, size(matrix, 2)
            out_matrix(j, i) = matrix(i, j)
        end do
    end do
end function complex_transpose

end module linalg_transpose
