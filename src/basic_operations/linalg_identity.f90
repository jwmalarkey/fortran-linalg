module linalg_identity
    implicit none
    private

    public :: identity_matrix
contains

pure function identity_matrix(dim) result(matrix)
    integer, intent(in) :: dim
    real, dimension(dim, dim) :: matrix

    integer :: i
    integer :: j

    do i = 1, dim
        do j = 1, dim
            if (i == j) then
                matrix(i, j) = 1
            else
                matrix(i, j) = 0
            end if
        end do
    end do
end function identity_matrix

end module linalg_identity
