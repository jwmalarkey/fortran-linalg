module linalg_are_equal
    implicit none
    private

    public :: are_equal

    interface are_equal
        module procedure real_vector_are_equal
        module procedure complex_vector_are_equal
        module procedure real_matrix_are_equal
        module procedure complex_matrix_are_equal
    end interface are_equal
contains

pure function real_vector_are_equal(vector1, vector2) result(equal)
    real, dimension(:), intent(in) :: vector1
    real, dimension(:), intent(in) :: vector2
    logical :: equal

    integer :: i

    if (size(vector1) /= size(vector2)) then
        equal = .false.
        return
    end if

    equal = .true.
    do i = 1, size(vector1)
        if (vector1(i) /= vector2(i)) then
            equal = .false.
            return
        end if
    end do
end function real_vector_are_equal

pure function complex_vector_are_equal(vector1, vector2) result(equal)
    complex, dimension(:), intent(in) :: vector1
    complex, dimension(:), intent(in) :: vector2
    logical :: equal

    integer :: i

    if (size(vector1) /= size(vector2)) then
        equal = .false.
        return
    end if

    equal = .true.
    do i = 1, size(vector1)
        if (vector1(i) /= vector2(i)) then
            equal = .false.
            return
        end if
    end do
end function complex_vector_are_equal

pure function real_matrix_are_equal(matrix1, matrix2) result(equal)
    real, dimension(:,:), intent(in) :: matrix1
    real, dimension(:,:), intent(in) :: matrix2
    logical :: equal

    integer :: i
    integer :: j

    if (any(shape(matrix1) /= shape(matrix2))) then
        equal = .false.
        return
    end if

    equal = .true.
    do i = 1, size(matrix1, 1)
        do j = 1, size(matrix1, 2)
            if (matrix1(i, j) /= matrix2(i, j)) then
                equal = .false.
                return
            end if
        end do
    end do
end function real_matrix_are_equal

pure function complex_matrix_are_equal(matrix1, matrix2) result(equal)
    complex, dimension(:,:), intent(in) :: matrix1
    complex, dimension(:,:), intent(in) :: matrix2
    logical :: equal

    integer :: i
    integer :: j

    if (any(shape(matrix1) /= shape(matrix2))) then
        equal = .false.
        return
    end if

    equal = .true.
    do i = 1, size(matrix1, 1)
        do j = 1, size(matrix1, 2)
            if (matrix1(i, j) /= matrix2(i, j)) then
                equal = .false.
                return
            end if
        end do
    end do
end function complex_matrix_are_equal

end module linalg_are_equal
