module linalg_dot
    implicit none
    private

    public :: dot

    interface dot
        module procedure real_vector_dot
        module procedure complex_vector_dot
    end interface dot
contains

pure function real_vector_dot(vector1, vector2) result(val)
    real, dimension(:), intent(in) :: vector1
    real, dimension(:), intent(in) :: vector2
    real :: val

    integer :: i

    if (size(vector1) /= size(vector2)) error stop "Dimension mismatch between input vectors."

    val = 0
    do i = 1, size(vector1)
        val = val + vector1(i) * vector2(i)
    end do
end function real_vector_dot

pure function complex_vector_dot(vector1, vector2) result(val)
    complex, dimension(:), intent(in) :: vector1
    complex, dimension(:), intent(in) :: vector2
    complex :: val

    integer :: i

    if (size(vector1) /= size(vector2)) error stop "Dimension mismatch between input vectors."

    val = 0
    do i = 1, size(vector1)
        val = val + vector1(i) * conjg(vector2(i))
    end do
end function complex_vector_dot

end module linalg_dot
