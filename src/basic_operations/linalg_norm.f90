module linalg_norm
    implicit none
    private

    public :: norm

    interface norm
        module procedure real_vector_norm
        module procedure complex_vector_norm
    end interface norm
contains

pure function real_vector_norm(vector) result(val)
    real, dimension(:), intent(in) :: vector
    real :: val

    integer :: i

    val = 0
    do i = 1, size(vector)
        val = val + vector(i)**2
    end do

    val = sqrt(val)

end function real_vector_norm

pure function complex_vector_norm(vector) result(val)
    complex, dimension(:), intent(in) :: vector
    real :: val

    integer :: i

    val = 0
    do i = 1, size(vector)
        val = val + abs(vector(i))
    end do

    val = sqrt(val)
end function complex_vector_norm

!!!! TODO: implement matrix norms (also maybe other kinds of vector norms)

end module linalg_norm
