module linalg_cross
    implicit none
    private

    public :: cross

    interface cross
        module procedure real_vector_cross
        module procedure complex_vector_cross
    end interface cross
contains

pure function real_vector_cross(vector1, vector2) result(out_vector)
    real, dimension(3), intent(in) :: vector1
    real, dimension(3), intent(in) :: vector2
    real, dimension(3) :: out_vector

    out_vector(1) = vector1(2) * vector2(3) - vector1(3) * vector2(2)
    out_vector(2) = vector1(1) * vector2(3) - vector1(3) * vector2(1)
    out_vector(3) = vector1(1) * vector2(2) - vector1(2) * vector2(1)
end function real_vector_cross

pure function complex_vector_cross(vector1, vector2) result(out_vector)
    complex, dimension(3), intent(in) :: vector1
    complex, dimension(3), intent(in) :: vector2
    complex, dimension(3) :: out_vector

    out_vector(1) = vector1(2) * vector2(3) - vector1(3) * vector2(2)
    out_vector(2) = vector1(1) * vector2(3) - vector1(3) * vector2(1)
    out_vector(3) = vector1(1) * vector2(2) - vector1(2) * vector2(1)
end function complex_vector_cross

end module linalg_cross
