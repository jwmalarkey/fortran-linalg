module linalg_angle_between
    use linalg_dot
    use linalg_norm
    implicit none
    private

    public :: angle_between
contains

pure function angle_between(vector1, vector2) result(val)
    real, dimension(:), intent(in) :: vector1
    real, dimension(:), intent(in) :: vector2
    real :: val

    if (size(vector1) /= size(vector2)) error stop "Dimension mismatch between input vectors."

    val = acos(dot(vector1, vector2) / norm(vector1) / norm(vector2))
end function angle_between

end module linalg_angle_between
