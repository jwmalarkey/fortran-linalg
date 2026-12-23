module linalg_normalize
    use linalg_are_equal
    use linalg_norm
    use linalg_scalar_mult
    use linalg_zero
    implicit none
    private

    public :: normalize

    interface normalize
        module procedure real_vector_normalize
        module procedure complex_vector_normalize
    end interface normalize
contains

pure function real_vector_normalize(vector) result(out_vector)
    real, dimension(:), intent(in) :: vector
    real, dimension(size(vector)) :: out_vector

    real :: norm_factor

    ! The zero vector has a norm of zero, which would result in zero division later on.
    ! I've chosen to just return the orignal vector instead of raising an error.
    if (are_equal(vector, zero_vector(size(vector)))) then
        out_vector = vector
        return
    end if

    norm_factor = 1 / norm(vector)

    out_vector = scalar_mult(vector, norm_factor)
end function real_vector_normalize

pure function complex_vector_normalize(vector) result(out_vector)
    complex, dimension(:), intent(in) :: vector
    complex, dimension(size(vector)) :: out_vector

    complex :: norm_factor

    ! The zero vector has a norm of zero, which would result in zero division later on.
    ! I've chosen to just return the orignal vector instead of raising an error.
    if (are_equal(vector, complex_zero_vector(size(vector)))) then
        out_vector = vector
        return
    end if
    ! fix: compare 

    norm_factor = 1 / norm(vector)

    out_vector = scalar_mult(vector, norm_factor)
end function complex_vector_normalize

end module linalg_normalize
