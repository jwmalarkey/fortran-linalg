module testing_helpers
    implicit none
    private

    public :: approx_equal
    public :: TOLERANCE

    interface approx_equal
        module procedure real_scalar_compare_values
        module procedure complex_scalar_compare_values
        module procedure real_vector_compare_values
        module procedure complex_vector_compare_values
        module procedure real_matrix_compare_values
        module procedure complex_matrix_compare_values
    end interface approx_equal

    real, parameter :: TOLERANCE = 1e-4
contains

pure function real_scalar_compare_values(scalar1, scalar2) result(equal)
    real, intent(in) :: scalar1
    real, intent(in) :: scalar2
    logical :: equal

    equal = abs(scalar1 - scalar2) < TOLERANCE
end function real_scalar_compare_values

pure function complex_scalar_compare_values(scalar1, scalar2) result(equal)
    complex, intent(in) :: scalar1
    complex, intent(in) :: scalar2
    logical :: equal

    equal = abs(scalar1 - scalar2) < TOLERANCE
end function complex_scalar_compare_values

pure function real_vector_compare_values(vector1, vector2) result(equal)
    real, dimension(:), intent(in) :: vector1
    real, dimension(:), intent(in) :: vector2
    logical :: equal

    equal = all(abs(vector1 - vector2) < TOLERANCE)
end function real_vector_compare_values

pure function complex_vector_compare_values(vector1, vector2) result(equal)
    complex, dimension(:), intent(in) :: vector1
    complex, dimension(:), intent(in) :: vector2
    logical :: equal

    equal = all(abs(vector1 - vector2) < TOLERANCE)
end function complex_vector_compare_values

pure function real_matrix_compare_values(matrix1, matrix2) result(equal)
    real, dimension(:,:), intent(in) :: matrix1
    real, dimension(:,:), intent(in) :: matrix2
    logical :: equal

    if (any(shape(matrix1) /= shape(matrix2))) then
        equal = .false.
        return
    end if

    equal = all(abs(matrix1 - matrix2) < TOLERANCE)
end function real_matrix_compare_values

pure function complex_matrix_compare_values(matrix1, matrix2) result(equal)
    complex, dimension(:,:), intent(in) :: matrix1
    complex, dimension(:,:), intent(in) :: matrix2
    logical :: equal

    if (any(shape(matrix1) /= shape(matrix2))) then
        equal = .false.
        return
    end if

    equal = all(abs(matrix1 - matrix2) < TOLERANCE)
end function complex_matrix_compare_values

end module testing_helpers
