module test_basic_ops_m
    use linalg_add
    use linalg_are_equal
    use linalg_cross
    use linalg_dot
    use linalg_identity
    use linalg_norm
    use linalg_normalize
    use linalg_scalar_mult
    use linalg_subtract
    use linalg_zero
    use testing_helpers
    implicit none
contains

pure subroutine test_add()
    real, dimension(:), allocatable :: vector1
    real, dimension(:), allocatable :: vector2
    real, dimension(:), allocatable :: vector3
    real, dimension(:,:), allocatable :: matrix1
    real, dimension(:,:), allocatable :: matrix2
    real, dimension(:,:), allocatable :: matrix3
    real, dimension(:), allocatable :: expected_vector
    real, dimension(:,:), allocatable :: expected_matrix

    vector1 = [1.0, 2.0, 3.0]
    vector2 = [4.0, 5.0, 6.0]
    expected_vector = [5.0, 7.0, 9.0]
    if (.not. approx_equal(add(vector1, vector2), expected_vector)) error stop "Test failed: add: small positive vectors."

    matrix1 = reshape([1.0, 2.0, 3.0, 4.0], [2, 2])
    matrix2 = reshape([5.0, 6.0, 7.0, 8.0], [2, 2])
    expected_matrix = reshape([6.0, 8.0, 10.0, 12.0], [2, 2])
    if (.not. approx_equal(add(matrix1, matrix2), expected_matrix)) error stop "Test failed: add: small positive matrices."

    vector1 = [37.78, -95.2, -25.11, 79.58, 33.01]
    vector2 = [37.6, -84.04, 29.56, -1.53, -25.83]
    if (.not. approx_equal(add(vector1, vector2), add(vector2, vector1))) error stop "Test failed: add: commutative property (vectors)."

    matrix1 = reshape([37.78, -95.2, -25.11, 79.58, 33.01, 83.07], [2, 3])
    matrix2 = reshape([37.6, -84.04, 29.56, -1.53, -25.83, 15.33], [2, 3])
    if (.not. approx_equal(add(matrix1, matrix2), add(matrix2, matrix1))) error stop "Test failed: add: commutative property (matrices)."

    vector1 = [57.58, 84.1, 78.9, -22.48]
    vector2 = [76.44, -68.19, -63.07, -9.35]
    vector3 = [75.33, -7.67, 79.69, -43.3]
    if (.not. approx_equal(add(add(vector1, vector2), vector3), add(vector1, add(vector2, vector3)))) error stop "Test failed: add: associative property (vectors)."

    matrix1 = reshape([57.58, 84.1, 78.9, -22.48], [2, 2])
    matrix2 = reshape([76.44, -68.19, -63.07, -9.35], [2, 2])
    matrix3 = reshape([75.33, -7.67, 79.69, -43.3], [2, 2])
    if (.not. approx_equal(add(add(matrix1, matrix2), matrix3), add(matrix1, add(matrix2, matrix3)))) error stop "Test failed: add: associative property (matrices)."

    vector1 = [48.91, 26.73, -88.05, 6.26]
    vector2 = zero_vector(4)
    expected_vector = vector1
    if (.not. approx_equal(add(vector1, vector2), expected_vector)) error stop "Test failed: add: additive identity (vectors)."

    matrix1 = reshape([48.91, 26.73, -88.05, 6.26], [2, 2])
    matrix2 = zero_matrix(2)
    expected_matrix = matrix1
    if (.not. approx_equal(add(matrix1, matrix2), expected_matrix)) error stop "Test failed: add: additive identity (matrices)."

    vector1 = [59.19, 92.05, 91.22, 3.48, 89.43, 74.04]
    vector2 = [-59.19, -92.05, -91.22, -3.48, -89.43, -74.04]
    expected_vector = zero_vector(6)
    if (.not. approx_equal(add(vector1, vector2), expected_vector)) error stop "Test failed: add: additive inverse (vectors)."

    matrix1 = reshape([59.19, 92.05, 91.22, 3.48, 89.43, 74.04], [3, 2])
    matrix2 = reshape([-59.19, -92.05, -91.22, -3.48, -89.43, -74.04], [3, 2])
    expected_matrix = zero_matrix(3, 2)
    if (.not. approx_equal(add(matrix1, matrix2), expected_matrix)) error stop "Test failed: add: additive inverse (matrices)."
end subroutine test_add

pure subroutine test_are_equal()
end subroutine test_are_equal

pure subroutine test_angle_between()
end subroutine test_angle_between

pure subroutine test_cross()
end subroutine test_cross

pure subroutine test_dot()
end subroutine test_dot

pure subroutine test_identity()
end subroutine test_identity

pure subroutine test_matmul()
end subroutine test_matmul

pure subroutine test_norm()
end subroutine test_norm

pure subroutine test_normalize()
end subroutine test_normalize

pure subroutine test_scalar_multiply()
end subroutine test_scalar_multiply

pure subroutine test_subtract()
    real, dimension(:), allocatable :: vector1
    real, dimension(:), allocatable :: vector2
    real, dimension(:,:), allocatable :: matrix1
    real, dimension(:,:), allocatable :: matrix2
    real, dimension(:), allocatable :: expected_vector
    real, dimension(:,:), allocatable :: expected_matrix

    vector1 = [4.0, 5.0, 6.0]
    vector2 = [1.0, 2.0, 3.0]
    expected_vector = [3.0, 3.0, 3.0]
    if (.not. approx_equal(subtract(vector1, vector2), expected_vector)) error stop "Test failed: subtract: small positive vectors."

    matrix1 = reshape([5.0, 6.0, 7.0, 8.0], [2, 2])
    matrix2 = reshape([1.0, 2.0, 3.0, 4.0], [2, 2])
    expected_matrix = reshape([4.0, 4.0, 4.0, 4.0], [2, 2])
    if (.not. approx_equal(subtract(matrix1, matrix2), expected_matrix)) error stop "Test failed: subtract: small positive matrices."

    vector1 = [37.78, -95.2, -25.11, 79.58, 33.01]
    vector2 = [37.6, -84.04, 29.56, -1.53, -25.83]
    if (.not. approx_equal(subtract(vector1, vector2), -1 * subtract(vector2, vector1))) error stop "Test failed: subtract: anticommutative property (vectors)."

    matrix1 = reshape([37.78, -95.2, -25.11, 79.58, 33.01, 83.07], [2, 3])
    matrix2 = reshape([37.6, -84.04, 29.56, -1.53, -25.83, 15.33], [2, 3])
    if (.not. approx_equal(subtract(matrix1, matrix2), -1 * subtract(matrix2, matrix1))) error stop "Test failed: subtract: anticommutative property (matrices)."

    vector1 = [48.91, 26.73, -88.05, 6.26]
    vector2 = zero_vector(4)
    expected_vector = vector1
    if (.not. approx_equal(subtract(vector1, vector2), expected_vector)) error stop "Test failed: subtract: additive identity (vectors)."

    matrix1 = reshape([48.91, 26.73, -88.05, 6.26], [2, 2])
    matrix2 = zero_matrix(2)
    expected_matrix = matrix1
    if (.not. approx_equal(subtract(matrix1, matrix2), expected_matrix)) error stop "Test failed: subtract: additive identity (matrices)."

    vector1 = [59.19, 92.05, 91.22, 3.48, 89.43, 74.04]
    vector2 = [59.19, 92.05, 91.22, 3.48, 89.43, 74.04]
    expected_vector = zero_vector(6)
    if (.not. approx_equal(subtract(vector1, vector2), expected_vector)) error stop "Test failed: subtract: additive inverse (vectors)."

    matrix1 = reshape([59.19, 92.05, 91.22, 3.48, 89.43, 74.04], [3, 2])
    matrix2 = reshape([59.19, 92.05, 91.22, 3.48, 89.43, 74.04], [3, 2])
    expected_matrix = zero_matrix(3, 2)
    if (.not. approx_equal(subtract(matrix1, matrix2), expected_matrix)) error stop "Test failed: subtract: additive inverse (matrices)."
end subroutine test_subtract

pure subroutine test_transpose()
end subroutine test_transpose

pure subroutine test_zero_vector()
end subroutine test_zero_vector

end module test_basic_ops_m

program test_basic_ops
    use test_basic_ops_m
    implicit none

    call test_add()
    call test_subtract()

end program test_basic_ops
