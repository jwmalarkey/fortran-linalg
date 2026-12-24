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

subroutine test_add()
    real, dimension(:), allocatable :: r_vector1
    real, dimension(:), allocatable :: r_vector2
    real, dimension(:), allocatable :: r_vector3
    real, dimension(:,:), allocatable :: r_matrix1
    real, dimension(:,:), allocatable :: r_matrix2
    real, dimension(:,:), allocatable :: r_matrix3

    complex, dimension(:), allocatable :: c_vector1
    complex, dimension(:), allocatable :: c_vector2
    complex, dimension(:), allocatable :: c_vector3
    complex, dimension(:,:), allocatable :: c_matrix1
    complex, dimension(:,:), allocatable :: c_matrix2
    complex, dimension(:,:), allocatable :: c_matrix3

    r_vector1 = [1.0, 2.0, 3.0]
    r_vector2 = [4.0, 5.0, 6.0]
    r_vector3 = [5.0, 7.0, 9.0]
    if (.not. approx_equal(add(r_vector1, r_vector2), r_vector3)) error stop "Test failed: add: small positive vectors."

    r_matrix1 = reshape([1.0, 2.0, 3.0, 4.0], [2, 2])
    r_matrix2 = reshape([5.0, 6.0, 7.0, 8.0], [2, 2])
    r_matrix3 = reshape([6.0, 8.0, 10.0, 12.0], [2, 2])
    if (.not. approx_equal(add(r_matrix1, r_matrix2), r_matrix3)) error stop "Test failed: add: small positive matrices."

    r_vector1 = [37.78, -95.2, -25.11, 79.58, 33.01]
    r_vector2 = [37.6, -84.04, 29.56, -1.53, -25.83]
    if (.not. approx_equal(add(r_vector1, r_vector2), add(r_vector2, r_vector1))) error stop "Test failed: add: commutative property (real vectors)."

    c_vector1 = [(17.38, 59.74), (30.51, 35.87), (79.41, 65.85), (64.14, 30.94)]
    c_vector2 = [(97.22, 51.51), (42.83, 64.6), (10.89, 44.22), (80.75, 34.0)]
    if (.not. approx_equal(add(c_vector1, c_vector2), add(c_vector2, c_vector1))) error stop "Test failed: add: commutative property (complex vectors)."

    r_matrix1 = reshape([37.78, -95.2, -25.11, 79.58, 33.01, 83.07], [2, 3])
    r_matrix2 = reshape([37.6, -84.04, 29.56, -1.53, -25.83, 15.33], [2, 3])
    if (.not. approx_equal(add(r_matrix1, r_matrix2), add(r_matrix2, r_matrix1))) error stop "Test failed: add: commutative property (real matrices)."

    c_matrix1 = reshape([(17.38, 59.74), (30.51, 35.87), (79.41, 65.85), (64.14, 30.94)], [2, 2])
    c_matrix2 = reshape([(97.22, 51.51), (42.83, 64.6), (10.89, 44.22), (80.75, 34.0)], [2, 2])
    if (.not. approx_equal(add(c_matrix1, c_matrix2), add(c_matrix2, c_matrix1))) error stop "Test failed: add: commutative property (complex matrices)."

    r_vector1 = [57.58, 84.1, 78.9, -22.48]
    r_vector2 = [76.44, -68.19, -63.07, -9.35]
    r_vector3 = [75.33, -7.67, 79.69, -43.3]
    if (.not. approx_equal(add(add(r_vector1, r_vector2), r_vector3), add(r_vector1, add(r_vector2, r_vector3)))) error stop "Test failed: add: associative property (real vectors)."

    c_vector1 = [(59.8, 12.83), (99.89, 83.51), (33.85, 65.21), (56.24, 82.03)]
    c_vector2 = [(16.8, 36.78), (63.4, 86.5), (54.29, 0.2), (4.04, 89.59)]
    c_vector3 = [(0.21, 23.91), (42.04, 30.23), (22.11, 26.15), (32.61, 46.72)]
    if (.not. approx_equal(add(add(c_vector1, c_vector2), c_vector3), add(c_vector1, add(c_vector2, c_vector3)))) error stop "Test failed: add: associative property (complex vectors)."

    r_matrix1 = reshape([57.58, 84.1, 78.9, -22.48], [2, 2])
    r_matrix2 = reshape([76.44, -68.19, -63.07, -9.35], [2, 2])
    r_matrix3 = reshape([75.33, -7.67, 79.69, -43.3], [2, 2])
    if (.not. approx_equal(add(add(r_matrix1, r_matrix2), r_matrix3), add(r_matrix1, add(r_matrix2, r_matrix3)))) error stop "Test failed: add: associative property (real matrices)."

    c_matrix1 = reshape([(59.8, 12.83), (99.89, 83.51), (33.85, 65.21), (56.24, 82.03)], [2, 2])
    c_matrix2 = reshape([(16.8, 36.78), (63.4, 86.5), (54.29, 0.2), (4.04, 89.59)], [2, 2])
    c_matrix3 = reshape([(0.21, 23.91), (42.04, 30.23), (22.11, 26.15), (32.61, 46.72)], [2, 2])
    if (.not. approx_equal(add(add(c_matrix1, c_matrix2), c_matrix3), add(c_matrix1, add(c_matrix2, c_matrix3)))) error stop "Test failed: add: associative property (complex matrices)."

    r_vector1 = [48.91, 26.73, -88.05, 6.26]
    r_vector2 = zero_vector(4)
    r_vector3 = r_vector1
    if (.not. approx_equal(add(r_vector1, r_vector2), r_vector3)) error stop "Test failed: add: additive identity (real vectors)."

    c_vector1 = [(69.6, 21.76), (93.81, 0.09), (42.55, 27.33), (49.03, 58.18)]
    c_vector2 = complex_zero_vector(4)
    c_vector3 = c_vector1
    if (.not. approx_equal(add(c_vector1, c_vector2), c_vector3)) error stop "Test failed: add: additive identity (complex vectors)."

    r_matrix1 = reshape([48.91, 26.73, -88.05, 6.26], [2, 2])
    r_matrix2 = zero_matrix(2)
    r_matrix3 = r_matrix1
    if (.not. approx_equal(add(r_matrix1, r_matrix2), r_matrix3)) error stop "Test failed: add: additive identity (real matrices)."

    c_matrix1 = reshape([(69.6, 21.76), (93.81, 0.09), (42.55, 27.33), (49.03, 58.18)], [2, 2])
    c_matrix2 = zero_matrix(2)
    c_matrix3 = c_matrix1
    if (.not. approx_equal(add(c_matrix1, c_matrix2), c_matrix3)) error stop "Test failed: add: additive identity (complex matrices)."

    r_vector1 = [59.19, 92.05, 91.22, 3.48, 89.43, 74.04]
    r_vector2 = [-59.19, -92.05, -91.22, -3.48, -89.43, -74.04]
    r_vector3 = zero_vector(6)
    if (.not. approx_equal(add(r_vector1, r_vector2), r_vector3)) error stop "Test failed: add: additive inverse (real vectors)."

    c_vector1 = [(49.74, 96.76), (33.95, 90.38), (24.64, 33.91), (52.34, 68.69), (81.44, 77.38), (18.57, 3.07)]
    c_vector2 = [(-49.74, -96.76), (-33.95, -90.38), (-24.64, -33.91), (-52.34, -68.69), (-81.44, -77.38), (-18.57, -3.07)]
    c_vector3 = complex_zero_vector(6)
    if (.not. approx_equal(add(c_vector1, c_vector2), c_vector3)) error stop "Test failed: add: additive inverse (complex vectors)."

    r_matrix1 = reshape([59.19, 92.05, 91.22, 3.48, 89.43, 74.04], [3, 2])
    r_matrix2 = reshape([-59.19, -92.05, -91.22, -3.48, -89.43, -74.04], [3, 2])
    r_matrix3 = zero_matrix(3, 2)
    if (.not. approx_equal(add(r_matrix1, r_matrix2), r_matrix3)) error stop "Test failed: add: additive inverse (real matrices)."

    c_matrix1 = reshape([(49.74, 96.76), (33.95, 90.38), (24.64, 33.91), (52.34, 68.69), (81.44, 77.38), (18.57, 3.07)], [3, 2])
    c_matrix2 = reshape([(-49.74, -96.76), (-33.95, -90.38), (-24.64, -33.91), (-52.34, -68.69), (-81.44, -77.38), (-18.57, -3.07)], [3, 2])
    c_matrix3 = complex_zero_matrix(3, 2)
    if (.not. approx_equal(add(c_matrix1, c_matrix2), c_matrix3)) error stop "Test failed: add: additive inverse (complex matrices)."
end subroutine test_add

pure subroutine test_are_equal()
    real, dimension(:), allocatable :: r_vector1
    real, dimension(:), allocatable :: r_vector2
    real, dimension(:,:), allocatable :: r_matrix1
    real, dimension(:,:), allocatable :: r_matrix2

    complex, dimension(:), allocatable :: c_vector1
    complex, dimension(:), allocatable :: c_vector2
    complex, dimension(:,:), allocatable :: c_matrix1
    complex, dimension(:,:), allocatable :: c_matrix2

    r_vector1 = zero_vector(5)
    r_vector2 = zero_vector(5)
    if (.not. are_equal(r_vector1, r_vector2)) error stop "Test failed: are_equal: zero vectors."

    r_matrix1 = zero_matrix(5)
    r_matrix2 = zero_matrix(5)
    if (.not. are_equal(r_matrix1, r_matrix2)) error stop "Test failed: are_equal: zero matrices."
    
    c_vector1 = complex_zero_vector(5)
    c_vector2 = complex_zero_vector(5)
    if (.not. are_equal(c_vector1, c_vector2)) error stop "Test failed: are_equal: complex zero vectors."

    c_matrix1 = complex_zero_matrix(5)
    c_matrix2 = complex_zero_matrix(5)
    if (.not. are_equal(c_matrix1, c_matrix2)) error stop "Test failed: are_equal: complex zero matrices."

    r_vector1 = [1, -2, -3, 4]
    r_vector2 = [1, -2, -3, 4]
    if (.not. are_equal(r_vector1, r_vector2)) error stop "Test failed: are_equal: small vectors."

    c_vector1 = [(1, 1), (-1, 4), (2, -3), (-1, 0)]
    c_vector2 = [(1, 1), (-1, 4), (2, -3), (-1, 0)]
    if (.not. are_equal(c_vector1, c_vector2)) error stop "Test failed: are_equal: small complex vectors."

    r_matrix1 = reshape([1, -2, -3, 4], [2, 2])
    r_matrix2 = reshape([1, -2, -3, 4], [2, 2])
    if (.not. are_equal(r_matrix1, r_matrix2)) error stop "Test failed: are_equal: small matrices."

    c_matrix1 = reshape([(1, 1), (-1, 4), (2, -3), (-1, 0)], [2, 2])
    c_matrix2 = reshape([(1, 1), (-1, 4), (2, -3), (-1, 0)], [2, 2])
    if (.not. are_equal(c_matrix1, c_matrix2)) error stop "Test failed: are_equal: small complex matrices."
end subroutine test_are_equal

pure subroutine test_angle_between()
end subroutine test_angle_between

pure subroutine test_cross()
end subroutine test_cross

pure subroutine test_dot()
end subroutine test_dot

pure subroutine test_identity()
    real, dimension(:,:), allocatable :: matrix

    matrix = reshape([1, 0, 0, 1], [2, 2])
    if (.not. are_equal(identity_matrix(2), matrix)) error stop "Test failed: test_identity: 2x2."
    matrix = reshape([1, 0, 0, 0, 1, 0, 0, 0, 1], [3, 3])
    if (.not. are_equal(identity_matrix(3), matrix)) error stop "Test failed: test_identity: 3x3."
    matrix = reshape([1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1, 0, 0, 0, 0, 1], [4, 4])
    if (.not. are_equal(identity_matrix(4), matrix)) error stop "Test failed: test_identity: 4x4."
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
    real, dimension(:), allocatable :: r_vector1
    real, dimension(:), allocatable :: r_vector2
    real, dimension(:), allocatable :: r_vector3
    real, dimension(:,:), allocatable :: r_matrix1
    real, dimension(:,:), allocatable :: r_matrix2
    real, dimension(:,:), allocatable :: r_matrix3

    complex, dimension(:), allocatable :: c_vector1
    complex, dimension(:), allocatable :: c_vector2
    complex, dimension(:), allocatable :: c_vector3
    complex, dimension(:,:), allocatable :: c_matrix1
    complex, dimension(:,:), allocatable :: c_matrix2
    complex, dimension(:,:), allocatable :: c_matrix3

    r_vector1 = [4.0, 5.0, 6.0]
    r_vector2 = [1.0, 2.0, 3.0]
    r_vector3 = [3.0, 3.0, 3.0]
    if (.not. approx_equal(subtract(r_vector1, r_vector2), r_vector3)) error stop "Test failed: subtract: small positive vectors."

    r_matrix1 = reshape([5.0, 6.0, 7.0, 8.0], [2, 2])
    r_matrix2 = reshape([1.0, 2.0, 3.0, 4.0], [2, 2])
    r_matrix3 = reshape([4.0, 4.0, 4.0, 4.0], [2, 2])
    if (.not. approx_equal(subtract(r_matrix1, r_matrix2), r_matrix3)) error stop "Test failed: subtract: small positive matrices."

    r_vector1 = [37.78, -95.2, -25.11, 79.58, 33.01]
    r_vector2 = [37.6, -84.04, 29.56, -1.53, -25.83]
    if (.not. approx_equal(subtract(r_vector1, r_vector2), -1 * subtract(r_vector2, r_vector1))) error stop "Test failed: subtract: anticommutative property (real vectors)."

    c_vector1 = [(17.38, 59.74), (30.51, 35.87), (79.41, 65.85), (64.14, 30.94)]
    c_vector2 = [(97.22, 51.51), (42.83, 64.6), (10.89, 44.22), (80.75, 34.0)]
    if (.not. approx_equal(subtract(c_vector1, c_vector2), -1 * subtract(c_vector2, c_vector1))) error stop "Test failed: subtract: anticommutative property (complex vectors)."

    r_matrix1 = reshape([37.78, -95.2, -25.11, 79.58, 33.01, 83.07], [2, 3])
    r_matrix2 = reshape([37.6, -84.04, 29.56, -1.53, -25.83, 15.33], [2, 3])
    if (.not. approx_equal(subtract(r_matrix1, r_matrix2), -1 * subtract(r_matrix2, r_matrix1))) error stop "Test failed: subtract: anticommutative property (real matrices)."

    c_matrix1 = reshape([(17.38, 59.74), (30.51, 35.87), (79.41, 65.85), (64.14, 30.94)], [2, 2])
    c_matrix2 = reshape([(97.22, 51.51), (42.83, 64.6), (10.89, 44.22), (80.75, 34.0)], [2, 2])
    if (.not. approx_equal(subtract(c_matrix1, c_matrix2), -1 * subtract(c_matrix2, c_matrix1))) error stop "Test failed: subtract: anticommutative property (complex matrices)."

    r_vector1 = [48.91, 26.73, -88.05, 6.26]
    r_vector2 = zero_vector(4)
    r_vector3 = r_vector1
    if (.not. approx_equal(subtract(r_vector1, r_vector2), r_vector3)) error stop "Test failed: subtract: additive identity (real vectors)."

    c_vector1 = [(69.6, 21.76), (93.81, 0.09), (42.55, 27.33), (49.03, 58.18)]
    c_vector2 = complex_zero_vector(4)
    c_vector3 = c_vector1
    if (.not. approx_equal(subtract(c_vector1, c_vector2), c_vector3)) error stop "Test failed: subtract: additive identity (complex vectors)."

    r_matrix1 = reshape([48.91, 26.73, -88.05, 6.26], [2, 2])
    r_matrix2 = zero_matrix(2)
    r_matrix3 = r_matrix1
    if (.not. approx_equal(subtract(r_matrix1, r_matrix2), r_matrix3)) error stop "Test failed: subtract: additive identity (real matrices)."

    c_matrix1 = reshape([(69.6, 21.76), (93.81, 0.09), (42.55, 27.33), (49.03, 58.18)], [2, 2])
    c_matrix2 = zero_matrix(2)
    c_matrix3 = c_matrix1
    if (.not. approx_equal(subtract(c_matrix1, c_matrix2), c_matrix3)) error stop "Test failed: subtract: additive identity (complex matrices)."

    r_vector1 = [59.19, 92.05, 91.22, 3.48, 89.43, 74.04]
    r_vector2 = [59.19, 92.05, 91.22, 3.48, 89.43, 74.04]
    r_vector3 = zero_vector(6)
    if (.not. approx_equal(subtract(r_vector1, r_vector2), r_vector3)) error stop "Test failed: subtract: additive inverse (real vectors)."

    c_vector1 = [(49.74, 96.76), (33.95, 90.38), (24.64, 33.91), (52.34, 68.69), (81.44, 77.38), (18.57, 3.07)]
    c_vector2 = [(49.74, 96.76), (33.95, 90.38), (24.64, 33.91), (52.34, 68.69), (81.44, 77.38), (18.57, 3.07)]
    c_vector3 = complex_zero_vector(6)
    if (.not. approx_equal(subtract(c_vector1, c_vector2), c_vector3)) error stop "Test failed: subtract: additive inverse (complex vectors)."

    r_matrix1 = reshape([59.19, 92.05, 91.22, 3.48, 89.43, 74.04], [3, 2])
    r_matrix2 = reshape([59.19, 92.05, 91.22, 3.48, 89.43, 74.04], [3, 2])
    r_matrix3 = zero_matrix(3, 2)
    if (.not. approx_equal(subtract(r_matrix1, r_matrix2), r_matrix3)) error stop "Test failed: subtract: additive inverse (real matrices)."

    c_matrix1 = reshape([(49.74, 96.76), (33.95, 90.38), (24.64, 33.91), (52.34, 68.69), (81.44, 77.38), (18.57, 3.07)], [3, 2])
    c_matrix2 = reshape([(49.74, 96.76), (33.95, 90.38), (24.64, 33.91), (52.34, 68.69), (81.44, 77.38), (18.57, 3.07)], [3, 2])
    c_matrix3 = complex_zero_matrix(3, 2)
    if (.not. approx_equal(subtract(c_matrix1, c_matrix2), c_matrix3)) error stop "Test failed: subtract: additive inverse (complex matrices)."
end subroutine test_subtract

pure subroutine test_transpose()
end subroutine test_transpose

pure subroutine test_zero()
    real, dimension(:), allocatable :: r_vector
    real, dimension(:,:), allocatable :: r_matrix
    complex, dimension(:), allocatable :: c_vector
    complex, dimension(:,:), allocatable :: c_matrix

    r_vector = [0, 0]
    if (.not. are_equal(zero_vector(2), r_vector)) error stop "Test failed: zero: small real vector."
    c_vector = [(0, 0), (0, 0)]
    if (.not. are_equal(complex_zero_vector(2), c_vector)) error stop "Test failed: zero: small complex vector."
    r_vector = [0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0]
    if (.not. are_equal(zero_vector(16), r_vector)) error stop "Test failed: zero: large real vector."
    r_matrix = reshape([0, 0, 0, 0], [2, 2])
    if (.not. are_equal(zero_matrix(2), r_matrix)) error stop "Test failed: zero: small real matrix."
    c_matrix = reshape([(0, 0), (0, 0), (0, 0), (0, 0)], [2, 2])
    if (.not. are_equal(zero_matrix(2), r_matrix)) error stop "Test failed: zero: small complex matrix."
    r_matrix = reshape([0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0], [3, 5])
    if (.not. are_equal(zero_matrix(3, 5), r_matrix)) error stop "Test failed: zero: nonsquare real matrix."
    c_matrix = reshape([(0, 0), (0, 0), (0, 0), (0, 0), (0, 0), (0, 0), (0, 0), (0, 0), (0, 0), (0, 0), (0, 0), (0, 0), (0, 0), (0, 0), (0, 0)], [5, 3])
    if (.not. are_equal(complex_zero_matrix(5, 3), c_matrix)) error stop "Test failed: zero: nonsquare complex matrix."
    r_matrix = reshape([0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0], [8, 8])
    if (.not. are_equal(zero_matrix(8), r_matrix)) error stop "Test failed: zero: large real matrix."
end subroutine test_zero

end module test_basic_ops_m

program test_basic_ops
    use test_basic_ops_m
    implicit none

    call test_add()
    call test_are_equal()
    call test_identity()
    call test_subtract()
    call test_zero()

end program test_basic_ops
