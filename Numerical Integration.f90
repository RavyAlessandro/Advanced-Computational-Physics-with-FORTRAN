PROGRAM NumericalIntegration
    IMPLICIT NONE
    INTEGER, PARAMETER :: dpr = KIND(1.0D0)
    INTEGER :: n, i, pilihan
    CHARACTER(len=100) :: input_file, output_file
    REAL(dpr), DIMENSION(:,:), ALLOCATABLE :: data
    REAL(dpr), DIMENSION(:), ALLOCATABLE :: x, y, result, integral_result
    REAL(dpr) :: a, b, h, integral

    ! Membaca nama file input dari pengguna
    WRITE(*,*) 'Masukkan nama file input:'
    READ(*,*) input_file

    ! Membaca data dari file
    OPEN(10, FILE=input_file, STATUS='old', ACTION='read')
    READ(10, *) n
    IF (n <= 0) THEN
        WRITE(*,*) 'Jumlah titik tidak valid.'
        STOP
    END IF
    ALLOCATE(data(2, n))
    DO i = 1, n
        READ(10, *) data(1, i), data(2, i)
    END DO
    CLOSE(10)

    ! Membaca pilihan metode interpolasi
    WRITE(*,*) 'Pilih metode interpolasi:'
    WRITE(*,*) '1. Lagrange'
    READ(*,*) pilihan

    ! Membaca batas integral
    WRITE(*,*) 'Masukkan batas bawah integral (a):'
    READ(*,*) a
    WRITE(*,*) 'Masukkan batas atas integral (b):'
    READ(*,*) b

    ! Membaca jumlah titik yang akan digunakan
    WRITE(*,*) 'Masukkan jumlah titik yang ingin digunakan (1 -', n, '):'
    READ(*,*) i

    ! Menyiapkan data yang akan digunakan untuk interpolasi
    IF (i > n) THEN
        WRITE(*,*) 'Jumlah titik yang diminta melebihi jumlah titik dalam file input.'
        STOP
    END IF

    ALLOCATE(x(i), y(i), result(i), integral_result(i))
    x(:) = data(1, 1:i)
    y(:) = data(2, 1:i)

    ! Melakukan interpolasi sesuai dengan pilihan pengguna
    IF (pilihan == 1) THEN
        CALL LagrangeInterpolation(x, y, result, i)
    ELSE
        WRITE(*,*) 'Pilihan metode tidak valid.'
        STOP
    END IF

    ! Menghitung integral menggunakan metode Simpson
    CALL SimpsonIntegration(x, y, integral, i)

    ! Menyimpan hasil integral ke file output
    WRITE(*,*) 'Masukkan nama file output:'
    READ(*,*) output_file
    
    OPEN(20, FILE=output_file, STATUS='replace', ACTION='write')
    WRITE(20, *) '#Integral menggunakan metode Simpson:'
    WRITE(20, *) integral
    CLOSE(20)
    DEALLOCATE(data, x, y, result, integral_result)
    STOP

CONTAINS

    SUBROUTINE LagrangeInterpolation(x, y, result, n)
        IMPLICIT NONE
        INTEGER, INTENT(IN) :: n
        REAL(dpr), DIMENSION(:), INTENT(IN) :: x, y
        REAL(dpr), DIMENSION(:), INTENT(OUT) :: result
        INTEGER :: i, j, k
        REAL(dpr) :: term

        DO i = 1, n
            result(i) = 0.0D0
            DO j = 1, n
                IF (i /= j) THEN
                    term = 1.0D0
                    DO k = 1, n
                        IF (k /= i .AND. k /= j) THEN
                            term = term * (x(i) - x(k)) / (x(j) - x(k))
                        END IF
                    END DO
                    result(i) = result(i) + term * y(j)
                END IF
            END DO
        END DO
        RETURN
    END SUBROUTINE LagrangeInterpolation

    SUBROUTINE SimpsonIntegration(x, y, integral, n)
        IMPLICIT NONE
        INTEGER, INTENT(IN) :: n
        REAL(dpr), DIMENSION(:), INTENT(IN) :: x, y
        REAL(dpr), INTENT(OUT) :: integral
        INTEGER :: i
        REAL(dpr) :: h

        integral = 0.0D0
        DO i = 1, n-1, 2
            h = (x(i + 2) - x(i)) / 6.0D0
            integral = integral + (y(i) + 4.0D0 * y(i + 1) + y(i + 2)) * h
        END DO
    END SUBROUTINE SimpsonIntegration

END PROGRAM NumericalIntegration
