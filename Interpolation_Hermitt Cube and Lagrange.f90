PROGRAM Interpolation
!Program melakukan interpolasi data di catatan halaman 78 
    IMPLICIT NONE
    INTEGER, PARAMETER :: dpr = KIND(1.0D0)
    INTEGER :: i, n, pilihan
    CHARACTER(len=100) :: input_file, output_file

    REAL(dpr), DIMENSION(:,:), ALLOCATABLE :: data
    REAL(dpr), DIMENSION(:), ALLOCATABLE :: x, y, result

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
    WRITE(*,*) '2. Hermite Kubik'
    READ(*,*) pilihan

    ! Membaca jumlah titik yang akan digunakan
    WRITE(*,*) 'Masukkan jumlah titik yang ingin digunakan (1 -', n, '):'
    READ(*,*) i

    IF (i > n) THEN
        WRITE(*,*) 'Jumlah titik yang diminta melebihi jumlah titik dalam file input.'
        STOP
    END IF
    
    ! Menyiapkan data yang akan digunakan untuk interpolasi
    ALLOCATE(x(n), y(n), result(n))
    x(:) = data(1, 1:n)
    y(:) = data(2, 1:n)

    ! Melakukan interpolasi sesuai dengan pilihan pengguna
    IF (pilihan == 1) THEN
        CALL LagrangeInterpolation(x, y, result, n)
    ELSEIF (pilihan == 2) THEN
        CALL HermiteCubicInterpolation(x, y, result, n)
    ELSE
        WRITE(*,*) 'Pilihan metode tidak valid.'
        STOP
    END IF

    ! Menyimpan hasil interpolasi ke file output
    WRITE(*,*) 'Masukkan nama file output:'
    READ(*,*) output_file

    OPEN(20, FILE=output_file, STATUS='replace', ACTION='write')
    ! # digunakan agar mempermudah pembacaan file output oleh gnuplot untuk plot grafik
    WRITE(20, *) '#Interpolasi menggunakan metode:', pilihan
    WRITE(20, *) '#Jumlah titik yang digunakan:', n
    WRITE(20, *) '#X   Y_Interpolasi'
    DO i = 1, n
        WRITE(20, *) x(i), result(i)
    END DO
    CLOSE(20)

    DEALLOCATE(data, x, y, result)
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

SUBROUTINE HermiteCubicInterpolation(x, y, result, n)
    IMPLICIT NONE
    INTEGER, INTENT(IN) :: n
    REAL(dpr), DIMENSION(:), INTENT(IN) :: x, y
    REAL(dpr), DIMENSION(:), INTENT(OUT) :: result
    INTEGER :: i, j
    REAL(dpr), DIMENSION(n) :: h, t, t2, t3

    DO j = 1, n
        result(j) = 0.0D0
    END DO

    DO i = 1, n-1
        h = x(i + 1) - x(i)
        t = (x - x(i)) / h
        t2 = t * t
        t3 = t2 * t

        DO j = 1, n
            IF (x(i) <= x(j) .AND. x(j) <= x(i + 1)) THEN
                result(j) = result(j) + (2 * t3(j) - 3 * t2(j) + 1) * y(i) &
                            + (-2 * t3(j) + 3 * t2(j)) * y(i + 1) &
                            + (t3(j) - 2 * t2(j) + t(j)) * y(i) * h(j) &
                            + (t3(j) - t2(j)) * y(i + 1) * h(j)
            END IF
        END DO
    END DO
    RETURN
END SUBROUTINE HermiteCubicInterpolation










END PROGRAM Interpolation
