PROGRAM leastsquare
    IMPLICIT NONE
    INTEGER, PARAMETER :: dpr = KIND(1.0D0)
    INTEGER :: i, orde, jumlah_data
    REAL(dpr), DIMENSION(:), ALLOCATABLE :: x, y
    REAL(dpr), DIMENSION(:), ALLOCATABLE :: koefisien

    ! Membaca data dari file input
    OPEN(1, FILE = 'input.txt', STATUS = 'UNKNOWN')

    jumlah_data = 0
    DO
        READ(1, *, IOSTAT = i)
        IF (i /= 0) THEN
            EXIT
        END IF
        jumlah_data = jumlah_data + 1
    END DO

    IF (jumlah_data < 1) THEN
        WRITE(*,*) 'Tidak ada data yang terbaca dari file input'
        STOP
    END IF

    ALLOCATE(x(jumlah_data), y(jumlah_data))

    REWIND(1)

    DO i = 1, jumlah_data
        READ(1, *) x(i), y(i)
    END DO

    CLOSE(1)

    WRITE(*,*) 'Masukkan orde dari polinomial yang diinginkan'
    READ(*,*) orde

    IF (orde < 1) THEN
        WRITE(*,*) "Orde harus lebih besar dari 0"
        STOP
    END IF

    ALLOCATE(koefisien(0:orde))

    CALL fittingKuadratTerkecil(x, y, orde, koefisien, jumlah_data)

    ! Menulis koefisien ke layar
    WRITE(*,*) 'Koefisien hasil perhitungan:'
    DO i = 0, orde
        WRITE(*, *) 'a', i, koefisien(i)
    END DO

    ! Menyimpan koefisien ke file output.txt
    OPEN(2, FILE = 'output.txt', STATUS = 'UNKNOWN')
    DO i = 0, orde
        WRITE(2, *) koefisien(i)
    END DO
    CLOSE(2)
    
    ! Himbauan tambahan untuk user
    WRITE(*,*) 'Jika program ingin digunakan kembali dengan memilih orde polinomial yang berbeda,'
    WRITE(*,*) 'Silakan ubah nama file output yang diperoleh agar tidak berimpit.'

    STOP
CONTAINS

    SUBROUTINE fittingKuadratTerkecil(x_data, y_data, orde, koefisien, jumlah)
        IMPLICIT NONE
        INTEGER :: i, j, k, orde, jumlah
        REAL(dpr), DIMENSION(:) :: x_data, y_data
        REAL(dpr), DIMENSION(0:orde, 0:orde) :: matriks_koefisien
        REAL(dpr), DIMENSION(0:orde) :: koefisien, konstanta
        REAL(dpr), DIMENSION(:), ALLOCATABLE :: solusi

        ALLOCATE(solusi(orde+1))

        DO k = 0, orde
            DO j = 0, orde
                matriks_koefisien(k, j) = SUM(x_data ** (j + k))
            END DO
        END DO

        DO k = 0, orde
            konstanta(k) = SUM(y_data * (x_data**k))
        END DO

        ! Solusi sistem persamaan linear dengan metode eliminasi Gauss
        CALL eliminasiGauss(matriks_koefisien, konstanta, solusi, orde)

        ! Menampilkan koefisien polinomial
        koefisien = solusi

        DEALLOCATE(solusi)
    END SUBROUTINE fittingKuadratTerkecil

    SUBROUTINE eliminasiGauss(A, B, solusi, orde)
        IMPLICIT NONE
        REAL(dpr), DIMENSION(0:orde, 0:orde), INTENT(INOUT) :: A
        REAL(dpr), DIMENSION(0:orde), INTENT(INOUT) :: B, solusi
        INTEGER, INTENT(IN) :: orde
        INTEGER :: i, j, k
        REAL(dpr) :: elemen_pembagi

        DO k = 0, orde-1
            IF (A(k, k) == 0.0d0) THEN
                DO i = k+1, orde
                    IF (A(i, k) /= 0.0d0) THEN
                        CALL TukarBaris(A, B, i, k)
                        EXIT
                    END IF
                END DO
            END IF

            DO i = k+1, orde
                elemen_pembagi = A(i, k) / A(k, k)
                DO j = k+1, orde
                    A(i, j) = A(i, j) - elemen_pembagi*A(k, j)
                END DO
                B(i) = B(i) - elemen_pembagi*B(k)
            END DO
        END DO

        solusi(orde) = B(orde) / A(orde, orde)
        DO i = orde-1, 0, -1
            solusi(i) = B(i)
            DO j = i+1, orde
                solusi(i) = solusi(i) - A(i, j)*solusi(j)
            END DO
            solusi(i) = solusi(i) / A(i, i)
        END DO
    END SUBROUTINE eliminasiGauss

    SUBROUTINE TukarBaris(A, B, baris1, baris2)
        IMPLICIT NONE
        REAL(dpr), DIMENSION(:,:), INTENT(INOUT) :: A
        REAL(dpr), DIMENSION(:), INTENT(INOUT) :: B
        INTEGER, INTENT(IN) :: baris1, baris2
        INTEGER :: j
        REAL(dpr) :: sementara

        DO j = 1, SIZE(B)
            sementara = A(baris1, j)
            A(baris1, j) = A(baris2, j)
            A(baris2, j) = sementara
        END DO

        sementara = B(baris1)
        B(baris1) = B(baris2)
        B(baris2) = sementara
    END SUBROUTINE TukarBaris

END PROGRAM leastsquare
