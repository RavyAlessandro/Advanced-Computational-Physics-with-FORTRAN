PROGRAM EliminasiGauss_dekomposisiLU

  ! Program ini mencari solusi sistem persaman linier pada catatan metodenumerik_04 halaman 43

  IMPLICIT NONE
  INTEGER, PARAMETER :: dpr = KIND(1.0D0) ! Jenis data presisi ganda (double precision)
  INTEGER, PARAMETER :: n = 4
  INTEGER :: i, j, pilihan
  REAL(dpr), DIMENSION(n, n) :: A
  REAL(dpr), DIMENSION(n) :: B, x
  
  ! Membaca matriks A dari file
  OPEN(unit=10, file='matriks_A.txt', status='old') 
  DO i = 1, n
    READ(10,*) (A(i, j), j=1, n) 
  END DO
  CLOSE(10) 

  ! Membaca vektor B dari file
  open(unit=11, file='vektor_B.txt', status='old')
  READ(11,*) B
  CLOSE(11)

  ! Menampilkan pilihan metode
  WRITE(*,*) 'Pilih metode:'
  WRITE(*,*) '1. Eliminasi Gauss'
  WRITE(*,*) '2. Dekomposisi LU'
  WRITE(*,*) 'Silakan ketik nomornya saja'
  READ(*,*) pilihan

  ! Menyelesaikan sistem persamaan linear berdasarkan pilihan
  IF (pilihan == 1) THEN
    CALL EliminasiGauss(A, B, x)
  ELSEIF (pilihan == 2) THEN
    CALL DekomposisiLU(A, B, x)
  ELSE
    WRITE(*,*) 'Metode yang dipilih tidak valid.'
    STOP
  END IF

  ! Menyimpan hasil solusi ke file
  OPEN(unit=12, file='solusi_x.txt', status='replace')
  WRITE(12,*) x
  CLOSE(12)

  ! Menampilkan hasil solusi pada  layar
  WRITE(*,*) 'Solusi sistem persamaan linear:'
  DO i = 1, n
    WRITE(*,*) "X(",i,')=', x(i)
  END DO

  STOP

 CONTAINS

  ! Subroutine untuk metode Eliminasi Gauss
  SUBROUTINE EliminasiGauss(A, B, x)
    
    IMPLICIT NONE
    REAL(dpr), DIMENSION(n, n), INTENT(INOUT) :: A
    REAL(dpr), DIMENSION(n), INTENT(INOUT) :: B, x
    REAL(dpr) :: elemen_pembagi
    INTEGER :: i, j, k

    ! Triangulasi matriks A
    DO k = 1, n-1
      IF (A(k, k) == 0.0d0) THEN
        ! Jika elemen diagonal nol, tukar baris tersebut dengan baris di bawahnya
        DO i = k+1, n
          IF (A(i, k) /= 0.0d0) THEN
            CALL TukarBaris(A, B, i, k)
            EXIT
          END IF
        END DO
      END IF

      DO i = k+1, n
        elemen_pembagi = A(i, k) / A(k, k)
        DO j = k+1, n
          A(i, j) = A(i, j) - elemen_pembagi*A(k, j)
        END DO
        B(i) = B(i) - elemen_pembagi*B(k)
      END DO
    END DO

    ! Substitusi Mundur
    x(n) = B(n) / A(n, n)
    DO i = n-1, 1, -1
      x(i) = B(i)
      DO j = i+1, n
        x(i) = x(i) - A(i, j)*x(j)
      END DO
      x(i) = x(i) / A(i, i)
    END DO

    RETURN

  END SUBROUTINE EliminasiGauss

  ! Subroutine untuk metode Dekomposisi LU
    SUBROUTINE DekomposisiLU(A, B, x)

    IMPLICIT NONE
    REAL(dpr), DIMENSION(n, n), INTENT(INOUT) :: A
    REAL(dpr), DIMENSION(n), INTENT(INOUT) :: B, x
    REAL(dpr) :: jumlah_suku, nilai_maks
    INTEGER :: i, j, k, baris_utama

    ! Triangulasi matriks A 
    DO k = 1, n
      ! Mencari baris dengan elemen diagonal terbesar di bawahnya
      nilai_maks = 0.0d0
      DO i = k, n
        IF (ABS(A(i, k)) > nilai_maks) THEN
          nilai_maks = ABS(A(i, k))
          baris_utama = i
        END IF
      END DO

      ! Tukar baris saat ini dengan baris utama
      IF (baris_utama /= k) THEN
        CALL TukarBaris(A, B, k, baris_utama)
      END IF

      ! Melakukan dekomposisi LU
      DO i = k+1, n
        A(i, k) = A(i, k) / A(k, k)
        DO j = k+1, n
          A(i, j) = A(i, j) - A(i, k)*A(k, j)
        END DO
      END DO
    END DO

    ! Solusi Ly = B (substitusi maju)
    x(1) = B(1)
    DO i = 2, n
      jumlah_suku = 0.0d0
      DO j = 1, i-1
        jumlah_suku = jumlah_suku + A(i, j)*x(j)
      END DO
      x(i) = B(i) - jumlah_suku
    END DO

    ! Solusi Ux = y (substitusi mundur)
    x(n) = x(n) / A(n, n)
    DO i = n-1, 1, -1
      jumlah_suku = 0.0d0
      DO j = i+1, n
        jumlah_suku = jumlah_suku + A(i, j)*x(j)
      END DO
      x(i) = (x(i) - jumlah_suku) / A(i, i)
    END DO

    RETURN

  END SUBROUTINE DekomposisiLU

  ! Subroutine untuk penukaran baris
  SUBROUTINE TukarBaris(A, B, baris1, baris2)

    IMPLICIT NONE
    REAL(dpr), DIMENSION(n, n), INTENT(INOUT) :: A
    REAL(dpr), DIMENSION(n), INTENT(INOUT) :: B
    REAL(dpr) :: sementara
    INTEGER, INTENT(IN) :: baris1, baris2

    DO j = 1, n
      sementara = A(baris1, j)
      A(baris1, j) = A(baris2, j)
      A(baris2, j) = sementara
    END DO

    sementara = B(baris1)
    B(baris1) = B(baris2)
    B(baris2) = sementara

    RETURN

  END SUBROUTINE TukarBaris

END PROGRAM EliminasiGauss_DekomposisiLU