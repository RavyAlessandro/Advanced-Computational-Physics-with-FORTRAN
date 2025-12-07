PROGRAM PencariAkarNumerik
  IMPLICIT NONE
  INTEGER, PARAMETER :: dpr = KIND(1.0D0)
  INTEGER :: i, pilihan, iterasi
  REAL(dpr) :: akar, toleransi, kesalahan_relatif, batas_kiri, batas_kanan, tebakan_awal
  REAL(dpr), DIMENSION(14000) :: x, y ! Menggunakan 14000 elemen untuk rentang -700 < x < 700

  ! Program utama

  ! Memplot fungsi yang ingin dicari akarnya
  DO i = 1, 14000
    x(i) = -700.0 + (i - 1) * 0.1 ! Mengisi x dengan dengan interval 0.1
    y(i) = fungsi(x(i))
  END DO
  CALL plot(x, y)

  ! USER memilih metode yang akan digunakan untuk mencari akar fungsi
  WRITE(*,*) 'Mencari Akar dari Fungsi: y = x + 1.5 - exp(0.01*x)'
  WRITE(*,*) 'Pilih Metode Yang Ingin Digunakan:'
  WRITE(*,*) '1. Metode Bisection'
  WRITE(*,*) '2. Metode False Position'
  WRITE(*,*) '3. Metode Newton-Raphson'
  WRITE(*,*) '4. Metode Secant'
  WRITE(*,*) 'Silakan ketik nomornya saja'
  READ(*,*) pilihan

  SELECT CASE (pilihan)
  CASE (1)
    ! Metode Bisection
    WRITE(*,*) 'Masukkan Dua Batas Awal:'
    READ(*,*) batas_kiri, batas_kanan
    WRITE(*,*) 'Masukkan Nilai Toleransi yang Diinginkan:'
    READ(*,*) toleransi
    CALL MetodeBisection(batas_kiri, batas_kanan, toleransi, akar, iterasi, kesalahan_relatif)

  CASE (2)
    ! Metode False Position
    WRITE(*,*) 'Masukkan Dua Batas Awal:'
    READ(*,*) batas_kiri, batas_kanan
    WRITE(*,*) 'Masukkan Nilai Toleransi yang Diinginkan:'
    READ(*,*) toleransi
    CALL MetodeFalsePosition(batas_kiri, batas_kanan, toleransi, akar, iterasi, kesalahan_relatif)

  CASE (3)
    ! Metode Newton-Raphson
    WRITE(*,*) 'Masukkan Tebakan Awal untuk Akar:'
    READ(*,*) tebakan_awal
    WRITE(*,*) 'Masukkan Nilai Toleransi yang Diinginkan:'
    READ(*,*) toleransi
    CALL MetodeNewtonRaphson(tebakan_awal, toleransi, akar, iterasi, kesalahan_relatif)

  CASE (4)
    ! Metode Secant
    WRITE(*,*) 'Masukkan Dua Batas Awal:'
    READ(*,*) batas_kiri, batas_kanan
    WRITE(*,*) 'Masukkan Nilai Toleransi yang Diinginkan:'
    READ(*,*) toleransi
    CALL MetodeSecant(batas_kiri, batas_kanan, toleransi, akar, iterasi, kesalahan_relatif)

  CASE DEFAULT
    ! USER memasukkan nomor yang salah
    WRITE(*,*) 'Pilihan metode tidak valid.'
    GOTO 99

  END SELECT

  ! Menampilkan hasil pencarian akar
  WRITE(*,*) 'Akar yang Ditemukan     =', akar
  WRITE(*,*) 'Nilai fungsi            =', fungsi(akar)
  WRITE(*,*) 'Kesalahan Relatif       =', kesalahan_relatif
  WRITE(*,*) 'Jumlah Iterasi          =', iterasi

  99 CONTINUE
  STOP

 CONTAINS

  ! Subroutine untuk metode Bisection
  SUBROUTINE MetodeBisection(a_in, b_in, toleransi, akar, iterasi, kesalahan_relatif)
    REAL(dpr), INTENT(IN) :: a_in, b_in, toleransi
    REAL(dpr), INTENT(OUT) :: akar, kesalahan_relatif
    INTEGER, INTENT(OUT) :: iterasi

    REAL(dpr) :: a, b, fa, fb, fc, c

    ! Salin argumen ke variabel lokal
    a = a_in
    b = b_in

    iterasi = 0
    fa = Fungsi(a)
    fb = Fungsi(b)

    DO
      c = (a + b) / 2.0
      fc = Fungsi(c)

      iterasi = iterasi + 1

      IF (ABS(fc) < toleransi) THEN
        akar = c
        kesalahan_relatif = ABS(fc)
        EXIT
      END IF

      IF (SIGN(fc, fa) /= fc) THEN
        b = c
        fb = fc
       ELSE
        a = c
        fa = fc
      END IF

      IF (iterasi > 1000) THEN
        WRITE(*,*) 'Konvergensi tidak tercapai setelah 1000 iterasi.'
        EXIT
      END IF
    END DO
    RETURN
  END SUBROUTINE MetodeBisection

  ! Subroutine untuk metode False Position
  SUBROUTINE MetodeFalsePosition(a_in, b_in, toleransi, akar, iterasi, kesalahan_relatif)
    REAL(dpr), INTENT(IN) :: a_in, b_in, toleransi
    REAL(dpr), INTENT(OUT) :: akar, kesalahan_relatif
    INTEGER, INTENT(OUT) :: iterasi

    REAL(dpr) :: a, b, fa, fb, fc, c

    ! Salin argumen ke variabel lokal
    a = a_in
    b = b_in

    iterasi = 0
    fa = Fungsi(a)
    fb = Fungsi(b)

    DO
      c = a - fa*(b - a) / (fb - fa)
      fc = Fungsi(c)

      iterasi = iterasi + 1

      IF (ABS(fc) < toleransi) THEN
        akar = c
        kesalahan_relatif = ABS(fc)
        EXIT
      END IF

      IF (SIGN(fc, fa) /= fc) THEN
        b = c
        fb = fc
       ELSE
        a = c
        fa = fc
      END IF

      IF (iterasi > 1000) THEN
        WRITE(*,*) 'Konvergensi tidak tercapai setelah 1000 iterasi.'
        EXIT
      END IF
    END DO
    RETURN
  END SUBROUTINE MetodeFalsePosition

  ! Subroutine untuk metode Newton-Raphson
  SUBROUTINE MetodeNewtonRaphson(tebakan_awal, toleransi, akar, iterasi, kesalahan_relatif)
    REAL(dpr), INTENT(IN) :: tebakan_awal, toleransi
    REAL(dpr), INTENT(OUT) :: akar, kesalahan_relatif
    INTEGER, INTENT(OUT) :: iterasi

    REAL(dpr) :: x, fx, dfx

    x = tebakan_awal
    iterasi = 0

    DO
      fx = Fungsi(x)
      dfx = TurunanFungsi(x)

      x = x - fx / dfx

      iterasi = iterasi + 1

      IF (ABS(fx) < toleransi) THEN
        akar = x
        kesalahan_relatif = ABS(fx)
        EXIT
      END IF

      IF (iterasi > 1000) THEN
        WRITE(*,*) 'Konvergensi tidak tercapai setelah 1000 iterasi.'
        EXIT
      END IF
    END DO
    RETURN
  END SUBROUTINE MetodeNewtonRaphson

  ! Subroutine untuk metode Secant
  SUBROUTINE MetodeSecant(a, b, toleransi, akar, iterasi, kesalahan_relatif)
    REAL(dpr), INTENT(IN) :: a, b, toleransi
    REAL(dpr), INTENT(OUT) :: akar, kesalahan_relatif
    INTEGER, INTENT(OUT) :: iterasi

    REAL(dpr) :: x0, x1, f0, f1

    x0 = a
    x1 = b
    f0 = Fungsi(x0)
    f1 = Fungsi(x1)

    iterasi = 0

    DO
      akar = x1 - f1*(x1 - x0) / (f1 - f0)
      kesalahan_relatif = ABS(Fungsi(akar))

      iterasi = iterasi + 1

      IF (kesalahan_relatif < toleransi) THEN
        EXIT
      END IF

      x0 = x1
      f0 = f1
      x1 = akar
      f1 = Fungsi(x1)

      IF (iterasi > 1000) THEN
        WRITE(*,*) 'Konvergensi tidak tercapai setelah 1000 iterasi.'
        EXIT
      END IF
    END DO
    RETURN
  END SUBROUTINE MetodeSecant

  ! Subroutine untuk memplot grafik
  SUBROUTINE plot(x, y)
    IMPLICIT NONE
    REAL(dpr), DIMENSION(14000) :: x, y

    ! Menulis Data pada file eksternal data.dat
    OPEN(1, FILE = 'data.dat', STATUS = 'UNKNOWN')
    DO i = 1, 14000
      WRITE(1,*) x(i), y(i)
    END DO
    CLOSE(1)

    ! Menciptakan script untuk gnuplot
    OPEN(2, FILE = 'plot_script.gp', STATUS = 'UNKNOWN')
    WRITE(2,*) "set xlabel 'x'"
    WRITE(2,*) "set ylabel 'y'"
    WRITE(2,*) "set title 'Grafik y = x + 1.5 - exp(0.01*x)'"
    WRITE(2,*) "set grid xtics"
    WRITE(2,*) "set grid ytics"
    WRITE(2,*) "set title 'Grafik y = x + 1.5 - exp(0.01*x)'"
    WRITE(2,*) "plot 'data.dat' with lines"
    CLOSE(2)

    ! Memanggil Gnuplot untuk mengeksekusi command
    CALL SYSTEM('gnuplot -p plot_script.gp')
    RETURN
  END SUBROUTINE plot

  ! Mendefinisikan fungsi yang ingin dicari akarnya
  FUNCTION fungsi(x) RESULT (y)
    IMPLICIT NONE
    REAL(dpr), INTENT(IN) :: x
    REAL(dpr) :: y

    y = x + 1.5 - exp(0.01 * x)
    RETURN
  END FUNCTION fungsi

  ! Mendefinisikan turunan pertama dari fungsi yang ingin dicari akarnya
  FUNCTION turunanfungsi(x) RESULT (y)
    IMPLICIT NONE
    REAL(dpr), INTENT(IN) :: x
    REAL(dpr) :: y

    y = 1 - 0.01 * exp(0.01 * x)
    RETURN
  END FUNCTION turunanfungsi

END PROGRAM PencariAkarNumerik