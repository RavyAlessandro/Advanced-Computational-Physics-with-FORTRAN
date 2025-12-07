PROGRAM PR01_FKL_Ravy
    ! Mendefinisikan Variabel Awal
    IMPLICIT NONE

    INTEGER :: i 
    INTEGER :: pilihan
    INTEGER, PARAMETER :: n = 10 ! Jumlah Data
    INTEGER, PARAMETER :: dpr = KIND(1.0D0) ! Presisi Ganda

    REAL(dpr), DIMENSION(n) :: data, data_asc, data_desc
    REAL(dpr), DIMENSION(2) :: min_max, hasil_operasi

    ! Mengambil Nilai Data Dari File
    OPEN(1, FILE = 'inputdata.txt', STATUS = 'OLD')

    READ(1,*) (data(i), i = 1, n)

    CLOSE(1)

    ! Menanyakan USER apakah ingin mencari nilai terkecil atau terbesar
    WRITE(*,*) 'Apakah Anda Ingin Mencari Nilai Terkecil atau Terbesar dari data pada input?'
    WRITE(*,*) '1. Nilai Terkecil'
    WRITE(*,*) '2. Nilai Terbesar'
    
    ! Meminta pilihan USER
    READ(*,*) pilihan

    ! Menentukan nilai terkecil atau terbesar menggunakan subroutine cari_min_max
    CALL cari_min_max(data, min_max)

    ! Menampilkan nilai terkecil atau terbesar sesuai pilihan USER
    IF (pilihan == 1) THEN
        WRITE(*,*) 'Nilai Terkecil Adalah =', min_max(1)
    ELSEIF (pilihan == 2) THEN
        WRITE(*,*) 'Nilai Terbesar Adalah =', min_max(2)
    ELSE
        WRITE(*,*) 'Pilihan tidak valid.'
    ENDIF

    ! Menanyakan USER apakah ingin menghitung perkalian atau penjumlahan dari 10 data tersebut
    WRITE(*,*) 'Apakah Anda Ingin Menghitung Perkalian atau Penjumlahan dari 10 data tersebut?'
    WRITE(*,*) '1. Perkalian'
    WRITE(*,*) '2. Penjumlahan'

    ! Meminta pilihan USER
    READ(*,*) pilihan

    ! Melakukan perkalian dan penjumlahan menggunakan fungsi hitung_operasi
    CALL hitung_operasi(data, hasil_operasi)

    ! Menampilkan hasil perkalian atau penjumlahan sesuai pilihan USER
    IF (pilihan == 1) THEN
        WRITE(*,*) 'Hasil Perkalian adalah =', hasil_operasi(2)
    ELSEIF (pilihan == 2) THEN
        WRITE(*,*) 'Hasil Penjumlahan adalah =', hasil_operasi(1)
    ELSE
        WRITE(*,*) 'Pilihan tidak valid.'
    ENDIF

    ! Menanyakan ke USER apakah ingin mengurutkan data secara naik atau turun
    WRITE(*,*) 'Apakah Anda Ingin Mengurutkan data? Tentukan pilihan sebagai berikut:'
    WRITE(*,*) '1. Urut Naik'
    WRITE(*,*) '2. Urut Turun'

    ! Meminta pilihan USER
    READ(*,*) pilihan

    ! Mengurutkan data sesuai pilihan USER
    CALL urutkan_data(data, data_asc, data_desc)

    ! Menampilkan hasil pengurutan
    IF (pilihan == 1) THEN
        WRITE(*,*) 'Hasil Pengurutan Data Secara Naik Sebagai Berikut ='
        DO i = 1, n
            WRITE(*,*) data_asc(i)
        END DO
    ELSEIF (pilihan == 2) THEN
        WRITE(*,*) 'Hasil Pengurutan Data Secara Turun Sebagai Berikut ='
        DO i = 1, n
            WRITE(*,*) data_desc(i)
        END DO
    ELSE
        WRITE(*,*) 'Pilihan tidak valid.'
    ENDIF

    CONTAINS
    ! Subrutin Mencari Nilai Terbesar dan Terkecil
    SUBROUTINE cari_min_max(data_input, min_max_output) 
        IMPLICIT NONE
        INTEGER, PARAMETER :: n = 10
        REAL(dpr), DIMENSION(n), INTENT(IN) :: data_input
        REAL(dpr), DIMENSION(2), INTENT(OUT)  :: min_max_output
    
        ! Menampilkan Nilai-nilai dari data_input
        DO i = 1, n
            WRITE(*,*) data_input(i)
        END DO

        ! Menentukan Nilai Terkecil dan Terbesar
        min_max_output(1) = data_input(1)
        min_max_output(2) = data_input(1)

        DO i = 2, n
            ! Memilih nilai yang lebih kecil
            IF (data_input(i) < min_max_output(1)) THEN
                min_max_output(1) = data_input(i)
            END IF
            ! Memilih nilai yang lebih besar
            IF (data_input(i) > min_max_output(2)) THEN
                min_max_output(2) = data_input(i)
            END IF
        END DO
    END SUBROUTINE cari_min_max

    ! Subrutin Menghitung Perkalian dan Penjumlahan
    SUBROUTINE hitung_operasi(data_input, hasil_output) 
        IMPLICIT NONE
        INTEGER, PARAMETER :: n = 10
        REAL(dpr), DIMENSION(n), INTENT(IN) :: data_input
        REAL(dpr), DIMENSION(2), INTENT(OUT) :: hasil_output

        ! Menampilkan Nilai dari data_input
        DO i = 1, n
            WRITE(*,*) data_input(i)
        END DO

        ! Mendefinisikan nilai awal pertama
        hasil_output(1) = 0.0d0
        hasil_output(2) = data_input(1)

        DO i = 1, n
            ! Menambahkan
            hasil_output(1) = hasil_output(1) + data_input(i)
            ! Mengalikan
            hasil_output(2) = hasil_output(2) * data_input(i)
        END DO
    END SUBROUTINE hitung_operasi

    ! Subrutin Pengurutan Data
    SUBROUTINE urutkan_data(data_input, data_asc_output, data_desc_output)
        IMPLICIT NONE
        INTEGER, PARAMETER :: n = 10
        REAL(dpr), DIMENSION(n), INTENT(IN) :: data_input
        REAL(dpr), DIMENSION(n), INTENT(OUT) :: data_asc_output, data_desc_output
        REAL(dpr) :: temp
        INTEGER :: j, k

        ! Menyalin data_input ke data_asc_output dan data_desc_output
        data_asc_output = data_input
        data_desc_output = data_input

        ! Mengurutkan data secara naik
        DO j = 1, n - 1
            DO k = j + 1, n
                IF (data_asc_output(k) < data_asc_output(j)) THEN
                    temp = data_asc_output(k)
                    data_asc_output(k) = data_asc_output(j)
                    data_asc_output(j) = temp
                END IF
            END DO
        END DO

        ! Mengurutkan data secara turun
        DO j = 1, n - 1
            DO k = j + 1, n
                IF (data_desc_output(k) > data_desc_output(j)) THEN
                    temp = data_desc_output(k)
                    data_desc_output(k) = data_desc_output(j)
                    data_desc_output(j) = temp
                END IF
            END DO
        END DO
    END SUBROUTINE urutkan_data

END PROGRAM PR01_FKL_Ravy