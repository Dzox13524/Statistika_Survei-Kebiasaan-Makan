# 1. DATA MENTAH

data_survei <- read.csv(
  "data.csv", 
  header = TRUE
)

names(data_survei)[5] <- "makan_sehari"

data_pilihan <- data_survei[1:15, c(2, 3, 4, 5)]

print("1. Data Mentah")
print(data_pilihan, width = 1000)

#2. Tabel Distribusi Frekuensi 
print("2. Tabel Distribusi Frekuensi")
data_mentah_makan <- data_survei[[5]]
label_kelas <- c("1 - 2", "3 - 4", "5 - 6")
label_tepi_kelas <- c("0.5 - 2.5", "2.5 - 4.5", "4.5 - 6.5")
nilai_tengah <- c(1.5, 3.5, 5.5)
batas_kelas <- c(0.5, 2.5, 4.5, 6.5)

data_grup <- cut(data_mentah_makan, 
                 breaks = batas_kelas, 
                 labels = label_kelas, 
                 right = TRUE)
frekuensi <- as.vector(table(data_grup))

df_fdt <- data.frame(
  Jumlah_makan_sehari = label_kelas,
  Tepi_Kelas = label_tepi_kelas,
  Nilai_Tengah = nilai_tengah,
  Frekuensi = frekuensi
)

total_frekuensi <- sum(df_fdt$Frekuensi)
total_perkalian <- sum(df_fdt$Nilai_Tengah * df_fdt$Frekuensi)
mean_tertimbang <- total_perkalian / total_frekuensi

df_fdt$Deviasi <- df_fdt$Nilai_Tengah - mean_tertimbang
df_fdt$Deviasi_Kuadrat <- df_fdt$Deviasi^2

df_final <- df_fdt[, c("Jumlah_makan_sehari", "Tepi_Kelas", "Nilai_Tengah", "Deviasi", "Deviasi_Kuadrat", "Frekuensi")]

print(df_final, width = 1000, row.names = FALSE)
print(paste("Total Frekuensi (Responden):", total_frekuensi))
# print(paste("Rata-rata Tertimbang (Jumlah Makan):", mean_tertimbang))

#3. Perhitungan Ukuran Pemusatan dan Penyebaran Data
print("3. Perhitungan Ukuran Pemusatan dan Penyebaran Data")
print("3.1 Range")
batas_bawah_kelas <- 1 
batas_atas_kelas <- 6 

tepi_bawah <- batas_bawah_kelas - 0.5
tepi_atas <- batas_atas_kelas + 0.5

range_data <- tepi_atas - tepi_bawah
print(paste("Tepi atas = Batas Atas + 0,5 =", batas_atas_kelas, "+ 0,5 =", tepi_atas))
print(paste("Tepi bawah = Batas Bawah - 0,5 =", batas_bawah_kelas, "- 0,5 =", tepi_bawah))
print(paste("Range = Tepi atas - Tepi bawah =", tepi_atas, "-", tepi_bawah, "=", range_data))

print("3.2 Mean")
frekuensi <- c(143, 125, 1)
nilai_tengah <- c(1.5, 3.5, 5.5)

Fx_per_baris <- frekuensi * nilai_tengah

print("Fx = Frekuensi * Nilai Tengah")
print(paste(frekuensi[1], "*", nilai_tengah[1], "=", Fx_per_baris[1]))
print(paste(frekuensi[2], "*", nilai_tengah[2], "=", Fx_per_baris[2]))
print(paste(frekuensi[3], "*", nilai_tengah[3], "=", Fx_per_baris[3]))

total_Fx <- sum(Fx_per_baris)
total_F <- sum(frekuensi)

print("---")
print(paste("Total Fx =", Fx_per_baris[1], "+", Fx_per_baris[2], "+", Fx_per_baris[3], "=", total_Fx))
print(paste("Total F  =", total_F))

rata_rata <- total_Fx / total_F

print("--- Hasil Rata-rata ---")
print(paste("Rata rata = Fx / F =", total_Fx, "/", total_F, "=", round(rata_rata, 2)))

print("3.3 Median")

n <- total_F 
letak_median <- (1/2) * n

print(paste("Letak Median = 1/2 * n = 1/2 *", n, "=", letak_median))
print("Letak median ada di data ke-134.5, yaitu di kelas 1-2 (frekuensi 143)")

b <- 0.5
p <- 2
F <- 0
f <- frekuensi[1]

print(paste("b (tepi bawah) =", b))
print(paste("p (panjang kelas) =", p))
print(paste("n (total frekuensi) =", n))
print(paste("F (frek. kumulatif sebelum) =", F))
print(paste("f (frek. kelas median) =", f))

Me <- b + p * ( ( ( (1/2) * n ) - F ) / f )

print(paste("Me = b + p * ( ( (1/2 * n) - F ) / f )"))
print(paste("Me =", b, "+", p, "* ( (", letak_median, "-", F, ") /", f, ")"))
print(paste("Median (Me) =", round(Me, 2)))

print("3.4 Modus")

b <- 0.5
p <- 2

f_modus <- frekuensi[1]
f_sebelum <- 0
f_sesudah <- frekuensi[2]

d1 <- f_modus - f_sebelum
d2 <- f_modus - f_sesudah

print("Kelas modus = 1-2 (frekuensi 143)")
print(paste("b (tepi bawah) =", b))
print(paste("p (panjang kelas) =", p))
print(paste("d1 (f_modus - f_sebelum) = 143 - 0 =", d1))
print(paste("d2 (f_modus - f_sesudah) = 143 - 125 =", d2))

Mo <- b + p * (d1 / (d1 + d2))

print(paste("Mo = b + p * ( d1 / (d1 + d2) )"))
print(paste("Mo =", b, "+", p, "* (", d1, "/ (", d1, "+", d2, ") )"))
print(paste("Modus (Mo) =", round(Mo, 2)))

print("3.5 Mean Deviasi")

print(paste("Rata-rata (X̄) yang digunakan =", round(rata_rata, 2)))

deviasi_absolut <- abs(nilai_tengah - rata_rata)

print("Nilai Tengah - Rata-rata")
print(paste("|", nilai_tengah[1], "-", round(rata_rata, 2), "| =", round(deviasi_absolut[1], 2)))
print(paste("|", nilai_tengah[2], "-", round(rata_rata, 2), "| =", round(deviasi_absolut[2], 2)))
print(paste("|", nilai_tengah[3], "-", round(rata_rata, 2), "| =", round(deviasi_absolut[3], 2)))

f_kali_dev_abs <- frekuensi * deviasi_absolut

print("f * |x - X̄|")
print(paste(frekuensi[1], "*", round(deviasi_absolut[1], 2), "=", round(f_kali_dev_abs[1], 2)))
print(paste(frekuensi[2], "*", round(deviasi_absolut[2], 2), "=", round(f_kali_dev_abs[2], 2)))
print(paste(frekuensi[3], "*", round(deviasi_absolut[3], 2), "=", round(f_kali_dev_abs[3], 2)))

total_f_dev_abs <- sum(f_kali_dev_abs)

print("Total (Σ f * |x - X̄|)")
print(paste("Total =", round(f_kali_dev_abs[1], 2), "+", 
            round(f_kali_dev_abs[2], 2), "+", 
            round(f_kali_dev_abs[3], 2), "=", 
            round(total_f_dev_abs, 2)))

mean_deviasi <- total_f_dev_abs / total_F

print(paste("Mean Deviasi = (Σ f * |x - X̄|) / Σf"))
print(paste("Mean Deviasi =", round(total_f_dev_abs, 2), "/", total_F, "=", round(mean_deviasi, 2)))

print("3.6 Varians dan Standar Deviasi")

print(paste("Rata-rata (X̄) yang digunakan =", round(rata_rata, 2)))

deviasi_kuadrat <- (nilai_tengah - rata_rata)^2

print("-Deviasi Kuadrat (x - X̄)^2")
print(paste("(", nilai_tengah[1], "-", round(rata_rata, 2), ")^2 =", round(deviasi_kuadrat[1], 4)))
print(paste("(", nilai_tengah[2], "-", round(rata_rata, 2), ")^2 =", round(deviasi_kuadrat[2], 4)))
print(paste("(", nilai_tengah[3], "-", round(rata_rata, 2), ")^2 =", round(deviasi_kuadrat[3], 4)))

f_kali_dev_kuadrat <- frekuensi * deviasi_kuadrat

print("f * (x - X̄)^2")
print(paste(frekuensi[1], "*", round(deviasi_kuadrat[1], 4), "=", round(f_kali_dev_kuadrat[1], 2)))
print(paste(frekuensi[2], "*", round(deviasi_kuadrat[2], 4), "=", round(f_kali_dev_kuadrat[2], 2)))
print(paste(frekuensi[3], "*", round(deviasi_kuadrat[3], 4), "=", round(f_kali_dev_kuadrat[3], 2)))

total_f_dev_kuadrat <- sum(f_kali_dev_kuadrat)

print("Total (Σ f * (x - X̄)^2)")
print(paste("Total =", round(f_kali_dev_kuadrat[1], 2), "+", 
            round(f_kali_dev_kuadrat[2], 2), "+", 
            round(f_kali_dev_kuadrat[3], 2), "=", 
            round(total_f_dev_kuadrat, 2)))

varians <- total_f_dev_kuadrat / total_F

print("Hasil Varians")
print(paste("Varians (σ²) = (Σ f * (x - X̄)²) / Σf"))
print(paste("Varians (σ²) =", round(total_f_dev_kuadrat, 2), "/", total_F, "=", round(varians, 2)))

standar_deviasi <- sqrt(varians)

print("Hasil Standar Deviasi")
print(paste("Standar Deviasi (σ) = √Varians"))
print(paste("Standar Deviasi (σ) =", "√", round(varians, 2), "=", round(standar_deviasi, 2)))