library(jsonlite)
library(readxl)

###1
# 1. Membaca dataset dari GitHub
url <- "https://raw.githubusercontent.com/irzal/dataset-kuliah/refs/heads/main/transaksi_toko_kopi.csv"
data_kopi <- read.csv(url, stringsAsFactors = FALSE)
# 1. Membaca dataset dari GitHub
url <- "https://raw.githubusercontent.com/irzal/dataset-kuliah/refs/heads/main/transaksi_toko_kopi.csv"
data_kopi <- read.csv(url, stringsAsFactors = FALSE)
# 2. Menampilkan 10 baris pertama
head(data_kopi, 10)
# 3. Menampilkan dimensi data
dim(data_kopi)
# 4. Menampilkan nama kolom
names(data_kopi)
# 5. Menampilkan tipe data setiap kolom
sapply(data_kopi, class)
# 6. Menghitung jumlah missing value setiap kolom
colSums(is.na(data_kopi))
# Menampilkan tipe data setiap kolom
sapply(data_kopi, class)


###2
# 1. Mendeteksi dan menangani data duplikat
cat("Jumlah baris duplikat:",
    sum(duplicated(data_kopi)), "\n")
# Menghapus baris duplikat
data_kopi <- unique(data_kopi)

cat("Jumlah duplikat setelah dibersihkan:",
    sum(duplicated(data_kopi)), "\n")
# 2. Mendeteksi missing value
colSums(is.na(data_kopi))
# Menangani missing value numerik menggunakan median
data_kopi$Harga[is.na(data_kopi$Harga)] <-
  median(data_kopi$Harga, na.rm = TRUE)

data_kopi$Banyak[is.na(data_kopi$Banyak)] <-
  median(data_kopi$Banyak, na.rm = TRUE)

data_kopi$Total_Bayar[is.na(data_kopi$Total_Bayar)] <-
  median(data_kopi$Total_Bayar, na.rm = TRUE)
# Menangani missing value kategorik menggunakan modus
modus <- function(x) {
  x <- na.omit(x)
  names(which.max(table(x)))
}

data_kopi$Nama_Menu[is.na(data_kopi$Nama_Menu)] <-
  modus(data_kopi$Nama_Menu)

data_kopi$Kategori[is.na(data_kopi$Kategori)] <-
  modus(data_kopi$Kategori)

data_kopi$Metode_Bayar[is.na(data_kopi$Metode_Bayar)] <-
  modus(data_kopi$Metode_Bayar)
# Memeriksa kembali missing value
colSums(is.na(data_kopi))
# 3. Membuat variabel Nilai_Transaksi
data_kopi$Nilai_Transaksi <-
  data_kopi$Harga * data_kopi$Banyak
head(data_kopi)
# 4. Memeriksa konsistensi Total_Bayar
data_kopi$Tidak_Konsisten <-
  abs(data_kopi$Total_Bayar -
        data_kopi$Nilai_Transaksi) > 0.01
cat("Jumlah transaksi tidak konsisten:",
    sum(data_kopi$Tidak_Konsisten, na.rm = TRUE), "\n")
# Menampilkan transaksi yang tidak konsisten
data_kopi[data_kopi$Tidak_Konsisten == TRUE, ]
# 5. Membuat variabel Hari dan Jam_Transaksi
data_kopi$Tanggal <- as.Date(
  data_kopi$Tanggal,
  tryFormats = c("%Y-%m-%d", "%d/%m/%Y", "%d-%m-%Y")
)
data_kopi$Hari <- weekdays(data_kopi$Tanggal)
data_kopi$Jam_Transaksi <- substr(
  as.character(data_kopi$Jam), 1, 2
)
# Menampilkan hasil transformasi
head(data_kopi)
# 6. Pemeriksaan akhir
str(data_kopi)
colSums(is.na(data_kopi))
sum(duplicated(data_kopi))


###3
# Memanggil package
library(dplyr)
library(ggplot2)

# 1. Menghitung ringkasan penjualan
total_omzet <- sum(data_kopi$Total_Bayar, na.rm = TRUE)

jumlah_transaksi <- length(unique(
  na.omit(data_kopi$ID_Transaksi)
))

total_gelas <- sum(data_kopi$Banyak, na.rm = TRUE)

rata_rata_transaksi <- total_omzet / jumlah_transaksi

jumlah_menu_unik <- length(unique(
  na.omit(data_kopi$Nama_Menu)
))

cat("=== RINGKASAN PENJUALAN TOKO KOPI ===\n")
cat("Total Omzet: Rp", total_omzet, "\n")
cat("Jumlah Transaksi:", jumlah_transaksi, "\n")
cat("Total Gelas Terjual:", total_gelas, "\n")
cat("Rata-rata Nilai Transaksi: Rp",
    rata_rata_transaksi, "\n")
cat("Jumlah Menu Unik:", jumlah_menu_unik, "\n")


# 2. Tabel ringkasan omzet berdasarkan Nama_Menu
omzet_menu <- data_kopi %>%
  group_by(Nama_Menu) %>%
  summarise(
    Total_Omzet = sum(Total_Bayar, na.rm = TRUE),
    Jumlah_Gelas = sum(Banyak, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(Total_Omzet))

print(omzet_menu)


# 3. Tabel ringkasan omzet berdasarkan Kategori
omzet_kategori <- data_kopi %>%
  group_by(Kategori) %>%
  summarise(
    Total_Omzet = sum(Total_Bayar, na.rm = TRUE),
    Jumlah_Gelas = sum(Banyak, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(Total_Omzet))

print(omzet_kategori)


# 4. Visualisasi 5 menu dengan jumlah penjualan tertinggi
top_5_menu <- data_kopi %>%
  group_by(Nama_Menu) %>%
  summarise(
    Jumlah_Gelas = sum(Banyak, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(Jumlah_Gelas)) %>%
  slice_head(n = 5)

ggplot(top_5_menu,
       aes(x = reorder(Nama_Menu, Jumlah_Gelas),
           y = Jumlah_Gelas)) +
  geom_col(fill = "deeppink", color = "black") +
  coord_flip() +
  labs(
    title = "5 Menu dengan Jumlah Penjualan Tertinggi",
    x = "Nama Menu",
    y = "Jumlah Gelas Terjual"
  ) +
  theme_minimal()


# 5. Visualisasi tren omzet berdasarkan hari transaksi
omzet_hari <- data_kopi %>%
  group_by(Hari) %>%
  summarise(
    Total_Omzet = sum(Total_Bayar, na.rm = TRUE),
    .groups = "drop"
  )

omzet_hari$Hari <- factor(
  omzet_hari$Hari,
  levels = unique(data_kopi$Hari)
)

ggplot(omzet_hari,
       aes(x = Hari, y = Total_Omzet, group = 1)) +
  geom_line(color = "blue", linewidth = 1) +
  geom_point(color = "deeppink", size = 3) +
  labs(
    title = "Tren Omzet Berdasarkan Hari Transaksi",
    x = "Hari Transaksi",
    y = "Total Omzet (Rp)"
  ) +
  theme_minimal()


# 6. Visualisasi distribusi nilai transaksi
ggplot(data_kopi, aes(x = Total_Bayar)) +
  geom_histogram(
    fill = "purple",
    color = "black",
    bins = 10,
    na.rm = TRUE
  ) +
  labs(
    title = "Distribusi Nilai Transaksi Toko Kopi",
    x = "Nilai Transaksi (Rp)",
    y = "Frekuensi"
  ) +
  theme_minimal()

###4
# 1. Membuat folder output
if (!dir.exists("hasil_analisis")) {
  dir.create("hasil_analisis")
}


# 2. Menyimpan dataset yang telah dibersihkan
write.csv(
  data_kopi,
  "hasil_analisis/cleaned_transactions_GealsyahAuliaHasim_F1A224008.csv",
  row.names = FALSE
)


# 3. Menyimpan tabel ringkasan penjualan berdasarkan menu
write.csv(
  omzet_menu,
  "hasil_analisis/summary_menu_GealsyahAuliaHasim_F1A224008.csv",
  row.names = FALSE
)


# 4. Menyimpan visualisasi 5 menu dengan penjualan tertinggi
grafik_menu <- ggplot(
  top_5_menu,
  aes(x = reorder(Nama_Menu, Jumlah_Gelas),
      y = Jumlah_Gelas)
) +
  geom_col(fill = "deeppink", color = "black") +
  coord_flip() +
  labs(
    title = "5 Menu dengan Jumlah Penjualan Tertinggi",
    x = "Nama Menu",
    y = "Jumlah Gelas Terjual"
  ) +
  theme_minimal()

ggsave(
  "hasil_analisis/grafik_top_5_menu.png",
  plot = grafik_menu,
  width = 8,
  height = 5,
  dpi = 300
)


# 5. Menyimpan visualisasi tren omzet berdasarkan hari
grafik_hari <- ggplot(
  omzet_hari,
  aes(x = Hari, y = Total_Omzet, group = 1)
) +
  geom_line(color = "blue", linewidth = 1) +
  geom_point(color = "deeppink", size = 3) +
  labs(
    title = "Tren Omzet Berdasarkan Hari Transaksi",
    x = "Hari Transaksi",
    y = "Total Omzet (Rp)"
  ) +
  theme_minimal()

ggsave(
  "hasil_analisis/grafik_tren_omzet.png",
  plot = grafik_hari,
  width = 8,
  height = 5,
  dpi = 300
)


# 6. Menyimpan visualisasi distribusi nilai transaksi
grafik_distribusi <- ggplot(
  data_kopi,
  aes(x = Total_Bayar)
) +
  geom_histogram(
    fill = "purple",
    color = "black",
    bins = 10,
    na.rm = TRUE
  ) +
  labs(
    title = "Distribusi Nilai Transaksi Toko Kopi",
    x = "Nilai Transaksi (Rp)",
    y = "Frekuensi"
  ) +
  theme_minimal()

ggsave(
  "hasil_analisis/grafik_distribusi_transaksi.png",
  plot = grafik_distribusi,
  width = 8,
  height = 5,
  dpi = 300
)


# 7. Menampilkan daftar file yang berhasil dibuat
list.files("hasil_analisis")
