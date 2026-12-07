# Tugas Besar ADS - Kelompok 1 RA
# Perbedaan IPK berdasarkan lama belajar dan status bekerja
# Metode: Selang Kepercayaan (SK) 95% satu dan dua populasi

library(readxl)
data <- read_excel("Copy of Dataset Tugas Besar ADS.xlsx", sheet = "Karakteristik Mahasiswa ")

# 1. Pembersihan data ------------------------------------------------------
angka_ipk <- function(x) {
  x <- gsub(" ", "", gsub(",", ".", as.character(x)))
  x <- sub("\\.$", "", x)
  ipk <- suppressWarnings(as.numeric(ifelse(grepl("^[0-9](\\.[0-9]+)?$", x), x, NA)))
  ifelse(ipk >= 1 & ipk <= 4, ipk, NA)
}

angka_jam <- function(x) {                       # "3-5 jam" -> 4, "5 jam" -> 5
  t <- tolower(gsub(",", ".", as.character(x)))
  n <- as.numeric(regmatches(t, gregexpr("[0-9]+(\\.[0-9]+)?", t))[[1]])
  if (length(n) == 0) return(NA)
  if (length(n) >= 2 && grepl("[0-9]\\s*(-|hingga|atau)\\s*[0-9]", t)) mean(n[1:2]) else n[1]
}

df <- data.frame(
  ipk   = angka_ipk(data[[3]]),
  jam   = sapply(data[[8]], angka_jam),
  kerja = ifelse(data[[11]] == "Tidak bekerja", "Tidak bekerja", "Bekerja")
)
df <- subset(df, !is.na(ipk) & jam >= 1 & jam <= 80)   # data bersih
cat("Data bersih:", nrow(df), "\n")

# 2. Eksplorasi data -------------------------------------------------------
par(mfrow = c(2, 2))
barplot(table(df$kerja), main = "Status kerja", ylab = "Jumlah mahasiswa",
        col = c("goldenrod", "steelblue"))
boxplot(ipk ~ kerja, data = df, main = "IPK menurut status kerja", ylab = "IPK",
        col = c("goldenrod", "steelblue"))
hist(df$jam, breaks = seq(0, 80, 5), main = "Jam belajar per minggu",
     xlab = "Jam belajar per minggu", ylab = "Jumlah mahasiswa", col = "steelblue")
abline(v = mean(df$jam), lty = 2, col = "goldenrod", lwd = 2)
plot(df$jam, df$ipk, main = "Jam belajar dan IPK", xlab = "Jam belajar per minggu",
     ylab = "IPK", pch = 19, col = ifelse(df$kerja == "Bekerja", "goldenrod", "steelblue"))
par(mfrow = c(1, 1))

# 3. SK 1 populasi ---------------------------------------------------------
sk_rata <- function(x) t.test(x)$conf.int            # x̄ ± t · s/√n

sk_proporsi <- function(k, n) {                      # Wald: p̂ ± z · √(p̂(1-p̂)/n)
  p <- k / n
  p + c(-1, 1) * qnorm(0.975) * sqrt(p * (1 - p) / n)
}

cat("\nSK 1 populasi (95%)\n")
cat("Rata-rata IPK        :", round(mean(df$ipk), 3), round(sk_rata(df$ipk), 3), "\n")
cat("Rata-rata jam belajar:", round(mean(df$jam), 2), round(sk_rata(df$jam), 2), "\n")
n_kerja <- sum(df$kerja == "Bekerja")
cat("Proporsi bekerja     :", round(n_kerja / nrow(df), 3), round(sk_proporsi(n_kerja, nrow(df)), 3), "\n")

# 4. SK 2 populasi ---------------------------------------------------------
sk_selisih <- function(a, b) {                       # (x̄1 - x̄2) ± z · √(s1²/n1 + s2²/n2)
  d  <- mean(a) - mean(b)
  se <- sqrt(var(a) / length(a) + var(b) / length(b))
  c(selisih = d, bawah = d - qnorm(0.975) * se, atas = d + qnorm(0.975) * se)
}

ringkas <- function(x) c(n = length(x), rata = mean(x), sd = sd(x))

tidak  <- df$ipk[df$kerja == "Tidak bekerja"]
kerja  <- df$ipk[df$kerja == "Bekerja"]
tinggi <- df$ipk[df$jam > 7]                          # median jam belajar = 7
rendah <- df$ipk[df$jam <= 7]

cat("\nA. Tidak bekerja vs bekerja\n")
print(round(rbind(Tidak_bekerja = ringkas(tidak), Bekerja = ringkas(kerja)), 3))
print(round(sk_selisih(tidak, kerja), 3))

cat("\nB. Jam belajar tinggi (> 7) vs rendah (<= 7)\n")
print(round(rbind(Tinggi = ringkas(tinggi), Rendah = ringkas(rendah)), 3))
print(round(sk_selisih(tinggi, rendah), 3))

# Kesimpulan: kedua selang memuat 0, jadi tidak cukup bukti ada perbedaan IPK.
