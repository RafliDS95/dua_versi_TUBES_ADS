# =============================================================================
# Tugas Besar ADS - Kelompok 1 RA                                   versi 2.0
# Perbedaan rata-rata IPK menurut status bekerja dan lama belajar per minggu
# Metode: Selang Kepercayaan (SK) 95% satu populasi dan dua populasi
#
# Satu file ini menghasilkan SEMUA isi poster:
#   - data bersih + log pembersihan     -> keluaran/data_bersih.csv, keluaran/log_pembersihan.csv
#   - semua angka (sudah diformat)      -> keluaran/hasil.json
#   - semua grafik (ggplot2, SVG)       -> grafik/*.svg
# Aturan pembersihan dan alasannya: KEPUTUSAN-DATA.md
# Jalankan dari folder ini:  Rscript codeR_1_RA.R   (atau Source di RStudio)
# Paket: readxl, ggplot2, ggdist, svglite, jsonlite
# =============================================================================

paket <- c("readxl", "ggplot2", "ggdist", "svglite", "jsonlite")
kurang <- paket[!vapply(paket, requireNamespace, logical(1), quietly = TRUE)]
if (length(kurang)) stop("Pasang dulu: install.packages(c(\"", paste(kurang, collapse = "\", \""), "\"))")
suppressPackageStartupMessages({ library(readxl); library(ggplot2); library(ggdist) })

dir.create("grafik", showWarnings = FALSE); dir.create("keluaran", showWarnings = FALSE)
ALPHA <- 0.05                                   # SK 95%
BATAS_JAM <- 84                                 # 12 jam/hari x 7 hari

# -----------------------------------------------------------------------------
# 1. Baca data (semua kolom sebagai teks agar isian asli tidak berubah)
# -----------------------------------------------------------------------------
mentah <- read_excel("data/Copy of Dataset Tugas Besar ADS.xlsx",
                     sheet = "Karakteristik Mahasiswa ", col_types = "text")
mentah <- mentah[rowSums(!is.na(mentah)) > 0, ]
names(mentah)[c(1, 2, 3, 8, 11)] <- c("no", "prodi", "ipk_asli", "jam_asli", "pekerjaan")

# -----------------------------------------------------------------------------
# 2. Aturan pembersihan
# -----------------------------------------------------------------------------
# IPK: hanya angka murni 1,00-4,00. Isian ragu/terpotong ("3,", "3 an", "±3.71") = NA.
baca_ipk <- function(x) {
  t <- sub(",", ".", gsub("\\s", "", x))
  v <- ifelse(grepl("^[0-9](\\.[0-9]+)?$", t), suppressWarnings(as.numeric(t)), NA)
  ifelse(!is.na(v) & v >= 1 & v <= 4, v, NA)
}

# Jam belajar per minggu dari isian bebas. Mengembalikan nilai dan nama aturan.
baca_jam_satu <- function(x, kali_hari = 7) {
  if (is.na(x)) return(list(NA_real_, "kosong"))
  t <- gsub(",", ".", tolower(trimws(x)))
  t <- gsub("—|–", "-", t)                         # tanda pisah panjang -> "-"
  if (grepl("[0-9]\\s*x(\\s|$)", t))                         return(list(NA_real_, "frekuensi (bukan durasi)"))
  if (grepl("[0-9]{2}\\.[0-9]{2}\\s*-\\s*[0-9]{2}\\.[0-9]{2}", t)) return(list(NA_real_, "jam dinding (bukan durasi)"))
  if (!grepl("[0-9]", t))                                    return(list(NA_real_, "tanpa angka"))
  aturan <- "angka"
  angka <- function(s) as.numeric(regmatches(s, gregexpr("[0-9]+(\\.[0-9]+)?", s))[[1]])
  if (grepl("minggu", t) && grepl("hari", t)) {              # tulis per hari & per minggu -> pakai per minggu
    m <- regmatches(t, regexpr("[0-9.]+\\s*(jam)?\\s*(per ?minggu|/ ?minggu)", t))
    if (length(m)) return(list(angka(m)[1], "per minggu eksplisit"))
  }
  if (grepl("menit", t)) {                                   # menit -> jam
    j <- if (grepl("[0-9.]+\\s*jam", t)) angka(regmatches(t, regexpr("[0-9.]+\\s*jam", t))) else 0
    m <- angka(regmatches(t, regexpr("[0-9.]+\\s*menit", t)))
    v <- j + m / 60; aturan <- "menit -> jam"
  } else {
    n <- angka(t)
    if (length(n) >= 2 && grepl("[0-9]\\s*(-|hingga|atau)\\s*[0-9]", t)) {
      v <- mean(n[1:2]); aturan <- "rentang -> nilai tengah"
    } else v <- n[1]
  }
  if (grepl("(per ?hari|/ ?hari)", t)) { v <- v * kali_hari; aturan <- paste0(aturan, ", per hari x", kali_hari) }
  list(v, aturan)
}
baca_jam <- function(x, kali_hari = 7) {
  h <- lapply(x, baca_jam_satu, kali_hari = kali_hari)
  data.frame(jam = vapply(h, `[[`, numeric(1), 1), aturan_jam = vapply(h, `[[`, character(1), 2))
}

status_kerja <- function(p) {
  s <- ifelse(p == "Tidak bekerja", "Tidak bekerja",
              ifelse(p %in% c("Paruh Waktu", "Penuh Waktu"), "Bekerja", NA))
  if (anyNA(s)) stop("Ada kategori pekerjaan yang tidak dikenal: ", paste(unique(p[is.na(s)]), collapse = ", "))
  s
}

# Seluruh pembersihan sebagai satu fungsi, supaya skenario sensitivitas memakai kode yang sama
bersihkan <- function(d, batas = BATAS_JAM, kali_hari = 7, jam_min = 0) {
  dup <- duplicated(d[, -1])                                  # identik di semua kolom selain nomor urut
  u <- d[!dup, ]
  j <- baca_jam(u$jam_asli, kali_hari)
  u$ipk <- baca_ipk(u$ipk_asli)
  u$jam <- j$jam; u$aturan_jam <- j$aturan_jam
  u$jam_valid <- !is.na(u$jam) & u$jam >= jam_min & u$jam <= batas
  u$kerja <- factor(status_kerja(u$pekerjaan), levels = c("Tidak bekerja", "Bekerja"))
  list(unik = u, n_duplikat = sum(dup),
       ipk = u[!is.na(u$ipk), c("no", "ipk", "kerja")],          # SK A: cukup IPK + status (n = IPK valid)
       analisis = u[!is.na(u$ipk) & u$jam_valid, c("no", "ipk", "jam", "kerja", "pekerjaan")])
}

b <- bersihkan(mentah)
unik <- b$unik; df <- b$analisis; dk <- b$ipk
ipk_valid <- unik$ipk[!is.na(unik$ipk)]
jam_valid <- unik$jam[unik$jam_valid]

log_bersih <- unik[unik$aturan_jam != "angka" | is.na(unik$ipk) | !unik$jam_valid,
                   c("no", "ipk_asli", "ipk", "jam_asli", "jam", "aturan_jam", "jam_valid")]
write.csv(log_bersih, "keluaran/log_pembersihan.csv", row.names = FALSE, fileEncoding = "UTF-8")
write.csv(df, "keluaran/data_bersih.csv", row.names = FALSE, fileEncoding = "UTF-8")

cat("Alur data:", nrow(mentah), "respons ->", nrow(unik), "unik (", b$n_duplikat, "duplikat ) ->",
    length(ipk_valid), "IPK valid,", length(jam_valid), "jam valid ->", nrow(df), "keduanya valid\n")

# -----------------------------------------------------------------------------
# 3. SK 1 populasi (setiap taksiran memakai semua jawaban valid variabel itu)
# -----------------------------------------------------------------------------
sk_rata <- function(x) {                                      # x̄ ± t(α/2; n-1) · s/√n
  t <- t.test(x, conf.level = 1 - ALPHA)
  c(n = length(x), rata = mean(x), sd = sd(x), bawah = t$conf.int[1], atas = t$conf.int[2])
}
sk_proporsi <- function(k, n) {                               # Wald: p̂ ± z(α/2) · √(p̂(1-p̂)/n)
  p <- k / n; e <- qnorm(1 - ALPHA / 2) * sqrt(p * (1 - p) / n)
  c(n = n, k = k, p = p, bawah = p - e, atas = p + e, np = n * p, nq = n * (1 - p))
}
kemencengan <- function(x) { m <- mean(x); mean((x - m)^3) / mean((x - m)^2)^1.5 }

SK_ipk <- sk_rata(ipk_valid)
SK_jam <- sk_rata(jam_valid)
n_bekerja <- sum(unik$kerja == "Bekerja")
SK_p <- sk_proporsi(n_bekerja, nrow(unik))
stopifnot(SK_p["np"] >= 10, SK_p["nq"] >= 10)                 # syarat pendekatan normal

# -----------------------------------------------------------------------------
# 4. SK 2 populasi: selisih dua rata-rata, Welch t (σ tidak diketahui, varians tidak diasumsikan sama)
#    (x̄1 - x̄2) ± t(α/2; ν) · √(s1²/n1 + s2²/n2)
# -----------------------------------------------------------------------------
sk_selisih <- function(a, b, metode = "welch") {
  d <- mean(a) - mean(b)
  if (metode == "z") {                                        # pendekatan normal, hanya untuk sensitivitas
    se <- sqrt(var(a) / length(a) + var(b) / length(b)); e <- qnorm(1 - ALPHA / 2) * se
    return(c(selisih = d, bawah = d - e, atas = d + e, df = NA))
  }
  t <- t.test(a, b, var.equal = FALSE, conf.level = 1 - ALPHA)
  c(selisih = d, bawah = t$conf.int[1], atas = t$conf.int[2], df = unname(t$parameter))
}
ringkas <- function(x) c(n = length(x), rata = mean(x), sd = sd(x))
# A (status kerja) hanya butuh IPK -> semua IPK valid (dk); B (jam belajar) butuh IPK + jam -> pasangan (d)
dua_populasi <- function(dk, d, ambang = median(d$jam), metode = "welch") {
  tidak <- dk$ipk[dk$kerja == "Tidak bekerja"]; kerja <- dk$ipk[dk$kerja == "Bekerja"]
  tinggi <- d$ipk[d$jam > ambang];            rendah <- d$ipk[d$jam <= ambang]
  list(A = list(g1 = ringkas(tidak), g2 = ringkas(kerja), sk = sk_selisih(tidak, kerja, metode)),
       B = list(g1 = ringkas(tinggi), g2 = ringkas(rendah), sk = sk_selisih(tinggi, rendah, metode)),
       ambang = ambang)
}
SK2 <- dua_populasi(dk, df)
r_pearson  <- cor(df$jam, df$ipk)
r_spearman <- cor(df$jam, df$ipk, method = "spearman")

# Asumsi: kelompok kecil (bekerja) dicek normalitasnya; kelompok besar mengandalkan CLT
shapiro_bekerja <- shapiro.test(dk$ipk[dk$kerja == "Bekerja"])$p.value

# -----------------------------------------------------------------------------
# 5. Sensitivitas: apakah kesimpulan berubah jika aturan diganti?
# -----------------------------------------------------------------------------
skenario <- list(
  list("Utama (Welch, aturan KEPUTUSAN-DATA)", function() SK2),
  list("Tanpa pencilan IPK terendah",          function() dua_populasi(dk[dk$ipk > min(dk$ipk), ], df[df$ipk > min(df$ipk), ])),
  list("Batas atas 70 jam/minggu",             function() dua_populasi(dk, bersihkan(mentah, batas = 70)$analisis)),
  list("Isian per hari dikali 5",              function() dua_populasi(dk, bersihkan(mentah, kali_hari = 5)$analisis)),
  list("Jawaban < 1 jam dibuang",            function() dua_populasi(dk, bersihkan(mentah, jam_min = 1)$analisis)),
  list("Ambang jam 10",                        function() dua_populasi(dk, df, ambang = 10)),
  list("Ambang jam 14",                        function() dua_populasi(dk, df, ambang = 14)),
  list("Rumus z (pendekatan normal)",         function() dua_populasi(dk, df, metode = "z"))
)
sens <- do.call(rbind, lapply(skenario, function(s) {
  r <- s[[2]]()
  data.frame(skenario = s[[1]], A_lo = r$A$sk[["bawah"]], A_hi = r$A$sk[["atas"]],
             B_lo = r$B$sk[["bawah"]], B_hi = r$B$sk[["atas"]])
}))
sens$memuat0 <- sens$A_lo <= 0 & sens$A_hi >= 0 & sens$B_lo <= 0 & sens$B_hi >= 0
print(sens, digits = 3)

# -----------------------------------------------------------------------------
# 6. Simpan semua angka ke hasil.json (format Indonesia: koma desimal, minus "−")
# -----------------------------------------------------------------------------
fmt <- function(x, d) {
  s <- sub(".", ",", formatC(abs(x), format = "f", digits = d), fixed = TRUE)
  if (round(x, d) < 0) paste0("−", s) else s
}
fmt_bulat <- function(x, d = 1) if (abs(x - round(x)) < 1e-9) as.character(round(x)) else fmt(x, d)
persen <- function(x, d = 1) paste0(fmt(100 * x, d), "%")

angka <- list(
  n_awal = nrow(mentah), n_duplikat = b$n_duplikat, n_unik = nrow(unik),
  n_ipk_valid = length(ipk_valid), n_jam_valid = length(jam_valid), n_analisis = nrow(df),
  n_bekerja = n_bekerja, n_paruh = sum(unik$pekerjaan == "Paruh Waktu"),
  n_penuh = sum(unik$pekerjaan == "Penuh Waktu"), n_tidak = sum(unik$kerja == "Tidak bekerja"),
  pct_sainsdata = mean(tolower(trimws(unik$prodi)) == "sains data"), batas_jam = BATAS_JAM,
  prop_est = SK_p[["p"]], prop_lo = SK_p[["bawah"]], prop_hi = SK_p[["atas"]],
  prop_np = SK_p[["np"]], prop_nq = SK_p[["nq"]],
  ipk_mean = SK_ipk[["rata"]], ipk_lo = SK_ipk[["bawah"]], ipk_hi = SK_ipk[["atas"]], ipk_sd = SK_ipk[["sd"]],
  jam_mean = SK_jam[["rata"]], jam_lo = SK_jam[["bawah"]], jam_hi = SK_jam[["atas"]], jam_sd = SK_jam[["sd"]],
  jam_median = median(jam_valid), jam_q1 = unname(quantile(jam_valid, .25)),
  jam_q3 = unname(quantile(jam_valid, .75)), jam_skew = kemencengan(jam_valid),
  A_n1 = SK2$A$g1[["n"]], A_n2 = SK2$A$g2[["n"]], A_m1 = SK2$A$g1[["rata"]], A_m2 = SK2$A$g2[["rata"]],
  A_sd1 = SK2$A$g1[["sd"]], A_sd2 = SK2$A$g2[["sd"]], A_diff = SK2$A$sk[["selisih"]],
  A_lo = SK2$A$sk[["bawah"]], A_hi = SK2$A$sk[["atas"]], A_df = SK2$A$sk[["df"]],
  B_thr = SK2$ambang, B_n1 = SK2$B$g1[["n"]], B_n2 = SK2$B$g2[["n"]], B_m1 = SK2$B$g1[["rata"]],
  B_m2 = SK2$B$g2[["rata"]], B_sd1 = SK2$B$g1[["sd"]], B_sd2 = SK2$B$g2[["sd"]],
  B_diff = SK2$B$sk[["selisih"]], B_lo = SK2$B$sk[["bawah"]], B_hi = SK2$B$sk[["atas"]], B_df = SK2$B$sk[["df"]],
  r_pearson = r_pearson, r_spearman = r_spearman, pencilan_ipk = min(df$ipk),
  sens_k = nrow(sens) - 1, sens_semua_memuat0 = all(sens$memuat0)
)
a <- angka
teks <- list(
  n_awal = a$n_awal, n_duplikat = a$n_duplikat, n_unik = a$n_unik, n_ipk_valid = a$n_ipk_valid,
  n_jam_valid = a$n_jam_valid, n_analisis = a$n_analisis, n_bekerja = a$n_bekerja, n_paruh = a$n_paruh,
  n_penuh = a$n_penuh, n_tidak = a$n_tidak, pct_sainsdata = persen(a$pct_sainsdata), batas_jam = a$batas_jam,
  prop_est = persen(a$prop_est), prop_lo = persen(a$prop_lo), prop_hi = persen(a$prop_hi),
  prop_np = fmt_bulat(a$prop_np), prop_nq = fmt_bulat(a$prop_nq),
  ipk_mean = fmt(a$ipk_mean, 3), ipk_lo = fmt(a$ipk_lo, 3), ipk_hi = fmt(a$ipk_hi, 3), ipk_sd = fmt(a$ipk_sd, 3),
  jam_mean = fmt(a$jam_mean, 1), jam_lo = fmt(a$jam_lo, 1), jam_hi = fmt(a$jam_hi, 1), jam_sd = fmt(a$jam_sd, 1),
  jam_median = fmt_bulat(a$jam_median), jam_q1 = fmt_bulat(a$jam_q1), jam_q3 = fmt_bulat(a$jam_q3),
  jam_skew = fmt(a$jam_skew, 1),
  A_n1 = a$A_n1, A_n2 = a$A_n2, A_m1 = fmt(a$A_m1, 3), A_m2 = fmt(a$A_m2, 3), A_sd1 = fmt(a$A_sd1, 3),
  A_sd2 = fmt(a$A_sd2, 3), A_diff = fmt(a$A_diff, 3), A_lo = fmt(a$A_lo, 3), A_hi = fmt(a$A_hi, 3),
  A_df = fmt(a$A_df, 1),
  B_thr = fmt_bulat(a$B_thr), B_n1 = a$B_n1, B_n2 = a$B_n2, B_m1 = fmt(a$B_m1, 3), B_m2 = fmt(a$B_m2, 3),
  B_sd1 = fmt(a$B_sd1, 3), B_sd2 = fmt(a$B_sd2, 3), B_diff = fmt(a$B_diff, 3), B_lo = fmt(a$B_lo, 3),
  B_hi = fmt(a$B_hi, 3), B_df = fmt(a$B_df, 1),
  r_pearson = fmt(a$r_pearson, 2), r_spearman = fmt(a$r_spearman, 2), pencilan_ipk = fmt(a$pencilan_ipk, 2),
  sens_k = a$sens_k, sens_semua_memuat0 = if (a$sens_semua_memuat0) "semua" else "tidak semua"
)
teks <- lapply(teks, as.character)
stopifnot(identical(sort(names(teks)), sort(names(angka))))

# Contoh aturan untuk poster: hasilnya dihitung parser di atas, bukan diketik
contoh_jam <- c("7 jam/ hari", "5 jam perhari, 25jam perminggu", "2 — 3", "15 menit", "7x", "96 jam")
aturan <- lapply(contoh_jam, function(s) {
  v <- baca_jam_satu(s)[[1]]
  list(contoh = paste0("“", s, "”"),
       jadi = if (is.na(v) || v > BATAS_JAM) "dibuang" else paste(fmt_bulat(v, 2), "jam"))
})
aturan[[length(aturan) + 1]] <- list(contoh = "“3,” (IPK)",
                                     jadi = if (is.na(baca_ipk("3,"))) "dibuang" else fmt(baca_ipk("3,"), 2))
stopifnot(all(contoh_jam %in% mentah$jam_asli | contoh_jam == "2 — 3"))

jsonlite::write_json(
  list(teks = teks, angka = angka, aturan = aturan, sensitivitas = sens,
       tambahan = list(shapiro_p_bekerja = shapiro_bekerja, kuantil = "R type 7 (bawaan)",
                       kemencengan = "momen: m3 / m2^1,5", proporsi = "pecahan 0-1 di 'angka', persen di 'teks'")),
  "keluaran/hasil.json", auto_unbox = TRUE, digits = NA, pretty = TRUE)

# -----------------------------------------------------------------------------
# 7. Grafik (ukuran fisik persis seperti di poster A3)
# -----------------------------------------------------------------------------
W <- list(ink = "#F2F5FA", mute = "#C4CFE0", grid = "#2F4469", aksen = "#E8C15A", tidak = "#6AA6E8",
          kerja = "#F08A4B", penuh = "#C8553D", rendah = "#3FC1A5", tinggi = "#C58AF0", nol = "#FF6B6B")
FONT <- "sans"
f <- "aset/font/PlusJakartaSans-"
if (file.exists(paste0(f, "Regular.ttf"))) {
  systemfonts::register_font("PJS", plain = paste0(f, "Regular.ttf"), bold = paste0(f, "Bold.ttf"))
  FONT <- "PJS"
}
PT <- 1 / .pt                                                 # ukuran geom_text dalam pt
tema <- theme_minimal(base_family = FONT, base_size = 11) +
  theme(plot.background = element_rect(fill = NA, colour = NA), panel.background = element_rect(fill = NA, colour = NA),
        panel.grid.major = element_line(colour = W$grid, linewidth = .35), panel.grid.minor = element_blank(),
        text = element_text(colour = W$ink), axis.text = element_text(colour = W$mute, size = 10.5),
        axis.title = element_text(colour = W$ink, size = 11, face = "bold"),
        legend.position = "top", legend.justification = "left", legend.title = element_blank(),
        legend.text = element_text(size = 10.5, colour = W$ink), legend.margin = margin(0, 0, 0, 0),
        strip.text = element_text(colour = W$ink, size = 11, face = "bold", hjust = 0),
        plot.margin = margin(3, 6, 3, 3))
simpan <- function(p, nama, lebar_mm, tinggi_mm) {
  svglite::svglite(file.path("grafik", paste0(nama, ".svg")), width = lebar_mm / 25.4,
                   height = tinggi_mm / 25.4, bg = "transparent")
  print(p); invisible(dev.off())
}
angka_id <- function(d) function(x) vapply(x, function(v) if (is.na(v)) NA_character_ else fmt(v, d), "")

# 7a. Alur data
alur <- data.frame(
  tahap = c("Respons masuk", "Respons unik", "IPK valid", "Jam valid (0–84)", "IPK & jam valid"),
  n = c(a$n_awal, a$n_unik, a$n_ipk_valid, a$n_jam_valid, a$n_analisis),
  buang = c("", paste0("−", a$n_duplikat, " duplikat"),
            paste0("−", a$n_unik - a$n_ipk_valid, " belum punya IPK / tidak jelas"),
            paste0("−", a$n_unik - a$n_jam_valid, " tidak jelas / > ", BATAS_JAM, " jam"),
            "irisan keduanya → selisih IPK menurut jam belajar"))
alur$tahap <- factor(alur$tahap, levels = rev(alur$tahap))
p <- ggplot(alur, aes(y = tahap)) +
  geom_col(aes(x = n), fill = c(W$grid, "#3B5A8C", "#4F7BC0", "#4F7BC0", W$tidak), width = .74) +
  geom_text(aes(x = 6, label = paste0(n, "  ", tahap)), hjust = 0, family = FONT, fontface = "bold",
            size = 10.5 * PT, colour = c(W$ink, W$ink, W$ink, W$ink, "#0E1A30")) +
  geom_text(aes(x = n + 8, label = buang), hjust = 0, family = FONT, size = 10 * PT, colour = W$mute) +
  scale_x_continuous(limits = c(0, 760), expand = c(0, 0)) + tema +
  theme(axis.text = element_blank(), axis.title = element_blank(), panel.grid.major = element_blank())
simpan(p, "fig_alur", 126, 34)

# 7b. Status kerja: satu titik = satu responden unik
kol <- 40
st <- data.frame(status = factor(c(rep("Penuh waktu", a$n_penuh), rep("Paruh waktu", a$n_paruh),
                                   rep("Tidak bekerja", a$n_tidak)),
                                 levels = c("Tidak bekerja", "Paruh waktu", "Penuh waktu")))
st$x <- (seq_len(nrow(st)) - 1) %% kol; st$y <- -((seq_len(nrow(st)) - 1) %/% kol)
lab_st <- c(paste0("Tidak bekerja (", a$n_tidak, ")"), paste0("Paruh waktu (", a$n_paruh, ")"),
            paste0("Penuh waktu (", a$n_penuh, ")"))
p <- ggplot(st, aes(x, y, colour = status)) + geom_point(size = 2.1, shape = 16) +
  scale_colour_manual(values = c(W$tidak, W$kerja, W$penuh), labels = lab_st) +
  coord_equal() + tema +
  theme(axis.text = element_blank(), axis.title = element_blank(), panel.grid.major = element_blank()) +
  guides(colour = guide_legend(override.aes = list(size = 4)))
simpan(p, "fig_status", 126, 50)

# 7c. Histogram jam belajar
hj <- data.frame(jam = jam_valid); thr <- a$B_thr
# garis median/rata-rata berhenti di puncak batangnya agar tidak menembus angka frekuensi
tinggi_bin <- function(x) sum(jam_valid >= 5 * floor(x / 5) & jam_valid < 5 * floor(x / 5) + 5)
p <- ggplot(hj, aes(jam)) +
  annotate("rect", xmin = -Inf, xmax = thr, ymin = -Inf, ymax = Inf, fill = W$rendah, alpha = .13) +
  annotate("rect", xmin = thr, xmax = Inf, ymin = -Inf, ymax = Inf, fill = W$tinggi, alpha = .09) +
  geom_histogram(binwidth = 5, boundary = 0, closed = "left", fill = W$tidak, colour = "#16253F", linewidth = .4) +
  annotate("segment", x = a$jam_median, xend = a$jam_median, y = 0, yend = tinggi_bin(a$jam_median), colour = W$ink, linewidth = .9) +
  annotate("segment", x = a$jam_mean, xend = a$jam_mean, y = 0, yend = tinggi_bin(a$jam_mean), colour = W$aksen, linewidth = .9, linetype = "22") +
  stat_bin(binwidth = 5, boundary = 0, closed = "left", geom = "text",
           aes(label = ifelse(after_stat(count) > 0, after_stat(count), "")),
           vjust = -.35, size = 10 * PT, colour = W$ink, family = FONT, fontface = "bold") +
  annotate("text", x = 83, y = Inf, vjust = 1.5, hjust = 1, family = FONT, size = 10 * PT,
           fontface = "bold", colour = W$ink,
           label = paste0("— median ", teks$jam_median, " jam (batas rendah | tinggi)")) +
  annotate("text", x = 83, y = Inf, vjust = 3.2, hjust = 1, family = FONT, size = 10 * PT,
           fontface = "bold", colour = W$aksen, label = paste0("- - rata-rata ", teks$jam_mean, " jam")) +
  annotate("text", x = 83, y = Inf, vjust = 4.9, hjust = 1, family = FONT, size = 10 * PT, colour = W$mute,
           label = paste0("n = ", a$n_jam_valid, "  ·  menceng kanan")) +
  scale_x_continuous(breaks = seq(0, 80, 10), limits = c(0, 85), expand = c(0, 0)) +
  scale_y_continuous(expand = expansion(mult = c(0, .14))) +
  labs(x = "Jam belajar per minggu", y = "Jumlah mahasiswa") + tema
simpan(p, "fig_hist", 126, 49)

# 7d. Raincloud IPK menurut status kerja (semua titik tampil, termasuk pencilan)
lab_kerja <- c(paste0("Tidak bekerja\nn = ", a$A_n1), paste0("Bekerja\nn = ", a$A_n2))
rata_kel <- data.frame(kerja = factor(levels(dk$kerja), levels = levels(dk$kerja)), ipk = c(a$A_m1, a$A_m2))
pencilan <- dk[which.min(dk$ipk), ]
p <- ggplot(dk, aes(x = kerja, y = ipk, fill = kerja, colour = kerja)) +
  stat_halfeye(density = "bounded", trim = TRUE, adjust = .8, width = .55, justification = -.28, .width = 0, point_colour = NA,
               slab_alpha = .55, colour = NA) +
  geom_boxplot(width = .13, outlier.shape = NA, fill = NA, colour = W$ink, linewidth = .45) +
  geom_point(aes(x = as.numeric(kerja) - .24), position = position_jitter(width = .07, height = 0, seed = 1),
             size = 1.1, alpha = .65, shape = 16) +
  geom_point(data = rata_kel, shape = 23, size = 2.6, fill = "white", colour = "#0E1A30", stroke = .6) +
  annotate("text", x = as.numeric(pencilan$kerja) - .19, y = pencilan$ipk, hjust = 0, family = FONT,
           size = 10 * PT, colour = W$mute, label = paste("pencilan", teks$pencilan_ipk, "(tetap dipakai)")) +
  annotate("text", x = 2.55, y = 1.95, hjust = 1, family = FONT, size = 10 * PT, colour = W$mute,
           label = "◆ = rata-rata   kotak = median & kuartil") +
  scale_fill_manual(values = c(W$tidak, W$kerja), guide = "none") +
  scale_colour_manual(values = c(W$tidak, W$kerja), guide = "none") +
  scale_x_discrete(labels = lab_kerja) +
  scale_y_continuous(limits = c(1, 4.05), breaks = seq(1, 4, .5), labels = angka_id(1)) +
  labs(x = NULL, y = "IPK") + tema + theme(axis.text.x = element_text(colour = W$ink, size = 10.5, face = "bold"))
simpan(p, "fig_rain", 126, 49)

# 7e. Scatter jam belajar dan IPK
df_urut <- df[order(df$kerja == "Bekerja"), ]                 # titik "Bekerja" digambar paling atas
p <- ggplot(df_urut, aes(jam, ipk, colour = kerja)) +
  geom_point(position = position_jitter(width = .35, height = 0, seed = 2), size = 1.5, alpha = .6, shape = 16) +
  geom_smooth(aes(group = 1), method = "lm", formula = y ~ x, se = FALSE, colour = W$ink,
              linewidth = .6, linetype = "22") +
  annotate("text", x = 84, y = 1.15, hjust = 1, family = FONT, size = 10.5 * PT, fontface = "bold", colour = W$ink,
           label = paste0("r = ", teks$r_pearson, "  ·  n = ", a$n_analisis)) +
  scale_colour_manual(values = c(W$tidak, W$kerja)) +
  scale_x_continuous(breaks = seq(0, 80, 10), limits = c(-1, 85)) +
  scale_y_continuous(limits = c(1, 4.05), breaks = seq(1, 4, .5), labels = angka_id(1)) +
  labs(x = "Jam belajar per minggu", y = "IPK") + tema +
  guides(colour = guide_legend(override.aes = list(size = 3.5, alpha = 1)))
simpan(p, "fig_scatter", 126, 49)

# 7f. SK 1 populasi
s1 <- data.frame(
  par = factor(c(paste0("Rata-rata IPK  ·  n = ", a$n_ipk_valid),
                 paste0("Rata-rata jam belajar per minggu  ·  n = ", a$n_jam_valid),
                 paste0("Proporsi mahasiswa bekerja  ·  n = ", a$n_unik))),
  est = c(a$ipk_mean, a$jam_mean, 100 * a$prop_est), lo = c(a$ipk_lo, a$jam_lo, 100 * a$prop_lo),
  hi = c(a$ipk_hi, a$jam_hi, 100 * a$prop_hi),
  t_est = c(teks$ipk_mean, paste(teks$jam_mean, "jam"), teks$prop_est),
  t_lo = c(teks$ipk_lo, teks$jam_lo, teks$prop_lo), t_hi = c(teks$ipk_hi, teks$jam_hi, teks$prop_hi),
  warna = c(W$tidak, W$rendah, W$kerja))
s1$par <- factor(s1$par, levels = s1$par)
s1$lebar <- s1$hi - s1$lo
p <- ggplot(s1, aes(y = 0)) +
  geom_blank(aes(x = lo - .55 * lebar)) + geom_blank(aes(x = hi + .55 * lebar)) +
  geom_segment(aes(x = lo, xend = hi, yend = 0, colour = warna), linewidth = 2.6, lineend = "round") +
  geom_point(aes(x = est), size = 3.0, colour = "white") +
  geom_text(aes(x = est, y = 1.8, label = t_est), vjust = 0, family = FONT, fontface = "bold", size = 11.5 * PT, colour = W$ink) +
  geom_text(aes(x = lo - .06 * lebar, y = 0, label = t_lo), hjust = 1, family = FONT, size = 10 * PT, colour = W$mute) +
  geom_text(aes(x = hi + .06 * lebar, y = 0, label = t_hi), hjust = 0, family = FONT, size = 10 * PT, colour = W$mute) +
  scale_colour_identity() + scale_y_continuous(limits = c(-1.1, 4.3)) +
  facet_wrap(~par, ncol = 1, scales = "free_x") + tema +
  labs(caption = "Tiap panel memakai skala sendiri; titik = taksiran, batang = SK 95%") +
  theme(axis.text = element_blank(), axis.title = element_blank(), panel.grid.major = element_blank(),
        panel.spacing = unit(1, "mm"), plot.caption = element_text(colour = W$mute, size = 10, hjust = 0))
simpan(p, "fig_sk1", 126, 49)

# 7g. Forest plot SK 2 populasi + skenario sensitivitas
y_utama <- c(A = 2, B = 1)
garis <- rbind(
  data.frame(kel = "A", y = y_utama["A"] - .13 - .045 * (seq_len(nrow(sens) - 1) - 1),
             lo = sens$A_lo[-1], hi = sens$A_hi[-1]),
  data.frame(kel = "B", y = y_utama["B"] - .13 - .045 * (seq_len(nrow(sens) - 1) - 1),
             lo = sens$B_lo[-1], hi = sens$B_hi[-1]))
utama <- data.frame(kel = c("A", "B"), y = y_utama, est = c(a$A_diff, a$B_diff), lo = c(a$A_lo, a$B_lo),
                    hi = c(a$A_hi, a$B_hi), warna = c(W$kerja, W$tinggi),
                    lab = c(paste0(teks$A_diff, "   [", teks$A_lo, " ; ", teks$A_hi, "]"),
                            paste0(teks$B_diff, "   [", teks$B_lo, " ; ", teks$B_hi, "]")),
                    nama = c(paste0("A  Tidak bekerja − Bekerja  (n ", a$A_n1, " vs ", a$A_n2, ")"),
                             paste0("B  Belajar > ", teks$B_thr, " jam − ≤ ", teks$B_thr,
                                    " jam  (n ", a$B_n1, " vs ", a$B_n2, ")")))
x_kiri <- min(c(garis$lo, utama$lo)) - .04; x_kanan <- max(c(garis$hi, utama$hi)) + .02
utama$nama <- sub("  \\(", "\n(", utama$nama)
p <- ggplot() +
  geom_vline(xintercept = 0, colour = W$nol, linewidth = .8, linetype = "42") +
  annotate("text", x = .004, y = 2.55, hjust = 0, label = "0 = tidak ada selisih", family = FONT,
           fontface = "bold", size = 10.5 * PT, colour = W$nol) +
  annotate("text", x = c(-.004, .004), y = .47, hjust = c(1, 0), family = FONT, size = 10 * PT, colour = W$mute,
           label = c("← kel. kedua lebih tinggi", "kel. pertama lebih tinggi →")) +
  geom_segment(data = garis, aes(x = lo, xend = hi, y = y, yend = y), colour = W$mute, alpha = .5, linewidth = .5) +
  geom_segment(data = utama, aes(x = lo, xend = hi, y = y, yend = y, colour = warna), linewidth = 3.4, lineend = "round") +
  geom_point(data = utama, aes(x = est, y = y), size = 4.2, colour = "white") +
  geom_text(data = utama, aes(x = x_kanan + .008, y = y, label = lab), hjust = 0, family = FONT, fontface = "bold",
            size = 11.5 * PT, colour = W$ink) +
  annotate("text", x = x_kanan + .008, y = 2.55, hjust = 0, family = FONT, size = 10 * PT, colour = W$mute,
           label = "selisih     [SK 95%]") +
  coord_cartesian(clip = "off") +
  scale_colour_identity() +
  scale_x_continuous(labels = angka_id(2), breaks = seq(-.1, .25, .05),
                     limits = c(x_kiri, x_kanan + .23), expand = c(0, 0)) +
  scale_y_continuous(limits = c(.4, 2.65), breaks = utama$y, labels = utama$nama) +
  labs(x = "Selisih rata-rata IPK (poin)", y = NULL,
       caption = paste0("Garis tebal: SK 95% Welch.  Garis tipis: ", a$sens_k, " skenario lain (1 di antaranya rumus z versi lama), ",
                        teks$sens_semua_memuat0, " memuat 0.")) + tema +
  theme(axis.text.y = element_text(colour = W$ink, size = 11.5, face = "bold", hjust = 0, lineheight = 1.1),
        panel.grid.major.y = element_blank(),
        plot.caption = element_text(colour = W$mute, size = 10, hjust = 0), plot.caption.position = "plot")
simpan(p, "fig_sk2", 267, 74)

# -----------------------------------------------------------------------------
# 8. Ringkasan di konsol
# -----------------------------------------------------------------------------
cat("\nSK 1 populasi (95%)\n")
cat(sprintf("  Rata-rata IPK        n=%d  %s  [%s ; %s]\n", a$n_ipk_valid, teks$ipk_mean, teks$ipk_lo, teks$ipk_hi))
cat(sprintf("  Rata-rata jam/minggu n=%d  %s  [%s ; %s]\n", a$n_jam_valid, teks$jam_mean, teks$jam_lo, teks$jam_hi))
cat(sprintf("  Proporsi bekerja     n=%d  %s  [%s ; %s]\n", a$n_unik, teks$prop_est, teks$prop_lo, teks$prop_hi))
cat("SK 2 populasi (95%, Welch): A n =", a$A_n1 + a$A_n2, "(IPK valid), B n =", a$n_analisis, "(IPK & jam valid)\n")
cat(sprintf("  A tidak bekerja - bekerja : %s  [%s ; %s]\n", teks$A_diff, teks$A_lo, teks$A_hi))
cat(sprintf("  B > %s jam - <= %s jam      : %s  [%s ; %s]\n", teks$B_thr, teks$B_thr, teks$B_diff, teks$B_lo, teks$B_hi))
for (k in c("A", "B")) {
  m0 <- angka[[paste0(k, "_lo")]] <= 0 && angka[[paste0(k, "_hi")]] >= 0
  cat("Kesimpulan", k, ":", if (m0) "selang memuat 0 -> belum cukup bukti rata-rata IPK berbeda."
                         else "selang tidak memuat 0 -> ada bukti rata-rata IPK berbeda.", "\n")
}
cat("Sensitivitas:", teks$sens_semua_memuat0, "dari", a$sens_k, "skenario lain tetap memuat 0.\n")
