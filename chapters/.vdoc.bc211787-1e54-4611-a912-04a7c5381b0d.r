#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
uji_z1 <- function(x, mu0, sigma, arah = c("dua", "kanan", "kiri")) {
  arah <- match.arg(arah)
  z <- (mean(x) - mu0) / (sigma / sqrt(length(x)))
  p <- switch(arah,
              dua = 2 * pnorm(-abs(z)),
              kanan = 1 - pnorm(z),
              kiri = pnorm(z))
  c(mean_sampel = mean(x), z = z, p_value = p)
}

set.seed(111)
berat <- round(rnorm(36, mean = 247.8, sd = 6), 1) #kemasankopi;sigmamesin=6 g
round(uji_z1(berat, mu0= 250, sigma= 6), 4)
#
#
#
#
#
#
#
#
#
#
#
#
#
uji_z2 <-function(x1,x2,sigma1= sd(x1), sigma2= sd(x2), selisih0= 0, conf=
0.95){ ↪
se <-sqrt(sigma1^2/ length(x1) +sigma2^2 /length(x2))
d <-mean(x1)-mean(x2)
z <-(d-selisih0)/ se
ci <-d +c(-1, 1) *qnorm(1-(1-conf) / 2)* se
c(selisih = d, SE= se,z=z, p_value= 2* pnorm(-abs(z)),CI_bawah=ci[1],
CI_atas= ci[2]) ↪
}
set.seed(112)
bandung <-round(rlnorm(420,log(185000), 0.5),-2)
surabaya <-round(rlnorm(380,log(172000), 0.5),-2)
c(Mean_Bandung= mean(bandung),Mean_Surabaya=mean(surabaya))
#
#
#
round(uji_z2(bandung, surabaya), 4)
```
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
df_list <- c(2, 5, 10, 30, 100)
data.frame(df = df_list,
t_kritis_dua_arah_5pct = round(qt(0.975, df_list), 3),
P_T_lebih_dari_1.96 = round(2 * pt(-1.96, df_list), 4))
knitr::kable(tabel_df, caption = "Nilai kritis distribusi t")
#
#
#
curve(dt(x, df = 2), from = -4, to = 4, lwd = 2,
      ylim = c(0, 0.42), main = "Perbandingan Distribusi Normal dan t",
      xlab = "Nilai", ylab = "Kepadatan")
curve(dt(x, df = 5), add = TRUE, lwd = 2, lty = 2)
curve(dt(x, df = 30), add = TRUE, lwd = 2, lty = 3)
curve(dnorm(x), add = TRUE, lwd = 2, lty = 4)
legend("topright",
       legend = c("t df=2", "t df=5", "t df=30", "Normal"),
       lty = 1:4, lwd = 2, bty = "n")
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
set.seed(113)
contoh_normal <- rnorm(30, 50, 10)
contoh_menceng <- rexp(30, 0.1)
contoh_outlier <- c(rnorm(29, 50, 5), 95)

par(mfrow = c(1, 3), mar = c(4, 4, 3, 1))
qqnorm(contoh_normal, main = "Data Normal", pch = 16)
qqline(contoh_normal, col = "red", lwd = 2)
qqnorm(contoh_menceng, main = "Menjulur Kanan", pch = 16)
qqline(contoh_menceng, col = "red", lwd = 2)
qqnorm(contoh_outlier, main = "Ada Outlier", pch = 16)
qqline(contoh_outlier, col = "red", lwd = 2)
par(mfrow = c(1, 1))
#
#
#
#
#
#
#
#
#
tiket <- c(22.5, 27.1, 25.8, 19.4, 30.2, 26.7, 24.9, 21.3, 28.4,
26.0, 23.7, 29.5, 25.1, 22.8, 27.9, 24.4, 31.0, 26.3)
round(c(n = length(tiket), Mean = mean(tiket), SD = sd(tiket)), 3)
#
#
#
#
#
#
par(mfrow = c(1, 2))
hist(tiket, breaks = 6, col = "#9ecae1", border = "white", main = "Waktupenyelesaian", 
xlab = "Jam")
qqnorm(tiket, pch = 16, col = "#4C72B0"); qqline(tiket, col = "firebrick", lwd = 2)
```
#
par(mfrow = c(1, 1))
```
#
#
#
#
#
n_t
<- length(tiket)
t_hit <- (mean(tiket)- 24) / (sd(tiket) / sqrt(n_t))
df_t <- n_t- 1
c(t = round(t_hit, 4), df = df_t, t_kritis = round(qt(0.95, df_t), 4),
p_value = round(1- pt(t_hit, df_t), 4))
#
#
#
#
t.test(tiket, mu = 24, alternative = "greater")
#
#
#
#
#
round(t.test(tiket)$conf.int, 2)
```
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
set.seed(114)
desain_A <- round(rnorm(28, mean = 74, sd = 14), 1)
desain_B <- round(rnorm(32, mean = 65, sd = 11), 1)

ringkas <- function(x) {
  c(n = length(x), Mean = mean(x), SD = sd(x), Median = median(x))
}

tabel_checkout <- round(rbind(
  A_lama = ringkas(desain_A),
  B_baru = ringkas(desain_B)
), 2)
knitr::kable(tabel_checkout, caption = "Ringkasan waktu checkout (detik)")
#
#
#
boxplot(list("A (lama)" = desain_A, "B (baru)" = desain_B),
        horizontal = TRUE, col = c("wheat", "skyblue"),
        main = "Perbandingan Waktu Checkout",
        xlab = "Waktu checkout (detik)", las = 1)
stripchart(list(desain_A, desain_B), add = TRUE,
           method = "jitter", pch = 16, col = "darkgray")
#
#
#
#
#
#
#
n1 <- length(desain_A); n2 <- length(desain_B)
v1 <- var(desain_A);
v2 <- var(desain_B)
se_w <- sqrt(v1 / n1 + v2 / n2)
t_w <- (mean(desain_A)- mean(desain_B)) / se_w
df_w <- (v1 / n1 + v2 / n2)^2 / ((v1 / n1)^2 / (n1- 1) + (v2 / n2)^2 / (n2- 1))
c(selisih = round(mean(desain_A)- mean(desain_B), 3), SE = round(se_w, 3),
t = round(t_w, 4), df = round(df_w, 2), p_value = signif(2 * pt(-abs(t_w),
df_w), 4))
#
#
#
#
#
t.test(desain_A, desain_B) # Welch (bawaan)
#
#
#
t.test(desain_A, desain_B, var.equal = TRUE)$p.value # pooled, sebagai pembanding
#
#
#
#
#
#
#
#
#
#
#
#
#
#
cohen_d <- function(x, y) {
sp <- sqrt(((length(x)- 1) * var(x) + (length(y)- 1) * var(y)) / (length(x) +
length(y)- 2))
(mean(x)- mean(y)) / sp
}
round(cohen_d(desain_A, desain_B), 3)
#
#
#
#
#
#
#
#
#
#
set.seed(115)
sim_tipe1 <- replicate(5000, {
x <- rnorm(10, 50, 15) # kelompok kecil, SD besar
y <- rnorm(40, 50, 5)
# kelompok besar, SD kecil
c(Pooled = t.test(x, y, var.equal = TRUE)$p.value <= 0.05,
Welch = t.test(x, y)$p.value <= 0.05)
})
round(rowMeans(sim_tipe1), 3) # seharusnya sekitar 0.05
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
pelatihan <- data.frame(
karyawan = paste0("K", sprintf("%02d", 1:12)),
sebelum = c(52, 68, 45, 71, 60, 55, 80, 48, 63, 58, 74, 66),
sesudah = c(58, 72, 50, 74, 67, 57, 84, 55, 66, 65, 77, 70)
)
pelatihan$selisih <- pelatihan$sesudah- pelatihan$sebelum
pelatihan
#
#
#
round(c(Mean_selisih=mean(pelatihan$selisih), SD_selisih=
sd(pelatihan$selisih)),3)
#
#
#
par(mfrow = c(1, 2))
matplot(t(pelatihan[, c("sebelum", "sesudah")]),
        type = "b", pch = 16, lty = 1,
        xaxt = "n", xlim = c(0.8, 2.2),
        ylab = "Skor tes", main = "Skor Setiap Karyawan")
axis(1, at = 1:2, labels = c("Sebelum", "Sesudah"))
hist(pelatihan$selisih, breaks = seq(0, 8, by = 1),
     col = "lightgreen", main = "Distribusi Selisih",
     xlab = "Sesudah - Sebelum")
abline(v = 0, col = "red", lwd = 2, lty = 2)
par(mfrow = c(1, 1))
#
#
#
#
#
#
#
d <- pelatihan$selisih
t_d <- mean(d) / (sd(d) / sqrt(length(d)))
data.frame(t = round(t_d, 4), df = length(d)- 1, p_value = signif(1- pt(t_d,
length(d)- 1), 4))
```
#
t.test(pelatihan$sesudah, pelatihan$sebelum, paired = TRUE, alternative =
"greater")
#
#
#
#
#
able(data.frame(
Analisis = c("Berpasangan (benar)", "Independen (keliru)"),
t = round(c(t.test(pelatihan$sesudah, pelatihan$sebelumpaired =
TRUE)$statistic,
t.test(pelatihan$sesudah, pelatihan$sebelum)$statistic), 3),
p_value = signif(c(t.test(pelatihan$sesudah, pelatihan$sebelum, paired =
TRUE)$p.value,
t.test(pelatihan$sesudah, pelatihan$sebelum)$p.value), 3)
), caption = "Data sama, desain analisis berbeda (dua arah)")
#
#
#
#
#
#
#
#
#
#
round(c(SD_skor_sebelum = sd(pelatihan$sebelum), SD_selisih =
sd(pelatihan$selisih)), 2)
```
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
hasil <- t.test(desain_A, desain_B)
c(t = unname(hasil$statistic), df = unname(hasil$parameter), p = hasil$p.value)
```
#
hasil$conf.int
```
#
hasil$estimate
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
set.seed(2026)
n_lur <- 20
n_dar <- 24
kasus <- data.frame(
  format = c(rep("Luring", n_lur), rep("Daring", n_dar)),
  pre = round(c(rnorm(n_lur, 58, 10), rnorm(n_dar, 57, 11)))
)
kasus$post <- round(kasus$pre +
  ifelse(kasus$format == "Luring",
         rnorm(n_lur, 14, 5), rnorm(n_dar, 10, 6)))
kasus$gain <- kasus$post - kasus$pre

aggregate(cbind(pre, post, gain) ~ format, data = kasus, FUN = function(v)
round(mean(v), 2))

knitr::kable(ringkasan_kasus, digits = 2,
             caption = "Rata-rata pre-test, post-test, dan gain")
#
#
#
#
#
#
#
q1 <- t.test(kasus$post, mu = 70, alternative = "greater")
q1
#
#
#
round(t.test(kasus$post)$conf.int, 2)
#
#
#
#
#
#
#
q2 <- t.test(kasus$post, kasus$pre,
             paired = TRUE, alternative = "greater")
q2
#
#
#
round(t.test(kasus$gain)$conf.int, 2) # CI dua sisi untuk rata-rata kenaikan
#
#
#
#
#
#
#
#
gain_lur <- kasus$gain[kasus$format == "Luring"]
gain_dar <- kasus$gain[kasus$format == "Daring"]
boxplot(list(Luring = gain_lur, Daring = gain_dar), col = c("#a1d99b", "#9ecae1"),
ylab = "Kenaikan skor (post- pre)", main = "Kenaikan Skor menurut Format
Pelatihan")
#
#
#
q3 <- t.test(gain_lur, gain_dar)
q3
```
#
round(cohen_d(gain_lur, gain_dar), 3)
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
sleep_wide <- reshape(sleep, idvar = "ID", timevar = "group", direction = "wide")
names(sleep_wide) <- c("ID", "obat1", "obat2")
sleep_wide$selisih <- sleep_wide$obat2- sleep_wide$obat1
sleep_wide
#
#
#
#
#
#
#
#
t.test(sleep_wide$obat2, sleep_wide$obat1, paired = TRUE)
```
#
t.test(sleep_wide$obat2, sleep_wide$obat1)$p.value
```
#
#
#
#
#
qqnorm(sleep_wide$selisih, pch = 16, col = "#4C72B0", main = "QQ-plot selisih
(obat2- obat1)")
qqline(sleep_wide$selisih, col = "firebrick", lwd = 2)
#
#
#
#
#
#
#
#
#
#
#
#
tg <- subset(ToothGrowth, dose == 0.5)
tapply(tg$len, tg$supp, function(v) round(c(n = length(v), Mean = mean(v), SD =
sd(v)), 2))
#
#
#
hasil_tg <- t.test(len ~ supp, data = tg)
hasil_tg
#
#
#
round(cohen_d(tg$len[tg$supp == "OJ"], tg$len[tg$supp == "VC"]), 2)
#
#
#
#
#
#
#
#
#
#
#
vc2 <- ToothGrowth$len[ToothGrowth$supp == "VC" & ToothGrowth$dose == 2]
t.test(vc2, mu = 25)
#
#
#
#
#
#
#
#
#
#
#
#
#Kunci jawaban:
#(1) Uji t duasampelindependen(Welch)
#(2) Uji t berpasangan
#(3) Uji z satusampel
#(4) Uji t berpasangan--pasanganhulu-hilirpadaHARIYANGSAMA
# (kondisi cuacaharianmemengaruhikeduanya)
#
#
#
#
#
#
# Kunci jawaban:
t <-(103.2-100)/ (6.4/ sqrt(16)) #=2.0
qt(0.975, 15) #tkritis=2.131
2 *pt(-abs(t),15) #p=0.064->gagalmenolakH0pada5%
#Catatan:dengan z(keliru),p = 0.0455->"signifikan".Pentingnyamemakait
untuk n kecil!
#
#
#
#
#
#
sp <- sqrt((11 * 5^2 + 14 * 6^2) / 25)
t_C <- (45 - 40) / (sp * sqrt(1/12 + 1/15))
df_C <- 12 + 15 - 2
p_C <- 2 * pt(-abs(t_C), df_C)
d_C <- (45 - 40) / sp

data.frame(sp = sp, t = t_C, df = df_C,
           p_value = p_C, cohens_d = d_C)
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
#
