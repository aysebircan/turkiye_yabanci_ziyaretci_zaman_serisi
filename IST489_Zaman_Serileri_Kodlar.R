# =====================================================================
# İST489 Zaman Serileri Analizi - Ara Sınav Ödevi
# Türkiye'den çıkış yapan yabancı ziyaretçi sayısı (TCMB EVDS, TP.SGEGI.K6)
# Aylık veri, 2003:01 - 2011:12
# Hazırlayanlar: Ayşe Bircan, Melih Sayar
#
# Çalıştırmadan önce:
#  - EVDS_28-11-2026.xlsx dosyası çalışma dizininde olmalıdır
#  - Paketler bir kez kurulmalıdır:
#    install.packages(c("readxl", "forecast", "tseries", "lmtest", "nortest"))
# =====================================================================

# =====================================================================
# 1. VERİNİN AKTARILMASI
# =====================================================================
library(readxl)
library(forecast)
library(tseries)
library(lmtest)
library(nortest)
options(width = 90)   # konsol çıktısının genişliği

# Veriyi okuma (EVDS dosyasının alt kısmındaki açıklama satırları alınmaz)
veri <- read_excel("EVDS_28-11-2026.xlsx", n_max = 108)
veri <- as.data.frame(veri[, 1:2])
names(veri) <- c("Tarih", "Ziyaretci")
veri$Ziyaretci <- as.numeric(veri$Ziyaretci) / 1000   # bin kişi

head(veri)
tail(veri)
dim(veri)
summary(veri$Ziyaretci)
sum(is.na(veri$Ziyaretci))

# Aylık zaman serisi (frequency = 12)
y <- ts(veri$Ziyaretci, start = c(2003, 1), frequency = 12)
n <- length(y)   # 108 gözlem
h <- 12          # 2012 yılı için 12 aylık öngörü
t <- 1:n         # zaman değişkeni

# =====================================================================
# YARDIMCI FONKSİYONLAR
# =====================================================================
# Hata ölçüleri (orijinal ölçekte)
olcutler <- function(gercek, tahmin) {
  d <- na.omit(cbind(gercek, tahmin))
  e <- d[, 1] - d[, 2]
  c(HKO = mean(e^2), RMSE = sqrt(mean(e^2)), MAE = mean(abs(e)),
    MAPE = mean(abs(e / d[, 1])) * 100)
}

# Hata serisinin otokorelasyon tablosu (SPSS biçiminde)
acf_tablo <- function(e, maxlag = 24, fitdf = 0) {
  e <- na.omit(as.numeric(e))
  r <- acf(e, lag.max = maxlag, plot = FALSE)$acf[-1]
  se <- sqrt((1 + 2 * c(0, cumsum(r^2)[-maxlag])) / length(e))
  Q <- sapply(1:maxlag, function(k) Box.test(e, lag = k, type = "Ljung-Box")$statistic)
  sd <- 1:maxlag - fitdf
  p <- ifelse(sd > 0, 1 - pchisq(Q, pmax(sd, 1)), NA)
  data.frame(Gecikme = 1:maxlag, Otokorelasyon = round(r, 3), Std.Hata = round(se, 3),
             Box.Ljung = round(Q, 2), sd = ifelse(sd > 0, sd, NA), p = round(p, 3))
}

# 1) Orijinal seri ve tahmin serisi grafiği
uyum_grafigi <- function(tahmin, baslik) {
  ts.plot(y, tahmin, col = c("black", "red"), lty = c(1, 2), lwd = 2,
          xlab = "Zaman", ylab = "Bin kişi", main = baslik)
  legend("topleft", c("Orijinal seri", "Tahmin serisi"), col = c("black", "red"),
         lty = c(1, 2), lwd = 2, bty = "n")
}

# 2) Orijinal seri, tahmin serisi, alt ve üst güven sınırları ile 2012 öngörüsü
guven_grafigi <- function(tahmin, alt, ust, ongoru, ong_alt, ong_ust, baslik) {
  ts.plot(y, tahmin, alt, ust, ongoru, ong_alt, ong_ust,
          col = c("black", "red", "blue", "blue", "darkgreen", "darkgreen", "darkgreen"),
          lty = c(1, 1, 3, 3, 1, 2, 2), lwd = c(2, 1.5, 1.5, 1.5, 2, 1.5, 1.5),
          xlab = "Zaman", ylab = "Bin kişi", main = baslik)
  abline(v = 2012, col = "grey50", lty = 2)
  legend("topleft", c("Orijinal seri", "Tahmin serisi", "Alt / üst güven sınırı",
                      "2012 öngörüsü", "Öngörünün güven sınırları"),
         col = c("black", "red", "blue", "darkgreen", "darkgreen"),
         lty = c(1, 1, 3, 1, 2), lwd = 2, bty = "n", cex = 0.8)
}

# 3) Hata serisinin ACF ve PACF grafikleri
hata_grafigi <- function(hata, baslik) {
  par(mfrow = c(1, 2))
  Acf(na.omit(hata), lag.max = 36, main = paste0(baslik, ": Hata ACF"), xlab = "Gecikme")
  Pacf(na.omit(hata), lag.max = 36, main = paste0(baslik, ": Hata PACF"), xlab = "Gecikme")
  par(mfrow = c(1, 1))
}

# =====================================================================
# 2. ZAMAN SERİSİ GRAFİKLERİ
# =====================================================================
# Zaman serisi grafiği
ts.plot(y, lwd = 2, xlab = "Zaman", ylab = "Bin kişi",
        main = "Türkiye'den Çıkış Yapan Yabancı Ziyaretçi Sayısı (2003:01-2011:12)")

# Mevsimsel grafik (her çizgi bir yıl)
seasonplot(y, year.labels = TRUE, year.labels.left = TRUE, col = rainbow(9),
           main = "Mevsimsel Grafik", xlab = "Ay", ylab = "Bin kişi")

# Orijinal serinin ACF ve PACF grafikleri
par(mfrow = c(1, 2))
Acf(y, lag.max = 42, ylim = c(-1, 1), lwd = 3, main = "Orijinal Seri ACF")
Pacf(y, lag.max = 42, ylim = c(-1, 1), lwd = 3, main = "Orijinal Seri PACF")
par(mfrow = c(1, 1))

# Yıllık toplamlar (bin kişi)
aggregate(y, FUN = sum)

# =====================================================================
# 2. DURAĞANLIK ANALİZİ
# =====================================================================
# Varyansı dengelemek için doğal logaritma dönüşümü
BoxCox.lambda(y)
ly <- log(y)

# Orijinal (logaritmik) seri için ADF testi
adf.test(ly)

# Mevsimsel fark ve birinci fark gereksiniminin belirlenmesi
nsdiffs(ly)                        # gerekli mevsimsel fark sayısı (D)
ndiffs(diff(ly, lag = 12))         # mevsimsel farktan sonra gerekli fark sayısı (d)

# Birinci dereceden fark (d = 1)
ly_d <- diff(ly, differences = 1)
par(mfrow = c(1, 2))
Acf(ly_d, lag.max = 42, ylim = c(-1, 1), lwd = 3, main = "1. Fark ACF")
Pacf(ly_d, lag.max = 42, ylim = c(-1, 1), lwd = 3, main = "1. Fark PACF")
par(mfrow = c(1, 1))

# Birinci fark ve birinci mevsimsel fark (d = 1, D = 1)
ly_dD <- diff(ly_d, lag = 12)
ts.plot(ly_dD, xlab = "Zaman", ylab = "", lwd = 1.5,
        main = "1. Fark ve 1. Mevsimsel Farkı Alınmış Logaritmik Seri")
abline(h = 0, col = "grey50", lty = 2)
adf.test(ly_dD)

# =====================================================================
# 3. PERİYOT VE MEVSİMSELLİK TESTİ
# =====================================================================
# Periyodun bulunması: trend bileşeni çıkarılır, kalan serinin ACF'si incelenir
trend_model <- tslm(y ~ trend)
periyot <- y - trend_model$fitted.values
Acf(periyot, lag.max = 42, ylim = c(-1, 1), lwd = 3, main = "Trendden Arındırılmış Seri ACF")

# Mevsimsellik testi (Kruskal-Wallis): trendden arındırılmış değerler aylara göre farklı mı?
kruskal.test(as.numeric(periyot) ~ cycle(y))

# =====================================================================
# 3.1 TOPLAMSAL AYRIŞTIRMA
# =====================================================================
# Merkezsel hareketli ortalama (12 dönemlik)
y_ma <- ma(y, order = 12, centre = TRUE)

# Mevsimsel bileşen (toplamsal)
Mevsim1 <- y - y_ma

# Her bir ay için ortalama mevsimsel bileşen
donemort1 <- t(matrix(data = Mevsim1, nrow = 12))
colMeans(donemort1, na.rm = TRUE)
sum(colMeans(donemort1, na.rm = TRUE))
mean(colMeans(donemort1, na.rm = TRUE))

# Mevsimsel endeksler (toplamları 0 olacak şekilde düzeltilir)
endeks1 <- colMeans(donemort1, na.rm = TRUE) - mean(colMeans(donemort1, na.rm = TRUE))
round(endeks1, 2)
sum(endeks1)
indeks1 <- ts(rep(endeks1, length.out = n), start = start(y), frequency = 12)

# Mevsimsellikten arındırılmış seri ve trend doğrusu
trenthata1 <- y - indeks1
trent1 <- tslm(trenthata1 ~ trend)
summary(trent1)

# Tahmin ve hata serileri
tahmin1 <- indeks1 + trent1$fitted.values
hata1 <- y - tahmin1
olcutler(y, tahmin1)

# Güven sınırları: tahmin ± 1,96·√HKO
sd1 <- sqrt(mean(hata1^2))
alt1 <- tahmin1 - 1.96 * sd1
ust1 <- tahmin1 + 1.96 * sd1

# 2012 öngörüsü: trend doğrusu uzatılır, mevsimsel endeks eklenir
ong1 <- forecast(trent1, h = h)$mean + endeks1
ong1_alt <- ong1 - 1.96 * sd1
ong1_ust <- ong1 + 1.96 * sd1

uyum_grafigi(tahmin1, "Toplamsal Ayrıştırma: Orijinal ve Tahmin Serisi")
guven_grafigi(tahmin1, alt1, ust1, ong1, ong1_alt, ong1_ust,
              "Toplamsal Ayrıştırma: Güven Sınırları ve 2012 Öngörüsü")
hata_grafigi(hata1, "Toplamsal Ayrıştırma")

# Hata serisi ak gürültü mü?
Box.test(hata1, lag = 24, type = "Ljung-Box")
acf_tablo(hata1)

# =====================================================================
# 3.2 ÇARPIMSAL AYRIŞTIRMA
# =====================================================================
# Mevsimsel bileşen (çarpımsal)
Mevsim2 <- y / y_ma

# Her bir ay için ortalama mevsimsel bileşen
donemort2 <- t(matrix(data = Mevsim2, nrow = 12))
colMeans(donemort2, na.rm = TRUE)
sum(colMeans(donemort2, na.rm = TRUE))
mean(colMeans(donemort2, na.rm = TRUE))

# Mevsimsel endeksler (ortalamaları 1 olacak şekilde düzeltilir)
endeks2 <- colMeans(donemort2, na.rm = TRUE) / mean(colMeans(donemort2, na.rm = TRUE))
round(endeks2, 4)
sum(endeks2)
indeks2 <- ts(rep(endeks2, length.out = n), start = start(y), frequency = 12)

# Mevsimsellikten arındırılmış seri ve trend doğrusu
trenthata2 <- y / indeks2
trent2 <- tslm(trenthata2 ~ trend)
summary(trent2)

# Tahmin ve hata serileri
tahmin2 <- indeks2 * trent2$fitted.values
hata2 <- y - tahmin2
olcutler(y, tahmin2)

# Güven sınırları: tahmin ± 1,96·√HKO
sd2 <- sqrt(mean(hata2^2))
alt2 <- tahmin2 - 1.96 * sd2
ust2 <- tahmin2 + 1.96 * sd2

# 2012 öngörüsü: trend doğrusu uzatılır, mevsimsel endeksle çarpılır
ong2 <- forecast(trent2, h = h)$mean * endeks2
ong2_alt <- ong2 - 1.96 * sd2
ong2_ust <- ong2 + 1.96 * sd2

uyum_grafigi(tahmin2, "Çarpımsal Ayrıştırma: Orijinal ve Tahmin Serisi")
guven_grafigi(tahmin2, alt2, ust2, ong2, ong2_alt, ong2_ust,
              "Çarpımsal Ayrıştırma: Güven Sınırları ve 2012 Öngörüsü")
hata_grafigi(hata2, "Çarpımsal Ayrıştırma")

Box.test(hata2, lag = 24, type = "Ljung-Box")
acf_tablo(hata2)

# =====================================================================
# 4.1 TOPLAMSAL REGRESYON
# =====================================================================
# Harmonik (trigonometrik) terimler: k. harmonik için sin(2πkt/12) ve cos(2πkt/12)
harmonik_veri <- function(tt) {
  d <- data.frame(t = tt)
  for (k in 1:4) {
    d[[paste0("sin", k)]] <- sin(2 * pi * k * tt / 12)
    d[[paste0("cos", k)]] <- cos(2 * pi * k * tt / 12)
    d[[paste0("s", k)]] <- tt * sin(2 * pi * k * tt / 12)   # çarpımsal model için
    d[[paste0("c", k)]] <- tt * cos(2 * pi * k * tt / 12)
  }
  d
}
veriseti <- data.frame(y = as.numeric(y), harmonik_veri(t))
yeni_veri <- harmonik_veri((n + 1):(n + h))   # 2012 için öngörü verisi

# Harmonikler birer birer eklenir
regresyon.model1 <- lm(y ~ t + sin1 + cos1, data = veriseti)
summary(regresyon.model1)

regresyon.model2 <- lm(y ~ t + sin1 + cos1 + sin2 + cos2, data = veriseti)
summary(regresyon.model2)

regresyon.model3 <- lm(y ~ t + sin1 + cos1 + sin2 + cos2 + sin3 + cos3, data = veriseti)
summary(regresyon.model3)

regresyon.model4 <- lm(y ~ t + sin1 + cos1 + sin2 + cos2 + sin3 + cos3 + sin4 + cos4,
                       data = veriseti)
summary(regresyon.model4)

# Nihai toplamsal model: 4. harmonik anlamsız, 3. harmonikte cos3 anlamsız olduğundan çıkarılır
regresyon.top <- lm(y ~ t + sin1 + cos1 + sin2 + cos2 + sin3, data = veriseti)
summary(regresyon.top)

# Regresyon varsayımları: normallik, değişen varyans, otokorelasyon
shapiro.test(residuals(regresyon.top))
lillie.test(residuals(regresyon.top))
bptest(regresyon.top)
dwtest(regresyon.top)

# Tahmin, hata ve %95 kestirim aralıkları
pr3 <- predict(regresyon.top, interval = "prediction")
tahmin3 <- ts(pr3[, "fit"], start = start(y), frequency = 12)
alt3 <- ts(pr3[, "lwr"], start = start(y), frequency = 12)
ust3 <- ts(pr3[, "upr"], start = start(y), frequency = 12)
hata3 <- y - tahmin3
olcutler(y, tahmin3)

prn3 <- predict(regresyon.top, newdata = yeni_veri, interval = "prediction")
ong3 <- ts(prn3[, "fit"], start = c(2012, 1), frequency = 12)
ong3_alt <- ts(prn3[, "lwr"], start = c(2012, 1), frequency = 12)
ong3_ust <- ts(prn3[, "upr"], start = c(2012, 1), frequency = 12)

uyum_grafigi(tahmin3, "Toplamsal Regresyon: Orijinal ve Tahmin Serisi")
guven_grafigi(tahmin3, alt3, ust3, ong3, ong3_alt, ong3_ust,
              "Toplamsal Regresyon: Güven Sınırları ve 2012 Öngörüsü")
hata_grafigi(hata3, "Toplamsal Regresyon")

Box.test(hata3, lag = 24, type = "Ljung-Box")
acf_tablo(hata3)

# =====================================================================
# 4.2 ÇARPIMSAL REGRESYON
# =====================================================================
# Çarpımsal model: harmonik terimler zamanla çarpılır (s_k = t·sin, c_k = t·cos)
regresyon.carp1 <- lm(y ~ t + s1 + c1, data = veriseti)
summary(regresyon.carp1)

regresyon.carp2 <- lm(y ~ t + s1 + c1 + s2 + c2, data = veriseti)
summary(regresyon.carp2)

regresyon.carp3 <- lm(y ~ t + s1 + c1 + s2 + c2 + s3 + c3, data = veriseti)
summary(regresyon.carp3)

# Nihai çarpımsal model: 3. harmonik terimleri anlamsız olduğundan 2. modelde durulur
regresyon.carp <- regresyon.carp2

shapiro.test(residuals(regresyon.carp))
lillie.test(residuals(regresyon.carp))
bptest(regresyon.carp)
dwtest(regresyon.carp)

pr4 <- predict(regresyon.carp, interval = "prediction")
tahmin4 <- ts(pr4[, "fit"], start = start(y), frequency = 12)
alt4 <- ts(pr4[, "lwr"], start = start(y), frequency = 12)
ust4 <- ts(pr4[, "upr"], start = start(y), frequency = 12)
hata4 <- y - tahmin4
olcutler(y, tahmin4)

prn4 <- predict(regresyon.carp, newdata = yeni_veri, interval = "prediction")
ong4 <- ts(prn4[, "fit"], start = c(2012, 1), frequency = 12)
ong4_alt <- ts(prn4[, "lwr"], start = c(2012, 1), frequency = 12)
ong4_ust <- ts(prn4[, "upr"], start = c(2012, 1), frequency = 12)

uyum_grafigi(tahmin4, "Çarpımsal Regresyon: Orijinal ve Tahmin Serisi")
guven_grafigi(tahmin4, alt4, ust4, ong4, ong4_alt, ong4_ust,
              "Çarpımsal Regresyon: Güven Sınırları ve 2012 Öngörüsü")
hata_grafigi(hata4, "Çarpımsal Regresyon")

Box.test(hata4, lag = 24, type = "Ljung-Box")
acf_tablo(hata4)

# =====================================================================
# 5.1 TOPLAMSAL WINTERS
# =====================================================================
# Toplamsal Winters: ETS(A,A,A), sönümsüz trend
winters1 <- ets(y, model = "AAA", damped = FALSE)
summary(winters1)

tahmin5 <- fitted(winters1)
hata5 <- residuals(winters1)
olcutler(y, tahmin5)

# Güven sınırları: tahmin ± 1,96·σ
sd5 <- sqrt(winters1$sigma2)
alt5 <- tahmin5 - 1.96 * sd5
ust5 <- tahmin5 + 1.96 * sd5

ong5 <- forecast(winters1, h = h, level = 95)
ong5

uyum_grafigi(tahmin5, "Toplamsal Winters: Orijinal ve Tahmin Serisi")
guven_grafigi(tahmin5, alt5, ust5, ong5$mean, ong5$lower[, 1], ong5$upper[, 1],
              "Toplamsal Winters: Güven Sınırları ve 2012 Öngörüsü")
hata_grafigi(hata5, "Toplamsal Winters")

Box.test(hata5, lag = 24, type = "Ljung-Box")
acf_tablo(hata5)

# =====================================================================
# 5.2 ÇARPIMSAL WINTERS
# =====================================================================
# Çarpımsal Winters: ETS(M,A,M), sönümsüz trend
winters2 <- ets(y, model = "MAM", damped = FALSE)
summary(winters2)

tahmin6 <- fitted(winters2)
hata6 <- residuals(winters2)       # çarpımsal modelde göreli (oransal) hata
olcutler(y, tahmin6)

# Güven sınırları: hata çarpımsal olduğundan tahmin × (1 ± 1,96·σ)
sd6 <- sqrt(winters2$sigma2)
alt6 <- tahmin6 * (1 - 1.96 * sd6)
ust6 <- tahmin6 * (1 + 1.96 * sd6)

set.seed(489)
ong6 <- forecast(winters2, h = h, level = 95)
ong6

uyum_grafigi(tahmin6, "Çarpımsal Winters: Orijinal ve Tahmin Serisi")
guven_grafigi(tahmin6, alt6, ust6, ong6$mean, ong6$lower[, 1], ong6$upper[, 1],
              "Çarpımsal Winters: Güven Sınırları ve 2012 Öngörüsü")
hata_grafigi(hata6, "Çarpımsal Winters")

Box.test(hata6, lag = 24, type = "Ljung-Box")
acf_tablo(hata6)

# =====================================================================
# 6.1 ACF VE PACF GRAFİKLERİ
# =====================================================================
# Durağanlaştırılmış serinin (ln Y, d = 1, D = 1) ACF ve PACF grafikleri
par(mfrow = c(1, 2))
Acf(ly_dD, lag.max = 42, ylim = c(-1, 1), lwd = 3, main = "Durağan Seri ACF")
Pacf(ly_dD, lag.max = 42, ylim = c(-1, 1), lwd = 3, main = "Durağan Seri PACF")
par(mfrow = c(1, 1))

# =====================================================================
# 6.2 İNCELENEN MODELLERİN KIYASLANMASI
# =====================================================================
# Bir SARIMA(p,1,q)(P,1,Q)12 modelini kurup özet bilgilerini döndüren fonksiyon
# lambda = 0: model ln(Y) üzerinde kurulur, tahminler orijinal ölçeğe geri çevrilir
sarima_dene <- function(p, q, P, Q) {
  ad <- sprintf("(%d,1,%d)(%d,1,%d)12", p, q, P, Q)
  kur <- function(yontem) tryCatch(Arima(y, order = c(p, 1, q), seasonal = list(order = c(P, 1, Q),
                                     period = 12), lambda = 0, method = yontem),
                               error = function(e) NULL)
  model <- kur("CSS-ML")                     # varsayılan yöntem
  if (is.null(model)) model <- kur("ML")     # yakınsamazsa tam en çok olabilirlik
  if (is.null(model))
    return(data.frame(Model = ad, Anlamli = FALSE, Anlamsiz_katsayi = "tahmin edilemedi",
                      AIC = NA, BIC = NA, RMSE = NA, MAPE = NA, BoxLjung_p = NA))
  p_deg <- coeftest(model)[, 4]
  anlamsiz <- names(p_deg)[is.na(p_deg) | p_deg >= 0.05]
  lb <- Box.test(residuals(model), lag = 24, type = "Ljung-Box", fitdf = length(model$coef))
  dogruluk <- accuracy(model)
  data.frame(Model = ad, Anlamli = length(anlamsiz) == 0,
             Anlamsiz_katsayi = ifelse(length(anlamsiz) == 0, "-", paste(anlamsiz, collapse = ", ")),
             AIC = round(model$aic, 2), BIC = round(model$bic, 2),
             RMSE = round(dogruluk[, "RMSE"], 2), MAPE = round(dogruluk[, "MAPE"], 2),
             BoxLjung_p = round(lb$p.value, 3))
}

# Tüm kombinasyonlar: p, q = 0, 1 ve P, Q = 0, 1, 2, 3
kombinasyon <- expand.grid(Q = 0:3, P = 0:3, q = 0:1, p = 0:1)
kombinasyon <- kombinasyon[rowSums(kombinasyon) > 0, ]
nrow(kombinasyon)

tablo <- do.call(rbind, Map(sarima_dene, kombinasyon$p, kombinasyon$q,
                            kombinasyon$P, kombinasyon$Q))
tablo$Ak_gurultu <- !is.na(tablo$BoxLjung_p) & tablo$BoxLjung_p > 0.05
print(tablo, row.names = FALSE)

# Geriye doğru eleme: MA(1) yapısıyla P ve Q 3'ten başlayarak azaltılır
for (pq in list(c(3, 3), c(2, 2), c(1, 1), c(0, 3), c(0, 2), c(0, 1),
                c(3, 0), c(2, 0), c(1, 0))) {
  m <- Arima(y, order = c(0, 1, 1), seasonal = list(order = c(pq[1], 1, pq[2]), period = 12),
             lambda = 0)
  cat(sprintf("\nSARIMA(0,1,1)(%d,1,%d)12\n", pq[1], pq[2]))
  print(coeftest(m))
}

# Katsayıları anlamlı ve hata serisi ak gürültü olan modeller (BIC'e göre sıralı)
adaylar <- subset(tablo, Anlamli & Ak_gurultu)
adaylar[order(adaylar$BIC), ]

# =====================================================================
# 6.3 SEÇİLEN MODEL VE 2012 ÖNGÖRÜSÜ
# =====================================================================
# Seçilen model: SARIMA(0,1,1)(0,1,1)12, ln(Y) üzerinde
bj <- Arima(y, order = c(0, 1, 1), seasonal = list(order = c(0, 1, 1), period = 12),
            lambda = 0)
summary(bj)
coeftest(bj)

# Hata serisi ak gürültü mü?
Box.test(residuals(bj), lag = 24, type = "Ljung-Box", fitdf = 2)
acf_tablo(residuals(bj), fitdf = 2)

tahmin7 <- fitted(bj)
olcutler(y, tahmin7)

# Güven sınırları: ln ölçekte ± 1,96·σ, sonra orijinal ölçeğe çevrilir
sd7 <- sqrt(bj$sigma2)
alt7 <- exp(log(tahmin7) - 1.96 * sd7)
ust7 <- exp(log(tahmin7) + 1.96 * sd7)

# 2012 yılı için 12 aylık öngörü ve %80, %95 güven aralıkları
ongoru <- forecast(bj, h = h, level = c(80, 95))
ongoru
sum(ongoru$mean)                 # 2012 toplamı (bin kişi)
sum(window(y, start = 2011))     # 2011 toplamı (bin kişi)

uyum_grafigi(tahmin7, "SARIMA(0,1,1)(0,1,1)12: Orijinal ve Tahmin Serisi")
guven_grafigi(tahmin7, alt7, ust7, ongoru$mean, ongoru$lower[, "95%"], ongoru$upper[, "95%"],
              "SARIMA(0,1,1)(0,1,1)12: Güven Sınırları ve 2012 Öngörüsü")
hata_grafigi(residuals(bj), "SARIMA(0,1,1)(0,1,1)12")
plot(ongoru, main = "Forecasts from ARIMA(0,1,1)(0,1,1)[12]", xlab = "Zaman", ylab = "Bin kişi")

# =====================================================================
# 6.3 TÜM YÖNTEMLERİN KARŞILAŞTIRILMASI
# =====================================================================
# Tüm yöntemlerin karşılaştırılması
bl <- function(e, fitdf = 0) Box.test(e, lag = 24, type = "Ljung-Box", fitdf = fitdf)$p.value
karsilastirma <- data.frame(
  Yontem = c("Toplamsal ayrıştırma", "Çarpımsal ayrıştırma", "Toplamsal regresyon",
             "Çarpımsal regresyon", "Toplamsal Winters", "Çarpımsal Winters",
             "SARIMA(0,1,1)(0,1,1)12"),
  rbind(olcutler(y, tahmin1), olcutler(y, tahmin2), olcutler(y, tahmin3),
        olcutler(y, tahmin4), olcutler(y, tahmin5), olcutler(y, tahmin6),
        olcutler(y, tahmin7)),
  BoxLjung_p = c(bl(hata1), bl(hata2), bl(hata3), bl(hata4), bl(hata5), bl(hata6),
                 bl(residuals(bj), 2)))
karsilastirma$Ak_gurultu <- karsilastirma$BoxLjung_p > 0.05
karsilastirma[, 2:6] <- round(karsilastirma[, 2:6], 3)
karsilastirma

# Bilgi kriterlerinin aynı (orijinal) ölçekte karşılaştırılması:
# ln(Y) üzerinde kurulan SARIMA'nın AIC/BIC değerine 2·Σln(Y) eklenir (Jacobian düzeltmesi)
c(SARIMA_AIC = bj$aic + 2 * sum(log(y)), SARIMA_BIC = bj$bic + 2 * sum(log(y)),
  Winters_MAM_AIC = winters2$aic, Winters_MAM_BIC = winters2$bic)

# Öngörü başarısının sınanması: 2003-2010 ile model kurulur, 2011 öngörülür
egitim <- window(y, end = c(2010, 12))
test <- window(y, start = 2011)
ong_sarima <- forecast(Arima(egitim, order = c(0, 1, 1),
                             seasonal = list(order = c(0, 1, 1), period = 12), lambda = 0), h = 12)
set.seed(489)
ong_mam <- forecast(ets(egitim, model = "MAM", damped = FALSE), h = 12)
rbind(SARIMA = accuracy(ong_sarima, test)["Test set", c("RMSE", "MAE", "MAPE")],
      Carpimsal_Winters = accuracy(ong_mam, test)["Test set", c("RMSE", "MAE", "MAPE")])
round(cbind(Gercek = test, SARIMA = ong_sarima$mean, Carpimsal_Winters = ong_mam$mean), 1)
