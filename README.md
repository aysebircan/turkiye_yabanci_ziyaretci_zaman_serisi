# Türkiye Yabancı Ziyaretçi Zaman Serisi Analizi

Bu repo, Türkiye'den çıkış yapan yabancı ziyaretçi verileri üzerine yapılan zaman serisi analizi ödevini, veri setini ve R kodlarını içermektedir.

## Proje İçeriği

* **`...11-2026 (2).xlsx`**: Analizde kullanılan ham veri seti.
* **`Zaman_Serileri_Kodlar.R`**: Veri ön işleme, model kurulumu, diagnostik testler ve görselleştirme adımlarını içeren R kod dosyası.
* **`Zaman_Serileri_Odevi.docx`**: Bulguların, tabloların ve grafik yorumlarının yer aldığı ödev raporu.

## Kullanılan Yöntemler

* **Toplamsal Harmonik Regresyon** (Sinüs ve kosinüs terimleri ile mevsimsellik modellemesi)
* **Toplamsal Holt-Winters Düzleştirme** (Düzey, trend ve mevsimsellik parametreleri)
* **ARIMA / SARIMA Modelleri**
* **Diagnostik Testler ve Hata Metrikleri** (ACF/PACF incelemeleri, Box-Ljung testi, hipotez testleri ve hata metrikleri)

## Nasıl Kullanılır?

1. Excel veri setini bilgisayarınıza indirin ve RStudio üzerinde çalışma dizininize ekleyin.
2. `Zaman_Serileri_Kodlar.R` dosyasını açarak gerekli paketleri yükleyin ve kodları çalıştırın.
3. Detaylı analiz sonuçları ve yorumlar için `Zaman_Serileri_Odevi.docx` dosyasını inceleyebilirsiniz.
