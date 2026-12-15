# Algılanan sağlık harcaması yükü: Türkiye, 2022 ve 2025

Perceived financial burden of health expenditures in Türkiye, 2022 and 2025 (replication code).

Bu depo, TÜİK Sağlık Modülü 2022 ve 2025 verileriyle yapılan betimsel analizin R kodunu ve çıktılarını içerir.

## Veri
- Kaynak: TÜİK, Gelir ve Yaşam Koşulları Araştırması, Sağlık Modülü 2025 (bülten no. 62059, 25 Şubat 2026).
- Tablo: Cinsiyet, yaş grubu, yoksulluk veya sosyal dışlanma riski altında olma durumuna göre son 12 ay içerisinde yapılan sağlık harcamalarının haneye yük getirme düzeyi, 2022, 2025.
- Dosya: `Saglik_Modulu_yuk_2022_2025.xls` (TÜİK'ten indirildiği hâliyle, değiştirilmeden).

## Çalıştırma
R'da proje klasörü açıkken:
```r
install.packages(c("readxl", "dplyr", "tidyr", "readr", "ggplot2"))
source("01_algilanan_yuk_analiz.R")
```
Çıktılar `sonuc_yuk/` klasörüne yazılır.

## Not
Tabloda örneklem büyüklüğü ve standart hata bulunmadığı için anlamlılık testi yapılmamıştır. Analiz betimseldir.

## Yazar
Hilal Gurbet Metin, İstanbul Nişantaşı Üniversitesi. ORCID: 0000-0002-5563-0857
