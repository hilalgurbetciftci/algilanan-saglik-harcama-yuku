# =====================================================================
# 01_algilanan_yuk_analiz.R
# Veri: TÜİK Sağlık Modülü 2022 ve 2025, "Cinsiyet, yaş grubu, yoksulluk veya
# sosyal dışlanma riski altında olma durumuna göre son 12 ay içerisinde yapılan
# sağlık harcamalarının haneye yük getirme düzeyi" tablosu (yüzde).
# Yalnızca betimsel hesap yapar. Tabloda örneklem büyüklüğü ve standart hata
# olmadığı için anlamlılık testi YAPILMAZ.
# Girdi : Saglik_Modulu_yuk_2022_2025.xls (proje klasöründe)
# Çıktı : sonuc_yuk/ klasöründe CSV tablolar ve bir şekil
# =====================================================================
library(readxl); library(dplyr); library(tidyr); library(readr); library(ggplot2)

GIRDI <- "Saglik_Modulu_yuk_2022_2025.xls"
# Dosya proje klasöründe yoksa bir kez seçtirip proje klasörüne kopyalar.
# Sonraki çalıştırmalarda bu adım atlanır.
if (!file.exists(GIRDI)) {
  message("TÜİK xls dosyası proje klasöründe yok. Açılan pencereden dosyayı seçin.")
  file.copy(file.choose(), GIRDI)
  stopifnot(file.exists(GIRDI))
}
OUT <- "sonuc_yuk"; dir.create(OUT, showWarnings = FALSE)

ham <- read_excel(GIRDI, col_names = FALSE, col_types = "text", .name_repair = "minimal")
names(ham) <- paste0("c", seq_along(ham))

# Yıl satırı: 2022/2025 yazan satır. Sayısal sütunlar bu satırdan bulunur.
yil_satir <- which(apply(ham, 1, function(r) sum(grepl("^2022", r), na.rm = TRUE) >= 4))[1]
yil_sut <- which(!is.na(ham[yil_satir, ]) & seq_along(ham) > 1)
stopifnot(length(yil_sut) == 10)
kat <- rep(c("toplam", "cok_yuk", "biraz_yuk", "yuk_yok", "harcama_yok"), each = 2)
yil <- rep(c(2022L, 2025L), times = 5)

# Harcama türü başlık satırları
tur_satir <- grep("^(Muayene|Diş|İlaç)", ham$c1)
tur_ad <- c("Muayene-tedavi", "Diş", "İlaç")
stopifnot(length(tur_satir) == 3)

uzun <- list()
for (i in seq_along(tur_satir)) {
  bas <- tur_satir[i]; son <- if (i < 3) tur_satir[i + 1] - 1 else nrow(ham)
  for (s in bas:son) {
    deger <- suppressWarnings(as.numeric(unlist(ham[s, yil_sut])))
    if (all(is.na(deger))) next
    grup <- if (s == bas) "Toplam" else trimws(sub(" - .*", "", ham$c1[s]))
    uzun[[length(uzun) + 1]] <- tibble(tur = tur_ad[i], grup, kategori = kat, yil, yuzde = deger)
  }
}
veri <- bind_rows(uzun)
boyut <- function(g) case_when(g == "Toplam" ~ "Toplam",
                               g %in% c("Erkek", "Kadın") ~ "Cinsiyet",
                               grepl("^Risk", g) ~ "AROPE", TRUE ~ "Yaş")
veri <- veri %>% mutate(boyut = boyut(grup),
                        grup = recode(grup, "Risk altında olanlar" = "Risk altında",
                                      "Risk altında olmayanlar" = "Risk altında değil"))
write_csv(veri, file.path(OUT, "T0_ham_uzun.csv"))

# Kontrol: dört kategori toplamı yaklaşık 100 olmalı
kontrol <- veri %>% filter(kategori != "toplam") %>% group_by(tur, grup, yil) %>%
  summarise(toplam = sum(yuzde), .groups = "drop")
cat("Kategori toplamı aralığı:", round(range(kontrol$toplam), 2), "\n")
cat("Grup sayısı:", n_distinct(veri$grup), " Satır:", nrow(veri), "\n")

genis <- veri %>% filter(kategori != "toplam") %>%
  pivot_wider(names_from = kategori, values_from = yuzde) %>%
  mutate(yuk = cok_yuk + biraz_yuk,                      # genel yük (tüm haneler)
         harcayan = 100 - harcama_yok,                   # harcama yapanların payı
         kosullu_yuk = 100 * yuk / harcayan,             # harcama yapanlar arasında yük
         kosullu_cok = 100 * cok_yuk / harcayan)

# AS1-AS3: genel tablo
t1 <- genis %>% filter(grup == "Toplam") %>%
  select(tur, yil, cok_yuk, biraz_yuk, yuk_yok, harcama_yok, yuk) %>%
  pivot_wider(names_from = yil, values_from = c(cok_yuk, biraz_yuk, yuk_yok, harcama_yok, yuk)) %>%
  mutate(across(ends_with("2025"), ~ .x - get(sub("2025", "2022", cur_column())),
                .names = "{sub('_2025', '', .col)}_degisim_yp"))
write_csv(t1 %>% mutate(across(where(is.numeric), ~ round(.x, 1))), file.path(OUT, "T1_genel_dagilim.csv"))

# AS4-AS5: AROPE grupları, mutlak ve göreli fark
t2 <- genis %>% filter(boyut %in% c("Toplam", "AROPE")) %>%
  select(tur, grup, yil, yuk, cok_yuk, kosullu_yuk) %>%
  pivot_wider(names_from = grup, values_from = c(yuk, cok_yuk, kosullu_yuk)) %>%
  mutate(fark_yp = `yuk_Risk altında` - `yuk_Risk altında değil`,
         oran = `yuk_Risk altında` / `yuk_Risk altında değil`,
         cok_fark_yp = `cok_yuk_Risk altında` - `cok_yuk_Risk altında değil`,
         cok_oran = `cok_yuk_Risk altında` / `cok_yuk_Risk altında değil`,
         kosullu_fark_yp = `kosullu_yuk_Risk altında` - `kosullu_yuk_Risk altında değil`,
         kosullu_oran = `kosullu_yuk_Risk altında` / `kosullu_yuk_Risk altında değil`) %>%
  arrange(tur, yil)
write_csv(t2 %>% mutate(across(where(is.numeric), ~ round(.x, 2))), file.path(OUT, "T2_AROPE_esitsizlik.csv"))

# AS6: koşullu yük (harcama yapanlar arasında)
t3 <- genis %>% filter(boyut %in% c("Toplam", "AROPE")) %>%
  select(tur, grup, yil, harcayan, yuk, kosullu_yuk, kosullu_cok) %>% arrange(tur, grup, yil)
write_csv(t3 %>% mutate(across(where(is.numeric), ~ round(.x, 1))), file.path(OUT, "T3_kosullu_yuk.csv"))

# AS7: yük = harcayan payı x koşullu yük. Değişimin aritmetik ayrıştırması
# (ortalama ağırlıklı, artıksız). Bu bir özdeşliktir, ampirik bulgu değildir.
t4 <- genis %>% filter(boyut %in% c("Toplam", "AROPE")) %>%
  select(tur, grup, yil, yuk, harcayan, kosullu_yuk) %>%
  pivot_wider(names_from = yil, values_from = c(yuk, harcayan, kosullu_yuk)) %>%
  mutate(degisim_yp = yuk_2025 - yuk_2022,
         harcama_yapma_bileseni = ((kosullu_yuk_2022 + kosullu_yuk_2025) / 2) *
           (harcayan_2025 - harcayan_2022) / 100,
         kosullu_yuk_bileseni = ((harcayan_2022 + harcayan_2025) / 2) *
           (kosullu_yuk_2025 - kosullu_yuk_2022) / 100,
         kontrol = degisim_yp - harcama_yapma_bileseni - kosullu_yuk_bileseni)
write_csv(t4 %>% mutate(across(where(is.numeric), ~ round(.x, 2))), file.path(OUT, "T4_degisim_ayristirma.csv"))

# İkincil: yaş ve cinsiyet
t5 <- genis %>% filter(boyut %in% c("Cinsiyet", "Yaş")) %>%
  select(tur, boyut, grup, yil, yuk, cok_yuk, harcama_yok, kosullu_yuk) %>% arrange(tur, boyut, grup, yil)
write_csv(t5 %>% mutate(across(where(is.numeric), ~ round(.x, 1))), file.path(OUT, "T5_yas_cinsiyet.csv"))

# Şekil: AROPE gruplarına göre dört kategorinin dağılımı
# Methods:
# 1. TÜİK Sağlık Modülü 2022 ve 2025 tablosundan yüzdeler okundu.
# 2. Her harcama türü için hanelerin dört yanıt kategorisine dağılımı gösterildi.
# 3. Gruplar yoksulluk veya sosyal dışlanma riski altında olanlar ve olmayanlardır.
# 4. Değerler tüm haneler içindeki yüzdelerdir. Test yapılmadı.
sekil <- veri %>% filter(boyut == "AROPE", kategori != "toplam") %>%
  mutate(kategori = factor(kategori, levels = c("cok_yuk", "biraz_yuk", "yuk_yok", "harcama_yok"),
                           labels = c("Çok yük", "Biraz yük", "Yük yok", "Harcama yok")),
         tur = factor(tur, levels = tur_ad))
g <- ggplot(sekil, aes(x = factor(yil), y = yuzde, fill = kategori)) +
  geom_col(width = 0.7, colour = "white", linewidth = 0.2) +
  facet_grid(grup ~ tur) +
  scale_fill_manual(values = c("#8c2d04", "#ec7014", "#bdbdbd", "#f0f0f0")) +
  labs(x = NULL, y = "Hanelerin yüzdesi", fill = NULL) +
  theme_minimal(base_size = 10) + theme(legend.position = "bottom", panel.grid.major.x = element_blank())
ggsave(file.path(OUT, "Sekil1_AROPE_dagilim.png"), g, width = 7, height = 5, dpi = 300)
graphics.off()
cat("Tamamlandı.\n")
