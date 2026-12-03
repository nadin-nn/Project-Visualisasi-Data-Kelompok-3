# PROYEK VISUALISASI DATA DAN INFORMASI
# KELOMPOK = 3
# SDG 1: TANPA KEMISKINAN
# PROVINSI JAWA TENGAH (2021-2025)


# 1. MEMANGGIL PACKAGE
library(readxl)
library(dplyr)
library(ggplot2)
library(tidyr)
library(lmtest)
library(car)


# 2. IMPORT DATA
data <- read_excel("C:/Users/Asus/Downloads/Gabungan_Data_SDGs1_Jawa_Tengah_2021-2025 (1).xlsx")


# 3. PEMERIKSAAN AWAL DATA
# Melihat struktur data
str(data)

# Melihat enam baris pertama
head(data)

# Melihat dimensi data
dim(data)

# Melihat nama variabel
names(data)

# Memeriksa missing value
colSums(is.na(data))

# Memeriksa duplikasi seluruh baris
sum(duplicated(data))

# Memeriksa duplikasi berdasarkan Kabupaten/Kota dan Tahun
sum(duplicated(data[c("Kabupaten/Kota", "Tahun")]))


# 4. KONVERSI TIPE DATA
data <- data %>%
  mutate(across(
    c(P0, TPT, IPM, `PDRB Per Kapita HDAK`),
    as.numeric
  ))

# Memeriksa kembali struktur data
str(data)


# 5. ANALISIS STATISTIK DESKRIPTIF
# Melihat ringkasan data
summary(data)

# Menghitung rata-rata, minimum, maksimum, dan standar deviasi setiap variabel numerik
data %>%
  summarise(
    across(
      c(P0, TPT, IPM, `PDRB Per Kapita HDAK`),
      list(
        Mean = ~mean(., na.rm = TRUE),
        Min = ~min(., na.rm = TRUE),
        Max = ~max(., na.rm = TRUE),
        SD = ~sd(., na.rm = TRUE)
      )
    )
  )


# 1. LINE CHART
data_p0_tahun <- data %>%
  group_by(Tahun) %>%
  summarise(
    Rata_P0 = mean(P0, na.rm = TRUE)
  )

ggplot(data_p0_tahun, aes(x = Tahun, y = Rata_P0)) +
  geom_line(
    color = "#159D9A",
    linewidth = 1.3
  ) +
  geom_point(
    color = "#F28C75",
    size = 3.5
  ) +
  geom_text(
    aes(label = round(Rata_P0, 2)),
    vjust = -1,
    size = 3.5,
    color = "#263445"
  ) +
  scale_x_continuous(breaks = 2021:2025) +
  labs(
    title = "Tren Persentase Penduduk Miskin Jawa Tengah",
    subtitle = "Periode 2021–2025",
    x = "Tahun",
    y = "Rata-rata Persentase Penduduk Miskin (%)",
    caption = "Sumber: BPS, diolah"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(
      face = "bold", 
      size = 15, 
      color = "#263445"
      ),
    plot.subtitle = element_text(
      size = 11, 
      color = "#687789"
      ),
    axis.title = element_text(
      face = "bold", 
      color = "#34495E"
      ),
    axis.text = element_text(
      color = "#526477"
      ),
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank(),
    panel.grid.major.y = element_line(
      color = "#E5EBF0"
      ),
    plot.caption = element_text(
      color = "#7B8794",
      size = 9,
      hjust = 1
      ),
    plot.title.position = "plot"
  )


# 2. BAR CHART
data_p0_2025 <- data %>%
  filter(Tahun == 2025) %>%
  arrange(desc(P0))

ggplot(data_p0_2025,
       aes(x = reorder(`Kabupaten/Kota`, P0), y = P0, fill = P0)) +
  geom_col(width = 0.7) +
  geom_text(
    aes(label = round(P0, 2)),
    hjust = -0.15,
    size = 3,
    color = "#263445"
  ) +
  geom_hline(
    yintercept = mean(data_p0_2025$P0, na.rm = TRUE),
    linetype = "dashed",
    color = "#F28C75",
    linewidth = 0.9
  ) +
  scale_fill_gradient(
    low = "#A8DADC",
    high = "#5546A5"
  ) +
  coord_flip() +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.12))
  ) +
  labs(
    title = "Perbandingan Persentase Penduduk Miskin",
    subtitle = "Kabupaten/Kota di Jawa Tengah Tahun 2025",
    x = "Kabupaten/Kota",
    y = "Persentase Penduduk Miskin (%)",
    fill = "P0 (%)",
    caption = "Sumber: BPS, diolah | Garis putus-putus menunjukkan rata-rata"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(
      face = "bold", 
      size = 15, 
      color = "#263445"),
    plot.subtitle = element_text(
      size = 11, 
      color = "#687789"
      ),
    axis.title = element_text(
      face = "bold", 
      color = "#34495E"
      ),
    axis.text = element_text(
      color = "#526477", 
      size = 9
      ),
    panel.grid.minor = element_blank(),
    panel.grid.major.y = element_blank(),
    panel.grid.major.x = element_line(
      color = "#E5EBF0"
      ),
    legend.title = element_text(
      face = "bold"
      ),
    plot.caption = element_text(
      color = "#7B8794", 
      size = 9, 
      hjust = 1
      ),
    plot.title.position = "plot"
  )


# 3. SCATTER PLOT
data_scatter <- data %>%
  filter(Tahun == 2025)

ggplot(data_scatter, aes(x = IPM, y = P0)) +
  geom_point(
    color = "#3977B8",
    size = 3.2,
    alpha = 0.8
  ) +
  geom_smooth(
    method = "lm",
    se = TRUE,
    color = "#E76F51",
    fill = "#F4A896",
    alpha = 0.2,
    linewidth = 1.1
  ) +
  labs(
    title = "Hubungan IPM dengan Persentase Penduduk Miskin",
    subtitle = "Kabupaten/Kota di Jawa Tengah Tahun 2025",
    x = "Indeks Pembangunan Manusia (IPM)",
    y = "Persentase Penduduk Miskin (%)",
    caption = "Sumber: BPS, diolah"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(
      face = "bold", 
      size = 15, 
      color = "#263445"
      ),
    plot.subtitle = element_text(
      size = 11, 
      color = "#687789"
      ),
    axis.title = element_text(
      face = "bold", 
      color = "#34495E"
      ),
    axis.text = element_text(
      color = "#526477"
      ),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(
      color = "#E5EBF0"
      ),
    plot.caption = element_text(
      color = "#7B8794", 
      size = 9,
      hjust = 1
      ),
    plot.title.position = "plot"
  )


# 9. ANALISIS REGRESI LINEAR BERGANDA
# CROSS-SECTION TAHUN 2025
# MODEL: P0 ~ IPM + log(PDRB) + TPT
# Mengambil data tahun 2025 dan memastikan data lengkap
data_regresi <- data %>%
  filter(Tahun == 2025) %>%
  drop_na(P0, IPM, TPT, `PDRB Per Kapita HDAK`) %>%
  filter(`PDRB Per Kapita HDAK` > 0) %>%
  mutate(
    log_PDRB = log(`PDRB Per Kapita HDAK`)
  )

# Melihat jumlah observasi regresi
nrow(data_regresi)

# Membentuk model regresi linear berganda
model <- lm(
  P0 ~ IPM + log_PDRB + TPT,
  data = data_regresi
)

# Melihat hasil regresi
summary(model)


# 10. UJI ASUMSI REGRESI
# A. UJI NORMALITAS RESIDUAL
# Membuat QQ-Plot
qqnorm(
  residuals(model),
  main = "QQ-Plot Residual Regresi",
  xlab = "Theoretical Quantiles",
  ylab = "Sample Quantiles",
  pch = 19,
  col = "#3977B8",
  cex = 1.1
)

qqline(
  residuals(model),
  col = "#E76F51",
  lwd = 2
)

# Uji Shapiro-Wilk
shapiro.test(residuals(model))


# B. UJI HOMOSKEDASTISITAS
# Breusch-Pagan Test
bptest(model)


# C. UJI MULTIKOLINEARITAS
# Variance Inflation Factor (VIF)
vif(model)


# D. PLOT RESIDUAL TERHADAP NILAI PREDIKSI
plot(
  fitted(model),
  residuals(model),
  main = "Residual vs Fitted",
  xlab = "Nilai Prediksi",
  ylab = "Residual",
  pch = 19,
  col = "#159D9A",
  cex = 1.1
)

abline(
  h = 0,
  col = "#E76F51",
  lwd = 2,
  lty = 2
)

