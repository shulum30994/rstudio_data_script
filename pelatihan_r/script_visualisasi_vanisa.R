library(tidyverse)
library(readxl)

data <- read_xlsx("G:\\2026\\Cluster pangan se-Jawa\\Tabel Harga Berdasarkan Daerah (minyak).xlsx", sheet = "hujan_produksi")

faktor <- max(data$rice_productivity_ton_ha)/max(data$rainfall_mm)

data %>%
  ggplot()+
  aes(x = year)+
  geom_col(
    aes(y=rice_productivity_ton_ha),
    fill = "steelblue",
    alpha = 0.75
  )+
  geom_line(
    aes(y = rainfall_mm * faktor),
    color = "blue",
    linewidth = 1.2
  )+
    geom_vline(
    xintercept = c(
      as.Date("2002-01-01"),
      as.Date("2009-01-01"),
      as.Date("2015-01-01"),
      as.Date("2023-01-01")
    ),
    color="red",
    linetype="dotdash"
  )+
  geom_point(
    aes(y = rainfall_mm * faktor),
    size = 2
  )+
  scale_y_continuous(
    name = "Produktivitas (ton/ha)",
    sec.axis = sec_axis(~./faktor, name = "Curah Hujan (mm)")
  )+
  annotate("label",
         x = as.Date("2002-01-01"),
         y = 6,
         label = "El Nino (2002)",
         color = "darkred",
         size = 3.5,
         fontface = "bold") +

annotate("label",
         x = as.Date("2009-01-01"),
         y = 6,
         label = "El Nino (2009)",
         color = "darkred",
         size = 3.5,
         fontface = "bold") +

annotate("label",
         x = as.Date("2015-01-01"),
         y = 6,
         label = "El Nino (2015)",
         color = "darkred",
         size = 3.5,
         fontface = "bold") +

annotate("label",
         x = as.Date("2023-01-01"),
         y = 6,
         label = "El Nino (2023)",
         color = "darkred",
         size = 3.5,
         fontface = "bold")+
  labs(
    title = "Data Curah Hujan (mm) dan Produtivitas Padi (ton/ha) Kabupaten Lumajang (2000-2025)",
    subtitle = "Fenomena El-Nino Terkuat Terjadi Pada Tahun 2002, 2009, 2015, dan 2023 (BMKG, WWF)",
    x = "Tahun",
    caption = "Sumber : BDSP dan hidrologi.net"
  )+
  theme_minimal()+
  theme(legend.position = "none",
    plot.title = element_text(
      family = "Times New Roman",
      size = 14,
      face = "bold"
    ),
    plot.subtitle = element_text(
      family = "Times New Roman",
      size = 11,
      face = "italic"
    ),
    plot.caption = element_text(
      family = "Times New Roman",
      size = 10,
      face = "bold.italic"
    ),
    text = element_text(
      family = "Times New Roman",
      size = 12.5
    ))

##### Without El - Nino #####
vanisa_plots<-data %>%
  ggplot()+
  aes(x = year)+
  geom_col(
    aes(y=rice_productivity_ton_ha),
    fill = "steelblue",
    alpha = 0.75
  )+
  geom_line(
    aes(y = rainfall_mm * faktor),
    color = "blue",
    linewidth = 1.2
  )+
  scale_y_continuous(
    name = "Produktivitas (ton/ha)",
    sec.axis = sec_axis(~./faktor, name = "Curah Hujan (mm)")
  )+
  labs(
    title = "Data Curah Hujan (mm) dan Produtivitas Padi (ton/ha) Kabupaten Lumajang (2000-2025)",
    x = "Tahun",
    caption = "Sumber : BDSP dan hidrologi.net"
  )+
  theme_minimal()+
  theme(legend.position = "left",
    plot.title = element_text(
      family = "Times New Roman",
      size = 14,
      face = "bold"
    ),
    plot.caption = element_text(
      family = "Times New Roman",
      size = 10,
      face = "bold.italic"
    ),
    text = element_text(
      family = "Times New Roman",
      size = 12.5
    ))

ggsave(
  filename = "skripsi_kece_badai2.png",
  plot = vanisa_plots,
  width = 12,
  height = 7,
  units = "in",
  dpi = 500,
  bg = "white"
)
