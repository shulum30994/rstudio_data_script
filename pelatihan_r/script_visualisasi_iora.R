library(tidyverse)
library(readxl)
library(RColorBrewer)

data <- read_xlsx("G:\\2026\\Cluster pangan se-Jawa\\Tabel Harga Berdasarkan Daerah (minyak).xlsx", sheet = "dataset")

data_nasional_curah <- data %>%
  filter(type=="Minyak Goreng"|type=="Minyak Goreng Curah")

akhir_label <- data_nasional_curah %>%
  group_by(label) %>%
  filter(time==max(time))

yora_plots<-data %>%
  filter(type=="Minyak Goreng"|type=="Minyak Goreng Curah") %>%
  ggplot()+
  aes(x=time, y=value, col=type)+
  geom_line(linewidht=1.2)+
  geom_vline(
    xintercept = c(
      as.Date("2026-02-19"),
      as.Date("2026-03-20"),
      as.Date("2026-04-27"),
      as.Date("2026-05-27")
    ),
    color="black",
    linetype="dotdash"
  )+
  geom_label(
    data=akhir_label,
    aes(label=label),
    hjust=-0.2,
    show.legend = FALSE
  )+
scale_x_datetime(
  date_breaks = "1 month",
  date_labels = "%b %Y",
  expand = expansion(mult = c(0.05, 0.15))
)+
  scale_color_manual(
    values=c(
      "Minyak Goreng"="#0000FF",
      "Minyak Goreng Curah"="#FF0000"
    )
  )+
  annotate(
    "label",
    x = as.Date("2026-03-05"),
    y = 23250,
    label = "Ramadhan",
    color = "#013220"
  )+
  annotate(
    "label",
    x = as.Date("2026-04-08"),
    y = 23250,
    label = "Idul Fitri",
    color = "#013220"
  )+
  annotate(
    "label",
    x = as.Date("2026-05-12"),
    y = 23250,
    label = "Idul Adha",
    color = "#013220"
  )+
  labs(
    title = "Perkembangan Harian Harga Minyak Goreng Nasional dan Curah di Pasar Tradisional Kabupaten Jember",
    subtitle = "Berdasarkan hari besar keagamaan selama tahun 2026",
    caption = "Sumber : Pusat Informasi Harga Pangan Strategis Nasional (PIHPS)",
    x = "Bulan",
    y = "Harga (Rp/liter)"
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

ggsave(
  filename = "minyak_klean_v2.png",
  plot = yora_plots,
  width = 12,
  height = 7,
  units = "in",
  dpi = 500,
  bg = "white"
)
