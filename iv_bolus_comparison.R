library(ggplot2)

# Ortak parametreler
dose <- 500
vd   <- 20
time <- seq(0, 24, by = 0.5)

# Hasta 1: Normal Klirens (CL = 2.5 L/h)
ke_normal <- 2.5 / vd
conc_normal <- (dose / vd) * exp(-ke_normal * time)

# Hasta 2: Bobrek Yetmezligi (CL = 1.25 L/h)
ke_renal <- 1.25 / vd
conc_renal <- (dose / vd) * exp(-ke_renal * time)

# Iki hastayi tek bir data frame icinde birlestir
pk_comp <- data.frame(
  Time_h = c(time, time),
  Conc_mg_L = c(conc_normal, conc_renal),
  Group = rep(c("Normal (CL = 2.5 L/h)", "Renal Impairment (CL = 1.25 L/h)"), each = length(time))
)

# Lineer Grafik
p_linear <- ggplot(pk_comp, aes(x = Time_h, y = Conc_mg_L, color = Group)) +
  geom_line(linewidth = 1.2) +
  labs(
    title = "IV Bolus PK: Normal vs. Renal Impairment",
    x = "Time (hours)",
    y = "Plasma Concentration (mg/L)",
    color = "Patient Profile"
  ) +
  theme_minimal(base_size = 13)

# Semi-Log Grafik (Duz dogru farkini net gormek icin)
p_semilog <- p_linear +
  scale_y_log10() +
  labs(title = "IV Bolus PK (Semi-Log Scale): Normal vs. Renal Impairment")

# Ikisini de ekranda gor (Plots sekmesindeki oklarla aralarinda gecebilirsin)
print(p_linear)
print(p_semilog)

# Grafikleri kaydet
ggsave("iv_bolus_comparison_linear.png", plot = p_linear, width = 8, height = 5, dpi = 300)
ggsave("iv_bolus_comparison_semilog.png", plot = p_semilog, width = 8, height = 5, dpi = 300)