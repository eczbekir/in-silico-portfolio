library(ggplot2)

# 1. Ortak parametreler
dose <- 500
vd   <- 20
time <- seq(0, 24, by = 0.5)

# 2. Hasta 1: Normal Klirens (CL = 2.5 L/h)
cl_normal   <- 2.5
ke_normal   <- cl_normal / vd
conc_normal <- (dose / vd) * exp(-ke_normal * time)

# 3. Hasta 2: Bobrek Yetmezligi (CL = 1.25 L/h)
cl_renal   <- 1.25
ke_renal   <- cl_renal / vd
conc_renal <- (dose / vd) * exp(-ke_renal * time)

# 4. Trapezoidal Rule (Yamuk Kurali) ile AUC0-24 Hesabi
calc_auc <- function(t, c) {
  sum(diff(t) * (head(c, -1) + tail(c, -1)) / 2)
}

auc_normal <- calc_auc(time, conc_normal)
auc_renal  <- calc_auc(time, conc_renal)
auc_ratio  <- auc_renal / auc_normal

# Teorik AUC0-inf (Dose / CL) ile karsilastirma icin
auc_inf_normal <- dose / cl_normal
auc_inf_renal  <- dose / cl_renal

# 5. Konsolda AUC0-24 ve Maruziyet Karsilastirmasini Yazdir
cat("--- AUC0-24 Comparison (Trapezoidal Rule) ---\n")
cat("Normal Patient (CL = 2.5 L/h)    :", round(auc_normal, 2), "mg*h/L (AUC0-inf:", auc_inf_normal, ")\n")
cat("Renal Impairment (CL = 1.25 L/h) :", round(auc_renal, 2), "mg*h/L (AUC0-inf:", auc_inf_renal, ")\n")
cat("Exposure Ratio (Renal / Normal)  :", round(auc_ratio, 2), "x\n")

# 6. Veri Birlestirme
pk_comp <- data.frame(
  Time_h    = c(time, time),
  Conc_mg_L = c(conc_normal, conc_renal),
  Group     = rep(c("Normal (CL = 2.5 L/h)", "Renal Impairment (CL = 1.25 L/h)"), each = length(time))
)

# 7. Lineer Grafik (Alt basliga AUC0-24 eklendi)
p_linear <- ggplot(pk_comp, aes(x = Time_h, y = Conc_mg_L, color = Group)) +
  geom_line(linewidth = 1.2) +
  labs(
    title = "IV Bolus PK: Normal vs. Renal Impairment",
    subtitle = paste0("AUC(0-24): Normal = ", round(auc_normal, 1), " mg*h/L | Renal = ", round(auc_renal, 1), " mg*h/L"),
    x = "Time (hours)",
    y = "Plasma Concentration (mg/L)",
    color = "Patient Profile"
  ) +
  theme_minimal(base_size = 13)

# 8. Semi-Log Grafik
p_semilog <- p_linear +
  scale_y_log10() +
  labs(title = "IV Bolus PK (Semi-Log Scale): Normal vs. Renal Impairment")

print(p_linear)
print(p_semilog)

ggsave("iv_bolus_comparison_linear.png", plot = p_linear, width = 8, height = 5, dpi = 300)
ggsave("iv_bolus_comparison_semilog.png", plot = p_semilog, width = 8, height = 5, dpi = 300)