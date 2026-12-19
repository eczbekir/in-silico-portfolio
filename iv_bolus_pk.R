library(ggplot2)

# Parametreler (Tek kompartmanli IV Bolus)
dose <- 500      # Doz (mg)
vd   <- 20       # Dagilim hacmi (L)
cl   <- 2.5      # Klirens (L/h)

# Turetilmis parametreler
c0     <- dose / vd
ke     <- cl / vd
t_half <- log(2) / ke

cat("C0 (mg/L):", c0, "\n")
cat("ke (1/h):", ke, "\n")
cat("t1/2 (h):", round(t_half, 2), "\n")

# C(t) = C0 * exp(-ke * t)
time <- seq(from = 0, to = 24, by = 0.5)
conc <- c0 * exp(-ke * time)

pk_data <- data.frame(Time_h = time, Conc_mg_L = conc)

# Grafik
p <- ggplot(pk_data, aes(x = Time_h, y = Conc_mg_L)) +
  geom_line(color = "#1f77b4", linewidth = 1.2) +
  geom_point(color = "#1f77b4", size = 1.5, alpha = 0.6) +
  labs(
    title = "One-Compartment IV Bolus PK Profile",
    subtitle = paste0("Dose = ", dose, " mg | Vd = ", vd, " L | CL = ", cl, " L/h | t1/2 = ", round(t_half, 2), " h"),
    x = "Time (hours)",
    y = "Plasma Concentration (mg/L)"
  ) +
  theme_minimal(base_size = 13)

print(p)
ggsave("iv_bolus_pk_plot.png", plot = p, width = 8, height = 5, dpi = 300)