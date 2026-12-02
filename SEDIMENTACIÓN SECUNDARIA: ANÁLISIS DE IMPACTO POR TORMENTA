# ==========================================================================
# Sedimentación secundaria: análisis de impacto por tormenta
# ==========================================================================
# Autor: Dr. José Juan Torres Martínez
# Docente de Ciencias Químicas
# Universidad Autónoma de San Luis Potosí (UASLP)
# México
#
# Material académico para estudiantes
#
# Descripción: Análisis del impacto de una tormenta sobre un sedimentador secundario de 800 m².
# ==========================================================================


# 1. PREPARACIÓN DE ENTORNO
# ------------------------------------------------------------------------------
if (!require("pacman")) install.packages("pacman")
pacman::p_load(ggplot2, dplyr, patchwork)

# 2. PARÁMETROS OPERATIVOS (ESCENARIO CARGA ALTA)
# ------------------------------------------------------------------------------
# Escenario de tormenta: el flujo sube a 25,000 m³/d, la succión baja a
# 4,000 m³/d y la sedimentabilidad se degrada (k = 0.25) mientras la biomasa
# sube a 5.5 kg/m³. Son los mismos valores del escenario "Tormenta" del
# archivo "DINÁMICA DE ESTABILIDAD EN 4 ESTADOS CRÍTICOS" (mismo
# sedimentador de 800 m²), para que ambos análisis sean comparables.
A  <- 800        # Área superficial del sedimentador (m2)
Q  <- 25000      # Caudal de entrada durante la tormenta (m3/d)
Qr <- 4000       # Caudal de recirculación de lodos (m3/d)
X  <- 5.5        # Concentración de sólidos en el licor mezcla (kg/m3)
v0 <- 140        # Velocidad máxima de sedimentación teórica (m/d)
k  <- 0.25       # Coeficiente de compactación del lodo (m3/kg)

# Cálculos
OR  <- Q / A                    # Tasa de desbordamiento (m/d)
u   <- Qr / A                   # Velocidad del flujo inferior o succión (m/d)
Gi  <- OR * X                   # Flujo de sólidos hacia el efluente (kg/m2-d)
Gt  <- (Q + Qr) * X / A         # Flujo total de sólidos aplicados (kg/m2-d)
Xu  <- Gt / u                   # Concentración de lodo en el fondo (kg/m3)

# Los valores calculados (OR = 31.25 m/d, u = 5.0 m/d, Gi = 171.9,
# Gt = 199.4 kg/m²·d, Xu = 39.9 kg/m³) coinciden con el escenario "Tormenta"
# del archivo hermano (Q = 25,000, Qr = 4,000, X = 5.5, k = 0.25, A = 800,
# v0 = 140). Frente a los criterios de diseño de Metcalf y Eddy (Wastewater
# Engineering, 5a ed., 2014): la tasa de desbordamiento de 31.25 m/d queda
# por debajo del límite de caudal punta (35-48 m/d), pero el flujo total de
# sólidos de 199.4 kg/m²·d supera el límite de punta de unos 150 kg/m²·d y
# Xu = 39.9 kg/m³ queda muy por encima de la concentración operable de lodo
# espesado (unos 4-12 kg/m³): el escenario es un caso de falla, no un valor
# de diseño.

# Mostrar resultados en consola
cat("--- RESULTADOS DEL ESCENARIO DE TORMENTA ---\n")
cat(sprintf("Tasa de desbordamiento (Overflow): %.2f m/d\n", OR))
cat(sprintf("Velocidad de succión (Underflow): %.2f m/d\n", u))
cat(sprintf("Flujo de sólidos en el punto de estado: %.2f kg/m2-d\n", Gi))
cat(sprintf("Flujo total de sólidos aplicados: %.2f kg/m2-d\n", Gt))
cat(sprintf("Concentración de lodo espesado (Fondo): %.2f kg/m3\n", Xu))

# Dataframe para la curva de flujo gravitatorio
# El rango llega a 45 kg/m³ para que se vea completo el extremo de la línea
# de transporte (Xu = 39.9 kg/m³).
df_spa <- data.frame(Xb = seq(0, 45, length.out = 500)) %>%
  mutate(Gs = v0 * exp(-k * Xb) * Xb)

# 3. GRÁFICA P1: ANÁLISIS DE PUNTO DE ESTADO
# ------------------------------------------------------------------------------
tema_publicacion <- function(base_size = 12) {
  theme_classic(base_size = base_size) +
    theme(
      plot.title = element_text(face = "bold", size = base_size + 2, hjust = 0.5,
                                color = "#1A1A1A", margin = margin(b = 4)),
      plot.subtitle = element_text(size = base_size - 1.5, hjust = 0.5,
                                   color = "#4A4A4A", margin = margin(b = 10)),
      plot.title.position = "plot",
      axis.title = element_text(face = "bold", size = base_size, color = "#1A1A1A"),
      axis.text = element_text(size = base_size - 1.5, color = "#1A1A1A"),
      axis.line = element_line(color = "#1A1A1A", linewidth = 0.7),
      axis.ticks = element_line(color = "#1A1A1A", linewidth = 0.6),
      panel.grid.major = element_line(color = "gray84", linetype = "dotted", linewidth = 0.45),
      panel.grid.minor = element_blank(),
      plot.background = element_rect(fill = "white", color = NA),
      panel.background = element_rect(fill = "white", color = NA),
      plot.margin = margin(12, 16, 12, 12)
    )
}

p1 <- ggplot(df_spa, aes(x = Xb, y = Gs)) +
  geom_area(fill = "#8E7CC3", alpha = 0.16) +
  geom_line(color = "#5E4396", linewidth = 1.3) +
  # Línea de desbordamiento (pendiente OR)
  geom_abline(intercept = 0, slope = OR, linetype = "dashed", color = "#4A4A4A", linewidth = 0.8) +
  # Línea de transporte (pendiente negativa -u que intercepta Gt en x=0)
  annotate("segment", x = 0, y = Gt, xend = Xu, yend = 0, color = "#FF6B00", linewidth = 1.2) +
  # Punto de estado (State Point)
  annotate("point", x = X, y = Gi, size = 4.2, shape = 21, fill = "#E63946", color = "#1A1A1A", stroke = 0.9) +
  annotate("text", x = X + 1.2, y = Gi + 12, label = "Punto de estado (tormenta)",
           fontface = "bold", color = "#E63946", hjust = 0, size = 3.5) +
  annotate("text", x = Xu - 1, y = 14,
           label = as.character(as.expression(bquote(italic(X)[u] == .(sprintf("%.1f", Xu)) ~ "kg/m"^3))),
           parse = TRUE, fontface = "bold", color = "#FF6B00", hjust = 1, size = 3.5) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.03))) +
  scale_y_continuous(limits = c(0, max(df_spa$Gs, Gt) * 1.12), expand = expansion(mult = c(0, 0))) +
  labs(
    title = "Análisis de punto de estado: impacto por tormenta",
    subtitle = "Dinámica de flujo de sólidos y superación del límite de transporte gravitatorio",
    x = expression(bold("Concentración de sólidos (" * italic(X) * ", kg/m"^3 * ")")),
    y = expression(bold("Flujo de sólidos (" * italic(G) * ", kg/(m"^2 * "\u00b7d))"))
  ) +
  tema_publicacion()

# 4. GRÁFICA P2: ESQUEMA ESTRUCTURAL
# ------------------------------------------------------------------------------
p2 <- ggplot() +
  # Estructura del sedimentador
  geom_path(aes(x = c(10, 10, 45, 55, 90, 90),
                y = c(50, 15, 0, 0, 15, 50)),
            color = "#1A1A1A", linewidth = 1.3) +

  # Zonas internas
  geom_rect(aes(xmin = 10, xmax = 90, ymin = 28, ymax = 48), fill = "#C5B4E3", alpha = 0.25) +
  geom_polygon(aes(x = c(10, 45, 55, 90, 90, 10),
                   y = c(15, 0, 0, 15, 25, 25)), fill = "#E63946", alpha = 0.16) +

  # Flujos (Vectores)
  annotate("segment", x = 50, y = 60, xend = 50, yend = 45, arrow = arrow(length = unit(0.25, "cm")), linewidth = 1.1, color = "#5E4396") +
  annotate("segment", x = 50, y = 0, xend = 50, yend = -12, arrow = arrow(length = unit(0.25, "cm")), linewidth = 1.1, color = "#FF6B00") +
  annotate("segment", x = 90, y = 48, xend = 110, yend = 48, arrow = arrow(length = unit(0.25, "cm")), linewidth = 1.1, color = "#E63946") +

  # Etiquetas
  annotate("text", x = 50, y = 65, label = "ALIMENTACIÓN (Q + Qr)", fontface = "bold", color = "#5E4396", size = 3.5) +
  annotate("text", x = 112, y = 53, label = "EFLUENTE (RIESGO DE ARRASTRE)", fontface = "bold", color = "#E63946", size = 3.2, hjust = 0.5) +
  annotate("text", x = 50, y = -18, label = "EXTRACCIÓN DE LODOS (u REDUCIDA)", fontface = "bold", color = "#FF6B00", size = 3.4) +
  annotate("text", x = 50, y = 14, label = "MANTO DE LODOS EN EXPANSIÓN", fontface = "bold", size = 3.2, color = "#9D0208") +

  # Ajuste de límites
  xlim(0, 145) + ylim(-25, 75) +
  coord_fixed() +
  theme_void() +
  labs(
    title = "ESQUEMA OPERATIVO DEL SEDIMENTADOR EN TORMENTA",
    subtitle = "Sobrecarga hidráulica y expansión del manto de lodos"
  ) +
  theme(
    plot.title = element_text(size = 13.5, face = "bold", hjust = 0.5, color = "#1A1A1A", margin = margin(t = 10, b = 4)),
    plot.subtitle = element_text(size = 10, hjust = 0.5, color = "#4A4A4A", margin = margin(b = 8)),
    plot.background = element_rect(fill = "white", color = NA)
  )

# 5. RENDERIZADO
# ------------------------------------------------------------------------------
print(p1)
print(p2)

# 6. EXPORTAR LOS GRÁFICOS ------------------------------------------------
ggsave("tormenta_punto_de_estado.png", plot = p1, width = 10, height = 6, dpi = 300, bg = "white")
ggsave("tormenta_esquema.png", plot = p2, width = 10, height = 6, dpi = 300, bg = "white")

# 7. INTERPRETACIÓN ---------------------------------------------------------
# Gráfica P1 (punto de estado): eje x, concentración de sólidos (kg/m³);
# eje y, flujo de sólidos (kg/m²·d). La curva es el flujo gravitatorio
# Gs = v0 * X * exp(-k * X); la línea punteada es el desbordamiento
# (pendiente OR = 31.25 m/d); la línea naranja es el transporte hacia el
# fondo, de (0, Gt) a (Xu, 0); el punto rojo es el punto de estado
# (X = 5.5 kg/m³, Gi = 171.9 kg/m²·d).
# Con los datos del script: Gt = 199.4 kg/m²·d y Xu = 39.9 kg/m³. La línea
# de transporte queda por encima de la curva gravitatoria en gran parte del
# recorrido (hasta unos 81 kg/m²·d por encima): el sedimentador no puede
# evacuar los sólidos a esa velocidad, los sólidos se acumulan y se produce
# el vertido hacia el cuerpo receptor. La tormenta falla porque combina tres
# efectos: más caudal (OR = 31.25 m/d), menos succión (u = 5.0 m/d) y peor
# sedimentabilidad (k = 0.25).
# Gráfica P2 (esquema): muestra dónde ocurre cada flujo. La alimentación
# (Q + Qr) entra por el cilindro central, el efluente clarificado sale por
# los vertederos perimetrales y el lodo se extrae por el fondo. Durante la
# tormenta, el manto de lodos sube porque entra más sólido del que se
# extrae, hasta alcanzar los vertederos.

# 8. QUÉ APRENDIMOS ---------------------------------------------------------
# - Un sedimentador falla cuando la línea de transporte supera la curva
#   gravitatoria, no cuando el caudal sube sin más: aquí fallan a la vez el
#   caudal alto, la succión baja y el lodo degradado.
# - Xu = 39.9 kg/m³ es la señal numérica de la falla: una concentración de
#   lodo espesado así de alta no es operable en la práctica.
# - El punto de estado (5.5, 171.9) queda por debajo de la curva, así que
#   la falla no se ve en el punto de operación: se ve en el resto de la
#   línea de transporte, donde la curva cae por debajo de ella.
