# ==========================================================================
# Diseño y análisis de sedimentador secundario
# ==========================================================================
# Autor: Dr. José Juan Torres Martínez
# Docente de Ciencias Químicas
# Universidad Autónoma de San Luis Potosí (UASLP)
# México
#
# Material académico para estudiantes
#
# Descripción: Diseño y análisis hidráulico de un sedimentador secundario para tratamiento de aguas residuales.
# ==========================================================================


# 1. PREPARACIÓN DE ENTORNO
# ------------------------------------------------------------------------------
if (!require("pacman")) install.packages("pacman")
pacman::p_load(ggplot2, dplyr)

# 2. PARÁMETROS OPERATIVOS Y DE DISEÑO
Q  <- 10000      # Caudal de entrada de agua residual (m3/d)
Qr <- 5000       # Caudal de recirculación de lodos (m3/d)
X  <- 3.0        # Concentración de Sólidos Suspendidos en el licor mezcla (kg/m3 o g/L)
A  <- 600        # Área superficial del sedimentador (m2)

# Parámetros de sedimentación del lodo (Lodo de buena sedimentación)
v0 <- 150        # Velocidad máxima de sedimentación teórica (m/d)
k  <- 0.15       # Coeficiente de compactación del lodo (m3/kg)

# 3. CÁLCULOS HIDRÁULICOS Y DE FLUJO
overflow_rate <- Q / A                 # Tasa de desbordamiento (m/d)
u_underflow   <- Qr / A                # Velocidad del flujo inferior o succión (m/d)
G_in          <- overflow_rate * X     # Flujo de sólidos hacia el efluente (kg/m2-d)
G_T           <- (Q + Qr) * X / A      # Flujo total de sólidos aplicados (kg/m2-d)
X_u           <- G_T / u_underflow     # Concentración de lodo en el fondo (kg/m3)

# Mostrar resultados en consola
cat("--- RESULTADOS DEL DISEÑO DEL SEDIMENTADOR ---\n")
cat(sprintf("Tasa de desbordamiento (Overflow): %.2f m/d\n", overflow_rate))
cat(sprintf("Flujo de sólidos total aplicado: %.2f kg/m2-d\n", G_T))
cat(sprintf("Concentración de lodo espesado (Fondo): %.2f kg/m3\n", X_u))

# 4. GRÁFICA 1: ANÁLISIS DE PUNTO DE ESTADO (CINÉTICA)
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

X_seq <- seq(0, 20, by = 0.1)

# Curva de flujo de sedimentación por gravedad
df_spa <- data.frame(Xb = X_seq) %>%
  mutate(Gs = v0 * exp(-k * Xb) * Xb)

p1 <- ggplot(df_spa, aes(x = Xb, y = Gs)) +
  geom_area(fill = "#8E7CC3", alpha = 0.16) +
  geom_line(color = "#5E4396", linewidth = 1.3) +
  # Línea de desbordamiento (pendiente = tasa de desbordamiento)
  geom_abline(intercept = 0, slope = overflow_rate, linetype = "dashed", color = "#4A4A4A", linewidth = 0.8) +
  # Línea de flujo inferior (de (0, G_T) a (X_u, 0))
  annotate("segment", x = 0, y = G_T, xend = X_u, yend = 0, color = "#FF6B00", linewidth = 1.15) +
  # Punto de estado
  annotate("point", x = X, y = G_in, size = 4.2, shape = 21, fill = "#E63946", color = "#1A1A1A", stroke = 0.9) +
  annotate("text", x = X + 0.4, y = G_in + 18, label = "Punto de estado",
           fontface = "bold", color = "#E63946", hjust = 0, size = 3.6) +
  annotate("text", x = X_u + 0.3, y = 14,
           label = as.character(as.expression(bquote(italic(X)[u] == .(sprintf("%.1f", X_u)) ~ "kg/m"^3))),
           parse = TRUE, color = "#FF6B00", fontface = "bold", hjust = 0, size = 3.5) +
  annotate("text", x = 0.5, y = G_T + 14,
           label = as.character(as.expression(bquote(italic(G)[T] == .(sprintf("%.1f", G_T)) ~ "kg/(m"^2 * "\u00b7d)"))),
           parse = TRUE, color = "#FF6B00", fontface = "bold", hjust = 0, size = 3.5) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.04))) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.06))) +
  labs(
    title = "Análisis de punto de estado (State-Point Analysis)",
    subtitle = sprintf("Sedimentador de A = %.0f m² | Q = %s m³/d | Qr = %s m³/d", A, format(Q, big.mark = ","), format(Qr, big.mark = ",")),
    x = expression(bold("Concentración de sólidos (" * italic(X) * ", kg/m"^3 * ")")),
    y = expression(bold("Flujo de sólidos (" * italic(G) * ", kg/(m"^2 * "\u00b7d))"))
  ) +
  coord_cartesian(ylim = c(0, max(df_spa$Gs, G_T) + 25)) +
  tema_publicacion()

# 5. GRÁFICA 2: ESQUEMA ESTRUCTURAL DEL SEDIMENTADOR
# ------------------------------------------------------------------------------
p2 <- ggplot() +
  # Estructura del sedimentador
  geom_path(aes(x = c(10, 10, 45, 55, 90, 90),
                y = c(50, 15, 0, 0, 15, 50)),
            color = "#1A1A1A", linewidth = 1.3) +

  # Zonas internas
  geom_rect(aes(xmin = 10, xmax = 90, ymin = 28, ymax = 48), fill = "#C5B4E3", alpha = 0.25) +
  geom_polygon(aes(x = c(10, 45, 55, 90, 90, 10),
                   y = c(15, 0, 0, 15, 25, 25)), fill = "#8E7CC3", alpha = 0.22) +

  # Flujos (Vectores)
  annotate("segment", x = 50, y = 60, xend = 50, yend = 45, arrow = arrow(length = unit(0.25, "cm")), linewidth = 1.1, color = "#5E4396") +
  annotate("segment", x = 50, y = 0, xend = 50, yend = -12, arrow = arrow(length = unit(0.25, "cm")), linewidth = 1.1, color = "#FF6B00") +
  annotate("segment", x = 90, y = 48, xend = 110, yend = 48, arrow = arrow(length = unit(0.25, "cm")), linewidth = 1.1, color = "#8E7CC3") +

  # Etiquetas
  annotate("text", x = 50, y = 65, label = "ALIMENTACIÓN (Q + Qr)", fontface = "bold", color = "#5E4396", size = 3.6) +
  annotate("text", x = 112, y = 53, label = "EFLUENTE CLARIFICADO", fontface = "bold", color = "#5E4396", size = 3.4, hjust = 0.5) +
  annotate("text", x = 50, y = -18, label = "EXTRACCIÓN DE LODOS", fontface = "bold", color = "#FF6B00", size = 3.5) +
  annotate("text", x = 50, y = 14, label = "MANTO DE LODOS", fontface = "bold", size = 3.2, color = "#4A4A4A") +
  annotate("text", x = 50, y = 38, label = "ZONA DE CLARIFICACIÓN", fontface = "bold", size = 3.2, color = "#5E4396") +

  # Ajuste de límites
  xlim(0, 140) + ylim(-25, 75) +
  coord_fixed() +
  theme_void() +
  labs(
    title = "ESQUEMA OPERATIVO DEL SEDIMENTADOR",
    subtitle = "Flujos hidráulicos y zonas de separación sólido-líquido"
  ) +
  theme(
    plot.title = element_text(size = 14, face = "bold", hjust = 0.5, color = "#1A1A1A", margin = margin(t = 10, b = 4)),
    plot.subtitle = element_text(size = 10, hjust = 0.5, color = "#4A4A4A", margin = margin(b = 8)),
    plot.background = element_rect(fill = "white", color = NA)
  )

# 6. RENDERIZADO
# ------------------------------------------------------------------------------
print(p1)
print(p2)

# 7. EXPORTAR LOS GRÁFICOS ------------------------------------------------
ggsave("sedimentador_punto_de_estado.png", plot = p1, width = 10, height = 6, dpi = 300, bg = "white")
ggsave("sedimentador_esquema.png", plot = p2, width = 10, height = 6, dpi = 300, bg = "white")

# 8. INTERPRETACIÓN ---------------------------------------------------------
# Gráfica 1 (punto de estado): eje x, concentración de sólidos X (kg/m³);
# eje y, flujo de sólidos (kg/m²·d). La curva es el flujo gravitatorio
# Gs = v0 * X * exp(-k * X); la línea punteada es el desbordamiento
# (pendiente OR = 16.67 m/d); la línea naranja es el transporte hacia el
# fondo, de (0, Gt) a (Xu, 0); el punto rojo es el punto de estado
# (X = 3.0 kg/m³, Gi = 50.0 kg/m²·d).
# Con los datos del script: Gt = 75.0 kg/m²·d y Xu = 9.0 kg/m³. La línea de
# transporte queda por debajo de la curva gravitatoria en todo el recorrido
# (la curva llega a 367.9 kg/m²·d en X = 6.7 kg/m³): el sedimentador opera
# bien y tiene margen, porque el lodo sedimenta bien (k = 0.15) y el flujo
# total aplicado es bajo frente a la capacidad de transporte.
# Gráfica 2 (esquema): muestra dónde ocurre cada flujo. La alimentación
# (Q + Qr) entra por el cilindro central, el efluente clarificado sale por
# los vertederos perimetrales y el lodo espesado (Xu = 9.0 kg/m³) se extrae
# por el fondo desde el manto de lodos.

# 9. QUÉ APRENDIMOS ---------------------------------------------------------
# - El diseño se verifica con el punto de estado: no basta con calcular
#   OR = Q / A; hay que comprobar que la línea de transporte no supere la
#   curva gravitatoria.
# - Xu = Gt / u sale de los datos: con Q = 10,000 y Qr = 5,000 m³/d sobre
#   600 m², el lodo se espesa de 3.0 a 9.0 kg/m³ en el fondo.
# - El margen de este diseño es amplio (Gt = 75 frente a una capacidad
#   máxima de 367.9 kg/m²·d): el sedimentador aguantaría más carga o un lodo
#   peor antes de fallar.
