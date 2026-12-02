# ==========================================================================
# Análisis de choque de carga en tratamiento de aguas residuales
# ==========================================================================
# Autor: Dr. José Juan Torres Martínez
# Docente de Ciencias Químicas
# Universidad Autónoma de San Luis Potosí (UASLP)
# México
#
# Material académico para estudiantes
#
# Descripción: Simulación del efecto de un choque de carga sobre un sistema de tratamiento biológico.
# ==========================================================================


# 1. PARÁMETROS DEL MODELO ------------------------------------------------
library(ggplot2)

tiempo_total <- 100
paso         <- 0.1
momentos     <- seq(0, tiempo_total, by = paso)

# Parámetros cinéticos
u_max      <- 0.2      # Tasa máxima de crecimiento específico (h^-1)
Ks         <- 30       # Constante de semisaturación (mg/L)
muerte     <- 0.05     # Tasa de decaimiento (h^-1)
eficiencia <- 0.6      # Rendimiento celular (Y)
dilucion   <- 0.1      # Tasa de dilución del sustrato (h^-1)

# 2. SIMULACIÓN NUMÉRICA --------------------------------------------------
# La biomasa se trata como retenida en el sistema (biopelícula): el balance
# de biomasa no incluye término de lavado por dilución. En un reactor de
# biopelícula la biomasa está adherida al soporte y no sale con el efluente
# a la tasa de dilución; el tiempo de retención de sólidos queda desacoplado
# del tiempo de retención hidráulico (Rittmann y McCarty, Environmental
# Biotechnology: Principles and Applications, 2001; Metcalf y Eddy,
# Wastewater Engineering, 5a ed., 2014). La pérdida de biomasa en este
# modelo simplificado es solo el decaimiento; en una biopelícula real la
# otra pérdida es el desprendimiento (detachment/sloughing), no el lavado
# hidráulico. Si el sistema fuera un quimiostato de mezcla completa con
# salida de biomasa, habría que restar la dilución en dB: dB <- (crecimiento - muerte - dilucion) * biomasa[i] * paso.
# Con el balance de biopelícula, el estado estacionario lo fija
# crecimiento = muerte, es decir S = Ks * muerte / (u_max - muerte) = 10 mg/L
# y X = 108 mg/L con entrada de 100 mg/L; con término de dilución serían
# S = 90 mg/L y X = 4 mg/L, que es el estado estacionario de un quimiostato.
n <- length(momentos)
sustrato <- numeric(n)
biomasa  <- numeric(n)

# Condiciones iniciales
sustrato[1] <- 15
biomasa[1]  <- 50

for (i in 1:(n - 1)) {
  # Cambio de carga orgánica en t = 30
  entrada <- ifelse(momentos[i] < 30, 100, 150)
  
  # Modelo 
  crecimiento <- (u_max * sustrato[i]) / (Ks + sustrato[i])
  
  # Balance de masa (Ecuaciones diferenciales)
  dS <- (dilucion * (entrada - sustrato[i]) - (crecimiento * biomasa[i] / eficiencia)) * paso
  dB <- (crecimiento - muerte) * biomasa[i] * paso
  
  sustrato[i+1] <- sustrato[i] + dS
  biomasa[i+1]  <- biomasa[i] + dB
}

# 3. VISUALIZACIÓN --------------------------------------------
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
      legend.position = "top",
      legend.title = element_text(face = "bold", size = base_size - 1, color = "#1A1A1A"),
      legend.text = element_text(size = base_size - 1.5, color = "#1A1A1A"),
      legend.background = element_blank(),
      legend.key = element_blank(),
      plot.background = element_rect(fill = "white", color = NA),
      panel.background = element_rect(fill = "white", color = NA),
      plot.margin = margin(12, 16, 12, 12)
    )
}

df <- data.frame(Tiempo = momentos, Sustrato = sustrato, Biomasa = biomasa)

# Factor de escala para el eje secundario (Biomasa suele ser mayor)
mult_factor <- 5
y_anot <- max(max(df$Sustrato), max(df$Biomasa / mult_factor)) * 1.07

grafico <- ggplot(df, aes(x = Tiempo)) +
  # Delimitación técnica de fases
  geom_vline(xintercept = 30, linetype = "dashed", color = "#FF6B00", linewidth = 0.9) +

  # Curva de Sustrato (Eje Principal)
  geom_line(aes(y = Sustrato, color = "Sustrato"), linewidth = 1.3) +

  # Curva de Biomasa (Escalada para el Eje secundario)
  geom_line(aes(y = Biomasa / mult_factor, color = "Biomasa"), linewidth = 1.3) +

  # Configuración de Ejes
  scale_y_continuous(
    name = expression(bold("Sustrato (" * italic(S) * ", mg/L)")),
    limits = c(0, y_anot * 1.08),
    expand = expansion(mult = c(0, 0)),
    sec.axis = sec_axis(~ . * mult_factor,
                        name = expression(bold("Biomasa (" * italic(X) * ", mg/L)")))
  ) +
  scale_x_continuous(expand = expansion(mult = c(0.01, 0.02))) +

  annotate("text", x = 15, y = y_anot, label = "Estado estacionario",
           size = 3.5, fontface = "bold", color = "#4A4A4A") +
  annotate("text", x = 65, y = y_anot, label = "Respuesta a transitorio (choque de carga)",
           size = 3.5, fontface = "bold", color = "#FF6B00") +

  # Estética y colores (EVA-02 / EVA-01)
  scale_color_manual(values = c("Sustrato" = "#E63946", "Biomasa" = "#5E4396")) +
  labs(
    title = "Cinética de biopelícula: Balance de masa y crecimiento",
    subtitle = expression("Simulación con cambio de carga orgánica en " * italic(t) == 30 ~ "h (100 a 150 mg/L)"),
    x = expression(bold("Tiempo de operación (" * italic(t) * ", h)")),
    color = "Variable"
  ) +
  tema_publicacion() +
  theme(
    axis.title.y.left = element_text(color = "#E63946"),
    axis.text.y.left = element_text(color = "#E63946"),
    axis.title.y.right = element_text(color = "#5E4396"),
    axis.text.y.right = element_text(color = "#5E4396")
  )

print(grafico)

# 4. EXPORTAR EL GRÁFICO ---------------------------------------------------
ggsave("choque_de_carga.png", plot = grafico, width = 10, height = 6, dpi = 300, bg = "white")

# 5. INTERPRETACIÓN ---------------------------------------------------------
# El gráfico muestra la respuesta del sistema al choque de carga en t = 30 h.
# Eje x: tiempo de operación (h). Eje izquierdo: sustrato (mg/L). Eje derecho:
# biomasa (mg/L). La línea de biomasa se divide entre 5 solo para dibujarla en
# la misma escala; el eje derecho devuelve sus valores reales (mg/L).
# Con los parámetros del script, el sustrato sube al inicio hasta unos 21 mg/L
# y luego baja hacia unos 10 mg/L, mientras la biomasa crece de 50 mg/L hacia
# unos 108 mg/L antes del choque. Al subir la carga de entrada de 100 a
# 150 mg/L en t = 30 h, el sustrato apenas se mueve (sigue cerca de 10 mg/L)
# y la biomasa sube hasta unos 168 mg/L: el sistema absorbe el choque
# produciendo más biomasa en lugar de acumular sustrato.
# La línea vertical marca el momento del cambio de carga.

# 6. QUÉ APRENDIMOS ---------------------------------------------------------
# - Un choque de carga no siempre se ve como un pico de sustrato: si la
#   biomasa tiene capacidad de crecimiento, el sustrato se mantiene bajo y
#   el efecto aparece como más biomasa.
# - El estado estacionario lo fija la cinética (cuando el crecimiento iguala
#   al decaimiento), no la carga de entrada: por eso el sustrato se estabiliza
#   cerca del mismo valor antes y después del choque.
# - La integración de Euler con paso de 0.1 h es estable con estos parámetros
#   y el sustrato nunca toma valores negativos.
