# ==========================================================================
# Dinámica de estabilidad en 4 estados críticos
# ==========================================================================
# Autor: Dr. José Juan Torres Martínez
# Docente de Ciencias Químicas
# Universidad Autónoma de San Luis Potosí (UASLP)
# México
#
# Material académico para estudiantes
#
# Descripción: Simulación de la dinámica de estabilidad de un sistema de lodos activados en cuatro estados críticos.
# ==========================================================================


# 1. PREPARACIÓN DE ENTORNO
# ------------------------------------------------------------------------------
if (!require("pacman")) install.packages("pacman")
pacman::p_load(ggplot2, dplyr, patchwork)

#La integridad de una cuenca fluvial se analiza a través de cuatro estados 
#operativos críticos de un sedimentador de 800 m². El sistema debe enfrentar: 
#1) Una operación basal de 15,000 m³/d con lodo granular (k=0.18). 
#2) Un pico de carga orgánica al mediodía que eleva la biomasa a 4.5 kg/m³. 
#3) El impacto de una tormenta extraordinaria que eleva el flujo a 25,000 m³/d 
#y degrada la sedimentabilidad (k=0.25), reduciendo la succión a 4,000 m³/d. 
#4) Una fase de recuperación post-tormenta donde se intenta purgar el exceso
#de sólidos con un caudal de entrada Q = 18,000 m³/d e incrementando la
#recirculación a 10,000 m³/d.
#Si en cualquiera de estos estados el flujo total de sólidos excede la 
#capacidad de transporte, se producirá un vertido masivo hacia el cuerpo 
#receptor, provocando una eutrofización acelerada y un agotamiento severo 
#del oxígeno disuelto que amenaza directamente la biodiversidad acuática.
#Explique el comportamiento operativo en esta secuencia de 4 puntos de estado.

# 2. PARÁMETROS
# ------------------------------------------------------------------------------
A <- 800
v0 <- 140

escenarios <- data.frame(
  ID = 1:4,
  Estado = c("Basal", "Pico Orgánico", "Tormenta", "Recuperación"),
  Q  = c(15000, 15000, 25000, 18000),
  Qr = c(7500,  7500,  4000,  10000),
  X  = c(3.5,   4.5,   5.5,   4.0),
  k  = c(0.18,  0.18,  0.25,  0.22)
)

# 3. FUNCIÓN PARA GENERAR CADA GRÁFICO DE PUNTO DE ESTADO
# ------------------------------------------------------------------------------
tema_publicacion <- function(base_size = 10) {
  theme_classic(base_size = base_size) +
    theme(
      plot.title = element_text(face = "bold", size = base_size + 1.5, hjust = 0.5,
                                color = "#1A1A1A", margin = margin(b = 2)),
      plot.subtitle = element_text(size = base_size - 2, hjust = 0.5,
                                   color = "#4A4A4A", margin = margin(b = 6)),
      plot.title.position = "plot",
      axis.title = element_text(face = "bold", size = base_size - 1, color = "#1A1A1A"),
      axis.text = element_text(size = base_size - 2, color = "#1A1A1A"),
      axis.line = element_line(color = "#1A1A1A", linewidth = 0.65),
      axis.ticks = element_line(color = "#1A1A1A", linewidth = 0.55),
      panel.grid.major = element_line(color = "gray84", linetype = "dotted", linewidth = 0.4),
      panel.grid.minor = element_blank(),
      plot.background = element_rect(fill = "white", color = NA),
      panel.background = element_rect(fill = "white", color = NA),
      plot.margin = margin(8, 10, 8, 8)
    )
}

crear_grafico_spa <- function(datos) {
  # Cálculos
  OR  <- datos$Q / A
  u   <- datos$Qr / A
  Gi  <- OR * datos$X
  Gt  <- (datos$Q + datos$Qr) * datos$X / A
  Xu  <- Gt / u

  # Curva de flujo gravitatorio específica del escenario
  # El rango llega a 45 kg/m³ para que se vea completo el extremo de la línea
  # de transporte (Xu = 39.9 kg/m³ en el escenario de tormenta).
  df_curva <- data.frame(Xb = seq(0, 45, length.out = 300)) %>%
    mutate(Gs = v0 * exp(-datos$k * Xb) * Xb)

  ggplot(df_curva, aes(x = Xb, y = Gs)) +
    geom_area(fill = "#8E7CC3", alpha = 0.16) +
    geom_line(color = "#5E4396", linewidth = 1.1) +
    # Línea de desbordamiento
    geom_abline(intercept = 0, slope = OR, linetype = "dashed", color = "#4A4A4A", linewidth = 0.7) +
    # Línea de transporte
    annotate("segment", x = 0, y = Gt, xend = Xu, yend = 0, color = "#FF6B00", linewidth = 1.0) +
    # Punto de estado
    annotate("point", x = datos$X, y = Gi, size = 3.4, shape = 21, fill = "#E63946", color = "#1A1A1A", stroke = 0.85) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.03))) +
    scale_y_continuous(limits = c(0, max(df_curva$Gs, Gt) * 1.1), expand = expansion(mult = c(0, 0))) +
    labs(
      title = paste(datos$ID, "-", datos$Estado),
      subtitle = sprintf("Q: %s | Qr: %s | X: %.1f | k: %.2f | Gt: %.1f | Xu: %.1f", datos$Q, datos$Qr, datos$X, datos$k, Gt, Xu),
      x = expression(bold("Concentración (" * italic(X) * ", kg/m"^3 * ")")),
      y = expression(bold("Flujo (" * italic(G) * ", kg/(m"^2 * "\u00b7d))"))
    ) +
    tema_publicacion(base_size = 10)
}

# 4. GENERACIÓN DE LOS 4 OBJETOS
# ------------------------------------------------------------------------------
g1 <- crear_grafico_spa(escenarios[1,])
g2 <- crear_grafico_spa(escenarios[2,])
g3 <- crear_grafico_spa(escenarios[3,])
g4 <- crear_grafico_spa(escenarios[4,])

# 5. RENDERIZADO (DISTRIBUCIÓN 2x2)
# ------------------------------------------------------------------------------
grafico_final <- (g1 | g2) / (g3 | g4) +
  plot_annotation(
    title = "ANÁLISIS TEMPORAL DE PUNTO DE ESTADO",
    subtitle = "Evaluación de la resiliencia del sedimentador ante eventos dinámicos",
    theme = theme(
      plot.title = element_text(size = 15, face = "bold", hjust = 0.5, color = "#1A1A1A"),
      plot.subtitle = element_text(size = 10.5, hjust = 0.5, color = "#4A4A4A"),
      plot.background = element_rect(fill = "white", color = NA)
    )
  )

print(grafico_final)

# 6. EXPORTAR EL GRÁFICO ---------------------------------------------------
ggsave("estabilidad_4_estados.png", plot = grafico_final, width = 12, height = 8, dpi = 300, bg = "white")

# 7. INTERPRETACIÓN ---------------------------------------------------------
# Cada panel muestra el análisis de punto de estado de un escenario.
# Eje x: concentración de sólidos X (kg/m³). Eje y: flujo de sólidos (kg/m²·d).
# La curva es el flujo gravitatorio Gs = v0 * X * exp(-k * X); la línea
# punteada es el desbordamiento (pendiente OR = Q / A); la línea naranja es
# el transporte hacia el fondo, de (0, Gt) a (Xu, 0); el punto rojo es el
# punto de estado (X, Gi). El sistema falla cuando la línea de transporte
# queda por encima de la curva gravitatoria: el lodo no puede evacuarse a
# esa velocidad y los sólidos se acumulan.
# Con los datos del script: Basal Gt = 98.4 y Xu = 10.5 kg/m³ (opera bien);
# Pico Orgánico Gt = 126.6 y Xu = 13.5 kg/m³ (opera bien); Tormenta
# Gt = 199.4 y Xu = 39.9 kg/m³ (la línea de transporte supera la curva: el
# sedimentador no puede evacuar los sólidos y se produce el vertido);
# Recuperación Gt = 140.0 y Xu = 11.2 kg/m³ (vuelve a operar bien).

# 8. QUÉ APRENDIMOS ---------------------------------------------------------
# - La tormenta no solo sube el caudal: al bajar la recirculación a
#   4,000 m³/d y empeorar la sedimentabilidad (k = 0.25), el flujo total de
#   sólidos (Gt = 199.4 kg/m²·d) supera lo que la gravedad puede transportar.
# - La recuperación funciona porque subir la recirculación a 10,000 m³/d
#   baja Xu de 39.9 a 11.2 kg/m³ y la línea de transporte vuelve a quedar
#   por debajo de la curva gravitatoria.
# - Xu es la concentración de lodo espesado en el fondo: valores muy altos
#   (como 39.9 kg/m³) no son operables en la práctica y señalan la falla.

