# ==========================================================================
# Planta de procesados cárnicos
# ==========================================================================
# Autor: Dr. José Juan Torres Martínez
# Docente de Ciencias Químicas
# Universidad Autónoma de San Luis Potosí (UASLP)
# México
#
# Material académico para estudiantes
#
# Descripción: Simulación del tratamiento de aguas residuales de una planta de procesados cárnicos.
# ==========================================================================


# 1. PREPARACIÓN DE ENTORNO
# ------------------------------------------------------------------------------
if (!require("pacman")) install.packages("pacman")
pacman::p_load(ggplot2, dplyr, patchwork)

#La estabilidad del tratamiento de efluentes en una planta de productos cárnicos 
#se ve alterada por una descarga masiva de grasas y desinfectantes químicos. 
#Un sedimentador de 500 m² (diseño compacto) enfrenta 4 estados operativos 
#con comportamientos físicos muy contrastantes:
#1) Estado Basal: Flujo de 10,000 m³/d con una recirculación mínima de 2,000 m³/d. 
#El lodo es pesado y sedimenta rápido (k=0.12, X=3.0 kg/m³).
#2) Lavado de Sólidos (Washout): Se duplica el flujo de entrada a 20,000 m³/d por 
#limpieza de planta, manteniendo la recirculación baja, lo que dispara la 
#velocidad de desbordamiento.
#3) Choque Químico y Bulking: El ingreso de desinfectantes reduce la velocidad 
#de caída (v0 cae a 90 m/d) y aumenta k a 0.38, mientras la biomasa sube a 5.0 kg/m³.
#4) Estrategia de Purga Extrema: Para evitar el colapso, se detiene parte de la 
#producción (Q=5,000 m³/d) y se maximiza la recirculación a 15,000 m³/d para 
#compactar el lodo residual.
#Explique cómo varían los límites de transporte en estas 4 condiciones extremas.

# 2. ESCENARIOS OPERATIVOS
# ------------------------------------------------------------------------------
A  <- 500         # Área  pequeña

escenarios_carnicos <- data.frame(
  ID = 1:4,
  Estado = c("Basal (Estable)", "Lavado (Hidráulico)", "Choque (Cinético)", "Purga (Recuperación)"),
  Q  = c(10000, 20000, 15000, 5000),
  Qr = c(2000,  2000,  5000,  15000),
  X  = c(3.0,   2.5,   5.0,   4.0),
  k  = c(0.12,  0.15,  0.38,  0.30),
  v0 = c(160,   160,   90,    110)
)

# 3. FUNCIÓN DE CÁLCULO Y GRAFICACIÓN
# ------------------------------------------------------------------------------
tema_publicacion <- function(base_size = 10) {
  theme_classic(base_size = base_size) +
    theme(
      plot.title = element_text(face = "bold", size = base_size + 1.5, hjust = 0.5,
                                margin = margin(b = 2)),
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
  # Ecuaciones
  OR  <- datos$Q / A
  u   <- datos$Qr / A
  Gi  <- OR * datos$X
  Gt  <- (datos$Q + datos$Qr) * datos$X / A
  Xu  <- Gt / u

  # El rango llega a 30 kg/m³ para que se vea completo el extremo de la línea
  # de transporte (Xu = 27.5 kg/m³ en el escenario de lavado).
  df_curva <- data.frame(Xb = seq(0, 30, length.out = 400)) %>%
    mutate(Gs = datos$v0 * exp(-datos$k * Xb) * Xb)

  # Asignación de colores EVA-01/EVA-02 por estado operativo
  color_fill <- switch(datos$ID, "#90EE90", "#8E7CC3", "#E63946", "#FFB703")
  color_line <- switch(datos$ID, "#5E4396", "#5E4396", "#9D0208", "#FF6B00")

  ggplot(df_curva, aes(x = Xb, y = Gs)) +
    geom_area(fill = color_fill, alpha = 0.2) +
    geom_line(color = color_line, linewidth = 1.2) +
    # Línea de desbordamiento
    geom_abline(intercept = 0, slope = OR, linetype = "dashed", color = "#4A4A4A", linewidth = 0.7) +
    # Línea de transporte con intercepto Gt y pendiente -u
    annotate("segment", x = 0, y = Gt, xend = Xu, yend = 0, color = "#1A1A1A", linewidth = 0.95) +
    # Punto de estado
    annotate("point", x = datos$X, y = Gi, size = 3.5, shape = 21, fill = color_line, color = "#1A1A1A", stroke = 0.85) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.03))) +
    scale_y_continuous(limits = c(0, max(df_curva$Gs, Gt) * 1.1), expand = expansion(mult = c(0, 0))) +
    labs(
      title = paste(datos$ID, "-", datos$Estado),
      subtitle = sprintf("OR: %.1f | u: %.1f | Gt: %.1f | Xu: %.1f", OR, u, Gt, Xu),
      x = expression(bold("Concentración (" * italic(X) * ", kg/m"^3 * ")")),
      y = expression(bold("Flujo (" * italic(G) * ", kg/(m"^2 * "\u00b7d))"))
    ) +
    tema_publicacion(base_size = 10) +
    theme(plot.title = element_text(color = color_line))
}

# 4. GENERACIÓN DE OBJETOS
# ------------------------------------------------------------------------------
g1 <- crear_grafico_spa(escenarios_carnicos[1,])
g2 <- crear_grafico_spa(escenarios_carnicos[2,])
g3 <- crear_grafico_spa(escenarios_carnicos[3,])
g4 <- crear_grafico_spa(escenarios_carnicos[4,])

# 5. RENDERIZADO FINAL
# ------------------------------------------------------------------------------
grafico_final <- (g1 | g2) / (g3 | g4) +
  plot_annotation(
    title = "VARIABILIDAD OPERATIVA EN SEDIMENTACIÓN INDUSTRIAL",
    subtitle = "Comparativa de estados críticos: Hidráulicos vs. Cinéticos",
    theme = theme(
      plot.title = element_text(size = 15, face = "bold", hjust = 0.5, color = "#1A1A1A"),
      plot.subtitle = element_text(size = 10.5, hjust = 0.5, color = "#4A4A4A"),
      plot.background = element_rect(fill = "white", color = NA)
    )
  )

print(grafico_final)

# 6. EXPORTAR EL GRÁFICO ---------------------------------------------------
ggsave("carnicos_4_estados.png", plot = grafico_final, width = 12, height = 8, dpi = 300, bg = "white")

# 7. INTERPRETACIÓN ---------------------------------------------------------
# Cada panel muestra el análisis de punto de estado de un escenario.
# Eje x: concentración de sólidos X (kg/m³). Eje y: flujo de sólidos G (kg/m²·d).
# La curva es el flujo gravitatorio Gs = v0 * X * exp(-k * X); la línea
# punteada es el desbordamiento (pendiente OR = Q / A); la línea oscura es
# el transporte hacia el fondo, de (0, Gt) a (Xu, 0); el punto es el punto
# de estado (X, Gi). El sistema falla cuando la línea de transporte queda
# por encima de la curva gravitatoria.
# Con los datos del script: Basal Gt = 72.0 y Xu = 18.0 kg/m³ (opera bien,
# con el lodo rápido v0 = 160 m/d); Lavado Gt = 110.0 y Xu = 27.5 kg/m³
# (opera bien, pero Xu es muy alto: el lodo espesado queda diluido porque la
# succión u es solo 4.0 m/d); Choque Gt = 200.0 y Xu = 20.0 kg/m³ (la línea
# de transporte supera la curva: falla por bulking químico); Purga
# Gt = 160.0 y Xu = 5.3 kg/m³ (al bajar Q a 5,000 m³/d y subir Qr a
# 15,000 m³/d, la línea vuelve a quedar por debajo de la curva).

# 8. QUÉ APRENDIMOS ---------------------------------------------------------
# - El lavado hidráulico y el choque químico fallan por motivos distintos:
#   el lavado sube OR a 40.0 m/d sin tocar la cinética del lodo, mientras el
#   choque aplasta la curva gravitatoria (v0 cae a 90 m/d y k sube a 0.38).
# - La purga extrema no baja el flujo total de sólidos (Gt sigue en 160.0
#   kg/m²·d): lo que hace es subir la velocidad de succión u a 30.0 m/d, con
#   lo que Xu baja de 20.0 a 5.3 kg/m³ y el transporte vuelve a ser posible.
# - Cada escenario tiene su propia v0 en la tabla de datos: el lodo no
#   sedimenta igual en los cuatro estados, y eso es lo que cambia la curva.
