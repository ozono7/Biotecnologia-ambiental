# ==========================================================================
# Impacto de vertidos tóxicos en procesado de alimentos
# ==========================================================================
# Autor: Dr. José Juan Torres Martínez
# Docente de Ciencias Químicas
# Universidad Autónoma de San Luis Potosí (UASLP)
# México
#
# Material académico para estudiantes
#
# Descripción: Simulación del impacto de vertidos tóxicos sobre el tratamiento de aguas residuales de una planta de alimentos.
# ==========================================================================


# 1. PREPARACIÓN DE ENTORNO
# ------------------------------------------------------------------------------
if (!require("pacman")) install.packages("pacman")
pacman::p_load(ggplot2, dplyr, patchwork)

#La estabilidad del sistema de lodos activados en una planta procesadora de 
#alimentos se ve amenazada por una descarga accidental de amonios cuaternarios 
#utilizados en la desinfección de líneas. Un sedimentador de 650 m² debe 
#gestionar la biomasa bajo 4 condiciones críticas de toxicidad:
#1) Operación de Régimen: Flujo de 12,000 m³/d con recirculación de 6,000 m³/d 
#y biomasa de 3.2 kg/m³. El lodo presenta excelente salud (k=0.15).
#2) Fase de Inhibición Inicial: El ingreso del tóxico altera la estructura del 
#flóculo, elevando el coeficiente de compactación a k=0.26, manteniendo los 
#flujos constantes pero reduciendo la velocidad de caída.
#3) Colapso por Bulking Químico (Colapso): La persistencia del tóxico eleva k a 0.40 y
#la concentración de sólidos sube a 5.5 kg/m³: el tóxico inhibe la actividad y
#desflocula el lodo, la sedimentación falla y los sólidos que siguen entrando se
#acumulan en el sistema porque ya no se evacuan. La muerte celular no crea sólidos:
#la lisis reduce la biomasa activa y libera su contenido; lo que sube X es la
#acumulación de sólidos no evacuados, no la muerte en sí. Con X = 5.5 kg/m³ el
#flujo total de sólidos supera los límites físicos de transporte.
#4) Protocolo de Rescate: Se reduce el flujo de entrada a 8,000 m³/d y se 
#incrementa drásticamente la recirculación a 14,000 m³/d para forzar la 
#evacuación de sólidos y evitar el vertido al receptor.
#Si el flujo total de sólidos excede la capacidad de transporte, se producirá 
#una pérdida masiva de biomasa y el incumplimiento de la normativa ambiental.
#Explique el comportamiento operativo ante estos eventos de toxicidad.

# 2. PARÁMETROS
# ------------------------------------------------------------------------------
A  <- 650         # Área (m2)
v0 <- 140         # Velocidad máxima (m/d)

escenarios_alimentos <- data.frame(
  ID = 1:4,
  Estado = c("Régimen", "Inhibición", "Colapso", "Rescate"),
  Q  = c(12000, 12000, 12000, 8000),
  Qr = c(6000,  6000,  6000,  14000),
  X  = c(3.2,   3.2,   5.5,   4.5),
  k  = c(0.15,  0.26,  0.40,  0.40)
)

# 3. FUNCIÓN DE CÁLCULO Y GRAFICACIÓN
# ------------------------------------------------------------------------------
tema_publicacion <- function(base_size = 10) {
  theme_classic(base_size = base_size) +
    theme(
      plot.title = element_text(face = "bold", size = base_size + 1.5, hjust = 0.5,
                                color = "#5E4396", margin = margin(b = 2)),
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

  # Curva de Vesilind específica
  df_curva <- data.frame(Xb = seq(0, 25, length.out = 300)) %>%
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
      title = paste("Fase", datos$ID, ":", datos$Estado),
      subtitle = sprintf("X: %.1f | k: %.2f | Gt: %.1f | Xu: %.1f", datos$X, datos$k, Gt, Xu),
      x = expression(bold("Concentración (" * italic(X) * ", kg/m"^3 * ")")),
      y = expression(bold("Flujo (" * italic(G) * ", kg/(m"^2 * "\u00b7d))"))
    ) +
    tema_publicacion(base_size = 10)
}

# 4. GENERACIÓN DE OBJETOS
# ------------------------------------------------------------------------------
g1 <- crear_grafico_spa(escenarios_alimentos[1,])
g2 <- crear_grafico_spa(escenarios_alimentos[2,])
g3 <- crear_grafico_spa(escenarios_alimentos[3,])
g4 <- crear_grafico_spa(escenarios_alimentos[4,])

# 5. RENDERIZADO FINAL
# ------------------------------------------------------------------------------
grafico_final <- (g1 | g2) / (g3 | g4) +
  plot_annotation(
    title = "DINÁMICA DE FALLA POR TOXICIDAD EN PLANTA DE ALIMENTOS",
    subtitle = "Análisis de Puntos de Estado bajo estrés por amonios cuaternarios",
    theme = theme(
      plot.title = element_text(size = 14, face = "bold", hjust = 0.5, color = "#1A1A1A"),
      plot.subtitle = element_text(size = 10.5, hjust = 0.5, color = "#4A4A4A"),
      plot.background = element_rect(fill = "white", color = NA)
    )
  )

print(grafico_final)

# 6. EXPORTAR EL GRÁFICO ---------------------------------------------------
ggsave("vertidos_toxicos_4_fases.png", plot = grafico_final, width = 12, height = 8, dpi = 300, bg = "white")

# 7. INTERPRETACIÓN ---------------------------------------------------------
# Cada panel muestra el análisis de punto de estado de una fase.
# Eje x: concentración de sólidos X (kg/m³). Eje y: flujo de sólidos (kg/m²·d).
# La curva es el flujo gravitatorio Gs = v0 * X * exp(-k * X); la línea
# punteada es el desbordamiento (pendiente OR = Q / A); la línea naranja es
# el transporte hacia el fondo, de (0, Gt) a (Xu, 0); el punto rojo es el
# punto de estado (X, Gi). El sistema falla cuando la línea de transporte
# queda por encima de la curva gravitatoria.
# Con los datos del script: Régimen Gt = 88.6 y Xu = 9.6 kg/m³ (opera bien);
# Inhibición Gt = 88.6 y Xu = 9.6 kg/m³ (la curva baja por k = 0.26, pero la
# línea de transporte sigue por debajo y el sistema aguanta); Colapso
# Gt = 152.3 y Xu = 16.5 kg/m³ (la línea de transporte supera la curva: el
# lodo no se evacua y se pierde biomasa); Rescate Gt = 152.3 y Xu = 7.1 kg/m³
# (al bajar Q a 8,000 m³/d y subir Qr a 14,000 m³/d, la línea vuelve a quedar
# por debajo de la curva y el sistema se recupera).

# 8. QUÉ APRENDIMOS ---------------------------------------------------------
# - El tóxico no cambia los caudales: cambia k (0.15 a 0.40), es decir, la
#   capacidad del lodo para sedimentar. Por eso la curva gravitatoria se
#   aplasta y el mismo flujo total de sólidos deja de ser transportable.
# - El rescate no baja el flujo total de sólidos (Gt sigue en 152.3
#   kg/m²·d): lo que hace es aumentar la velocidad de succión u, con lo que
#   Xu baja de 16.5 a 7.1 kg/m³ y la línea de transporte se acorta hasta
#   quedar por debajo de la curva.
# - La fase de inhibición es la advertencia: el sistema aún opera, pero con
#   menos margen, porque la curva ya bajó.
# - La muerte celular no sube X: el tóxico desflocula el lodo y frena la
#   evacuación de sólidos, y X sube por acumulación de sólidos no evacuados
#   (Jenkins et al., Manual on the Causes and Control of Activated Sludge
#   Bulking, Foaming, and other Solids Separation Problems, 3a ed., 2004;
#   Metcalf y Eddy, Wastewater Engineering, 5a ed., 2014).

