# ==========================================================================
# Análisis de químicos - exposición ocupacional a solventes
# ==========================================================================
# Autor: Dr. José Juan Torres Martínez
# Docente de Ciencias Químicas
# Universidad Autónoma de San Luis Potosí (UASLP)
# México
#
# Material académico para estudiantes
# Serie: Biotecnología ambiental / Ingeniería - Análisis de químicos
#
# Descripción: Recorrido de monitoreo por un laboratorio de
# extracciones durante la jornada completa de 8 horas. Entramos al
# inicio del turno y seguimos el trabajo en 4 periodos de 2 horas:
# en cada periodo medimos la concentración de 4 solventes (tolueno,
# xileno, acetona y metanol) en el aire del laboratorio. Con las 4
# mediciones de cada solvente calculamos su promedio ponderado en el
# tiempo (TWA): TWA = suma(concentración x tiempo) / 8 horas. El TWA
# se compara con el valor límite de exposición promedio ponderado en
# tiempo (VLE-PPT) de la NOM-010-STPS-2014.
#
# Referencia normativa: NOM-010-STPS-2014, "Agentes químicos
# contaminantes del ambiente laboral - Reconocimiento, evaluación y
# control" (DOF 24-10-2014), Apéndice I. VLE-PPT (8 h): tolueno
# 20 ppm, xileno 100 ppm, acetona 500 ppm, metanol 200 ppm.
# ==========================================================================


# 1. PREPARACIÓN DE ENTORNO
# ------------------------------------------------------------------------------
if (!require("pacman")) install.packages("pacman")
pacman::p_load(ggplot2, dplyr)

# 2. LO QUE MEDIMOS EN CADA PERIODO DEL RECORRIDO
# ------------------------------------------------------------------------------
# Concentraciones medidas en el aire del laboratorio de extracciones, en
# partes por millón (ppm), en 4 periodos de 2 horas que cubren la
# jornada completa de 8 horas. Caminamos el laboratorio periodo a
# periodo: en el periodo 3, a la mitad de la jornada, es cuando se
# hacen más extracciones y los solventes suben.
mediciones <- data.frame(
  solvente = rep(c("Tolueno", "Xileno", "Acetona", "Metanol"), each = 4),
  periodo = rep(1:4, times = 4),
  horas_periodo = 2,
  concentracion_ppm = c(
    12, 18, 22, 10,       # Tolueno
    60, 85, 95, 70,       # Xileno
    280, 350, 420, 310,   # Acetona
    120, 160, 190, 140    # Metanol
  ),
  stringsAsFactors = FALSE
)

# Límites VLE-PPT de la NOM-010-STPS-2014 (ver encabezado).
limites <- data.frame(
  solvente = c("Tolueno", "Xileno", "Acetona", "Metanol"),
  limite_ppm = c(20, 100, 500, 200),
  stringsAsFactors = FALSE
)

# 3. AL TERMINAR LA JORNADA: TWA DE 8 HORAS Y PORCENTAJE DEL LÍMITE
# ------------------------------------------------------------------------------
# Con los 4 periodos del recorrido completos, calculamos el TWA de cada
# solvente y lo comparamos con su límite: así vemos qué tan cerca quedó
# cada uno del VLE-PPT.
# TWA = suma(Ci x ti) / 8 h. Cada periodo dura 2 h, así que
# TWA = 2 x suma(Ci) / 8.
resumen <- mediciones %>%
  group_by(solvente) %>%
  summarise(
    twa_ppm = sum(concentracion_ppm * horas_periodo) / 8,
    maximo_periodo_ppm = max(concentracion_ppm),
    .groups = "drop"
  ) %>%
  left_join(limites, by = "solvente") %>%
  mutate(
    porcentaje_limite = 100 * twa_ppm / limite_ppm,
    cumple = twa_ppm < limite_ppm
  )

cat("--- SOLVENTES: TWA DE 8 H FRENTE AL VLE-PPT (NOM-010-STPS-2014) ---\n")
print(resumen)
cat(sprintf("\nSolvente más cercano al límite (TWA): %s, %.1f%% del VLE-PPT\n",
            resumen$solvente[which.max(resumen$porcentaje_limite)],
            max(resumen$porcentaje_limite)))

# 4. PRIMERA PARADA DE LOS RESULTADOS: TWA COMO PORCENTAJE DEL LÍMITE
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
      strip.background = element_rect(fill = "#F7F5FC", color = "#1A1A1A", linewidth = 0.6),
      strip.text = element_text(face = "bold", size = base_size - 1, color = "#1A1A1A"),
      legend.title = element_text(face = "bold", size = base_size - 1.5, color = "#1A1A1A"),
      legend.text = element_text(size = base_size - 2, color = "#1A1A1A"),
      plot.background = element_rect(fill = "white", color = NA),
      panel.background = element_rect(fill = "white", color = NA),
      plot.margin = margin(12, 18, 12, 12)
    )
}

# El primer gráfico ordena lo que encontramos en el recorrido: qué
# solvente quedó más cerca de su límite al final de la jornada.
resumen_ord <- resumen %>% arrange(desc(porcentaje_limite))
resumen_ord$solvente <- factor(resumen_ord$solvente, levels = rev(resumen_ord$solvente))

p1 <- ggplot(resumen_ord, aes(x = solvente, y = porcentaje_limite, fill = porcentaje_limite)) +
  geom_col(width = 0.62, color = "#1A1A1A", linewidth = 0.55) +
  geom_text(aes(label = sprintf("%.1f%%", porcentaje_limite)), hjust = -0.2,
            fontface = "bold", size = 3.8, color = "#1A1A1A") +
  geom_hline(yintercept = 100, linetype = "dashed", color = "#9D0208", linewidth = 0.95) +
  annotate("text", x = 0.68, y = 102, label = "Límite NOM-010 (100%)",
           hjust = 0, color = "#9D0208", fontface = "bold", size = 3.3) +
  scale_fill_gradientn(colors = c("#90EE90", "#FFB703", "#FF6B00", "#E63946"),
                       limits = c(0, 100), name = "% del VLE") +
  scale_y_continuous(limits = c(0, 140), expand = expansion(mult = c(0, 0))) +
  labs(
    title = "Exposición a solventes: TWA de 8 h como porcentaje del límite",
    subtitle = "Promedio ponderado en el tiempo frente al VLE-PPT de la NOM-010-STPS-2014",
    x = "Solvente",
    y = "Porcentaje del valor límite (%)"
  ) +
  coord_flip() +
  tema_publicacion()

# 5. SEGUIMOS LA JORNADA PERIODO A PERIODO: CONCENTRACIÓN FRENTE AL LÍMITE
# ------------------------------------------------------------------------------
# El segundo gráfico vuelve a caminar la jornada en sus 4 periodos,
# solvente por solvente, frente a su valor límite.
p2 <- ggplot(mediciones, aes(x = periodo, y = concentracion_ppm, group = solvente)) +
  geom_hline(data = limites, aes(yintercept = limite_ppm),
             linetype = "dashed", color = "#E63946", linewidth = 0.9) +
  geom_line(color = "#5E4396", linewidth = 1.1) +
  geom_point(shape = 21, size = 3.2, fill = "#8E7CC3", color = "#1A1A1A", stroke = 0.8) +
  facet_wrap(~ solvente, scales = "free_y") +
  scale_x_continuous(breaks = 1:4) +
  labs(
    title = "Concentración de solventes por periodo de 2 h y su valor límite",
    subtitle = "Línea punteada roja: VLE-PPT de la NOM-010-STPS-2014",
    x = "Periodo de la jornada (cada uno de 2 horas)",
    y = "Concentración (ppm)"
  ) +
  tema_publicacion()

# 6. MIRAMOS LOS DOS RESÚMENES DEL RECORRIDO
# ------------------------------------------------------------------------------
print(p1)
print(p2)

# 7. EXPORTAR LOS GRÁFICOS ------------------------------------------------
ggsave("quimicos_porcentaje_limite.png", plot = p1, width = 10, height = 6, dpi = 300, bg = "white")
ggsave("quimicos_mediciones.png", plot = p2, width = 10, height = 6, dpi = 300, bg = "white")

# 8. INTERPRETACIÓN ---------------------------------------------------------
# Al terminar la jornada, los dos gráficos cuentan lo que respiramos en
# el laboratorio de extracciones. Gráfica 1 (TWA como porcentaje del límite): eje x, solvente; eje y,
# porcentaje del valor límite (%, adimensional: cociente entre el TWA
# y el límite, por 100). La línea punteada en 100% es el límite de la
# norma. Ningún solvente rebasa su VLE-PPT, pero todos están entre 68%
# y 77.5%: el tolueno y el xileno llegan a 77.5% (TWA de 15.5 ppm frente
# a un límite de 20 ppm, y TWA de 77.5 ppm frente a 100 ppm), el
# metanol a 76.2% (TWA de 152.5 ppm frente a 200 ppm) y la acetona a
# 68% (TWA de 340 ppm frente a 500 ppm). Los 4 solventes están en el
# mismo rango de porcentaje, así que ninguno destaca como el único
# problema: la exposición es generalizada en el laboratorio.
# Gráfica 2 (concentración por periodo): eje x, periodo de la jornada
# (4 periodos de 2 horas); eje y, concentración en ppm; cada panel es
# un solvente con su propia escala. En los 4 solventes el periodo 3
# (la mitad de la jornada, cuando se hacen más extracciones) es el más
# alto: el tolueno llega a 22 ppm (por arriba de su VLE-PPT de 20 ppm
# en ese periodo), el xileno a 95 ppm, la acetona a 420 ppm y el
# metanol a 190 ppm. Que un periodo rebase el límite no significa que
# el TWA lo rebase: el TWA pondera los 4 periodos y el periodo 4 baja
# (tolueno 10 ppm, xileno 70 ppm), pero el pico del periodo 3 marca
# cuándo hay que reforzar la ventilación.

# 9. QUÉ APRENDIMOS ---------------------------------------------------------
# - El TWA no es el promedio simple de las mediciones: es el promedio
#   ponderado por el tiempo de cada periodo. Con 4 periodos iguales de
#   2 h, TWA = 2 x suma(Ci) / 8.
# - La comparación se hace en porcentaje del límite: 340 ppm de acetona
#   es 68% de su límite, mientras que 15.5 ppm de tolueno es 77.5% del
#   suyo. El número grande no es el más grave.
# - Un periodo puede rebasar el VLE-PPT (tolueno 22 ppm en el periodo 3
#   frente a un límite de 20 ppm) y aun así el TWA cumplir: el límite
#   que se evalúa para la jornada es el TWA, pero el pico indica dónde
#   actuar.
# - Cuando los 4 solventes están en el mismo porcentaje del límite, el
#   problema es del área (ventilación general) y no de un solo producto.
# Terminamos el recorrido a la salida del laboratorio: ningún solvente
# rebasó su VLE-PPT en el TWA, pero el pico del periodo 3 marca que la
# ventilación debe reforzarse justo cuando se hacen más extracciones.
