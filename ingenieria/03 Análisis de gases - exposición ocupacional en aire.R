# ==========================================================================
# Análisis de gases - exposición ocupacional en aire
# ==========================================================================
# Autor: Dr. José Juan Torres Martínez
# Docente de Ciencias Químicas
# Universidad Autónoma de San Luis Potosí (UASLP)
# México
#
# Material académico para estudiantes
# Serie: Biotecnología ambiental / Ingeniería - Análisis de gases
#
# Descripción: Recorrido de monitoreo por una planta de tratamiento
# de aguas residuales, con detector multigás en mano. Entramos por el
# área de cloración, seguimos a la zona de lodos, pasamos por la sala
# de máquinas y cerramos en las áreas de trabajo. En cada parada
# medimos la concentración de 5 gases, y repetimos el recorrido en 3
# momentos de la jornada: mañana (inicio del turno), mediodía y tarde
# (fin del turno). El promedio de cada gas se compara con el valor
# límite de exposición (VLE) de la NOM-010-STPS-2014. El porcentaje
# del límite se calcula a partir de las mediciones: si llega a 100%,
# la exposición está en el límite y hay que actuar.
#
# Referencia normativa: NOM-010-STPS-2014, "Agentes químicos
# contaminantes del ambiente laboral - Reconocimiento, evaluación y
# control" (DOF 24-10-2014), Apéndice I. VLE-PPT (promedio ponderado
# en tiempo, 8 h): amoniaco 25 ppm, sulfuro de hidrógeno 1 ppm,
# monóxido de carbono 25 ppm, dióxido de carbono 5000 ppm. VLE-CT
# (corto tiempo, 15 min): cloro 0.5 ppm. El cloro no tiene VLE-PPT en
# la norma, por eso sus mediciones son máximos de 15 minutos y se
# comparan con el VLE-CT.
# ==========================================================================


# 1. PREPARACIÓN DE ENTORNO
# ------------------------------------------------------------------------------
if (!require("pacman")) install.packages("pacman")
pacman::p_load(ggplot2, dplyr)

# 2. LO QUE MEDIMOS EN CADA PARADA DEL RECORRIDO
# ------------------------------------------------------------------------------
# Concentraciones medidas con detector multigás en la planta de
# tratamiento, en partes por millón (ppm). En el área de cloración
# medimos el cloro; en la zona de lodos, el amoniaco y el sulfuro de
# hidrógeno; en la sala de máquinas, el monóxido de carbono; y en las
# áreas de trabajo, el dióxido de carbono. Tres momentos de la jornada:
# mañana (inicio del turno), mediodía y tarde (fin del turno).
mediciones <- data.frame(
  gas = rep(c("Amoniaco (NH3)", "Cloro (Cl2)", "Sulfuro de hidrógeno (H2S)",
              "Monóxido de carbono (CO)", "Dióxido de carbono (CO2)"), each = 3),
  momento = rep(c("Mañana", "Mediodía", "Tarde"), times = 5),
  concentracion_ppm = c(
    15, 18, 21,          # NH3
    0.2, 0.3, 0.4,       # Cl2 (máximos de 15 min)
    0.6, 0.8, 1.0,       # H2S
    18, 21, 24,          # CO
    2800, 3200, 3600     # CO2
  ),
  stringsAsFactors = FALSE
)

# Límites de la NOM-010-STPS-2014 (ver encabezado). Para el cloro, el
# límite es el VLE-CT porque la norma no le fija VLE-PPT.
limites <- data.frame(
  gas = c("Amoniaco (NH3)", "Cloro (Cl2)", "Sulfuro de hidrógeno (H2S)",
          "Monóxido de carbono (CO)", "Dióxido de carbono (CO2)"),
  limite_ppm = c(25, 0.5, 1, 25, 5000),
  tipo_limite = c("VLE-PPT", "VLE-CT", "VLE-PPT", "VLE-PPT", "VLE-PPT"),
  stringsAsFactors = FALSE
)

# 3. AL TERMINAR EL RECORRIDO: PROMEDIO DE LA JORNADA Y PORCENTAJE DEL LÍMITE
# ------------------------------------------------------------------------------
# Con las tres pasadas del recorrido completas, promediamos lo medido
# en cada parada y lo comparamos con su límite: así vemos qué tan cerca
# quedó cada gas del VLE.
resumen <- mediciones %>%
  group_by(gas) %>%
  summarise(
    promedio_ppm = mean(concentracion_ppm),
    maximo_ppm = max(concentracion_ppm),
    .groups = "drop"
  ) %>%
  left_join(limites, by = "gas") %>%
  mutate(
    porcentaje_limite = 100 * promedio_ppm / limite_ppm,
    porcentaje_maximo = 100 * maximo_ppm / limite_ppm,
    cumple = promedio_ppm < limite_ppm
  )

cat("--- GASES: PROMEDIO DE LA JORNADA FRENTE AL VLE (NOM-010-STPS-2014) ---\n")
print(resumen)
cat(sprintf("\nGas más cercano al límite (promedio): %s, %.0f%% del VLE\n",
            resumen$gas[which.max(resumen$porcentaje_limite)],
            max(resumen$porcentaje_limite)))

# 4. PRIMERA PARADA DE LOS RESULTADOS: PORCENTAJE DEL LÍMITE POR GAS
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
      strip.text = element_text(face = "bold", size = base_size - 1.5, color = "#1A1A1A"),
      legend.title = element_text(face = "bold", size = base_size - 1.5, color = "#1A1A1A"),
      legend.text = element_text(size = base_size - 2, color = "#1A1A1A"),
      plot.background = element_rect(fill = "white", color = NA),
      panel.background = element_rect(fill = "white", color = NA),
      plot.margin = margin(12, 18, 12, 12)
    )
}

# El primer gráfico ordena lo que encontramos en el recorrido: qué gas
# quedó más cerca de su límite al final de la jornada.
resumen_ord <- resumen %>% arrange(desc(porcentaje_limite))
resumen_ord$gas <- factor(resumen_ord$gas, levels = rev(resumen_ord$gas))

p1 <- ggplot(resumen_ord, aes(x = gas, y = porcentaje_limite, fill = porcentaje_limite)) +
  geom_col(width = 0.62, color = "#1A1A1A", linewidth = 0.55) +
  geom_text(aes(label = sprintf("%.0f%%", porcentaje_limite)), hjust = -0.25,
            fontface = "bold", size = 3.8, color = "#1A1A1A") +
  geom_hline(yintercept = 100, linetype = "dashed", color = "#9D0208", linewidth = 0.95) +
  annotate("text", x = 0.7, y = 102, label = "Límite NOM-010 (100%)",
           hjust = 0, color = "#9D0208", fontface = "bold", size = 3.3) +
  scale_fill_gradientn(colors = c("#90EE90", "#FFB703", "#FF6B00", "#E63946"),
                       limits = c(0, 100), name = "% del VLE") +
  scale_y_continuous(limits = c(0, 140), expand = expansion(mult = c(0, 0))) +
  labs(
    title = "Exposición a gases: porcentaje del valor límite alcanzado",
    subtitle = "Promedio de la jornada frente al VLE de la NOM-010-STPS-2014",
    x = "Gas",
    y = "Porcentaje del valor límite (%)"
  ) +
  coord_flip() +
  tema_publicacion()

# 5. SEGUIMOS EL RECORRIDO HORA A HORA: MEDICIONES DURANTE LA JORNADA
# ------------------------------------------------------------------------------
# El segundo gráfico vuelve a caminar el recorrido en sus tres momentos:
# mañana, mediodía y tarde, gas por gas, frente a su valor límite.
mediciones$momento <- factor(mediciones$momento,
                             levels = c("Mañana", "Mediodía", "Tarde"))

p2 <- ggplot(mediciones, aes(x = momento, y = concentracion_ppm, group = gas)) +
  geom_hline(data = limites, aes(yintercept = limite_ppm),
             linetype = "dashed", color = "#E63946", linewidth = 0.9) +
  geom_line(color = "#5E4396", linewidth = 1.1) +
  geom_point(shape = 21, size = 3.2, fill = "#8E7CC3", color = "#1A1A1A", stroke = 0.8) +
  facet_wrap(~ gas, scales = "free_y") +
  labs(
    title = "Concentración de gases durante la jornada y su valor límite",
    subtitle = "Línea punteada roja: VLE de la NOM-010-STPS-2014 (para el cloro, VLE-CT)",
    x = "Momento de la jornada",
    y = "Concentración (ppm)"
  ) +
  tema_publicacion()

# 6. MIRAMOS LOS DOS RESÚMENES DEL RECORRIDO
# ------------------------------------------------------------------------------
print(p1)
print(p2)

# 7. EXPORTAR LOS GRÁFICOS ------------------------------------------------
ggsave("gases_porcentaje_limite.png", plot = p1, width = 10, height = 6, dpi = 300, bg = "white")
ggsave("gases_mediciones.png", plot = p2, width = 10, height = 6, dpi = 300, bg = "white")

# 8. INTERPRETACIÓN ---------------------------------------------------------
# Al terminar el recorrido, los dos gráficos cuentan lo que respiramos
# en la planta durante la jornada. Gráfica 1 (porcentaje del límite): eje x, gas; eje y, porcentaje del
# valor límite (%, adimensional: es el cociente entre la concentración
# medida y el límite, multiplicado por 100). La línea punteada en 100%
# es el límite de la norma. Ningún gas rebasa el límite en promedio,
# pero dos están cerca: el monóxido de carbono llega a 84% del VLE-PPT
# (promedio de 21 ppm frente a un límite de 25 ppm) y el sulfuro de
# hidrógeno a 80% (promedio de 0.8 ppm frente a 1 ppm). El amoniaco
# llega a 72% (18 de 25 ppm), el dióxido de carbono a 64% (3200 de
# 5000 ppm) y el cloro a 60% del VLE-CT (promedio de los máximos de
# 15 minutos de 0.3 ppm frente a 0.5 ppm).
# Gráfica 2 (mediciones por momento): eje x, momento de la jornada;
# eje y, concentración en ppm; cada panel es un gas con su propia
# escala. En los 5 gases la concentración sube de la mañana a la tarde:
# el CO pasa de 18 a 24 ppm, el H2S de 0.6 a 1.0 ppm y el NH3 de 15 a
# 21 ppm. El máximo registrado de H2S en la tarde (1.0 ppm) es igual
# al VLE-PPT, y el máximo de CO (24 ppm) es 96% del límite: aunque los
# promedios cumplen, los picos de la tarde tocan el límite. La
# tendencia creciente durante el turno indica que la ventilación no
# alcanza a renovar el aire conforme avanza la jornada.

# 9. QUÉ APRENDIMOS ---------------------------------------------------------
# - La comparación se hace en porcentaje del límite, no en ppm: 0.8 ppm
#   de H2S es más grave que 3200 ppm de CO2, porque sus límites son
#   1 ppm y 5000 ppm.
# - El promedio de la jornada no basta: el H2S promedia 80% del límite
#   pero su medición de la tarde llega a 100%. Hay que mirar también el
#   máximo.
# - El cloro no tiene VLE-PPT en la NOM-010-STPS-2014: sus mediciones
#   son máximos de 15 minutos y se comparan con el VLE-CT de 0.5 ppm.
#   Cada gas se compara con el tipo de límite que le corresponde.
# - Una tendencia que sube durante el turno es una señal de ventilación
#   insuficiente, aunque ningún valor rebase el límite ese día.
# Terminamos el recorrido en la salida de la planta con el detector en
# la mano: ningún gas rebasó su límite en promedio, pero el monóxido
# de carbono y el sulfuro de hidrógeno piden vigilar la ventilación
# antes del siguiente turno.
