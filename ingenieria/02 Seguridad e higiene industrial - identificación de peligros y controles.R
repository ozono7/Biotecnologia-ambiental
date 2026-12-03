# ==========================================================================
# Seguridad e higiene industrial - identificación de peligros y controles
# ==========================================================================
# Autor: Dr. José Juan Torres Martínez
# Docente de Ciencias Químicas
# Universidad Autónoma de San Luis Potosí (UASLP)
# México
#
# Material académico para estudiantes
# Serie: Biotecnología ambiental / Ingeniería - Seguridad e higiene industrial
#
# Descripción: Recorrido de inspección por un laboratorio de
# biotecnología ambiental y su planta piloto. Entramos por el
# laboratorio de análisis y de extracciones, seguimos al almacén de
# reactivos, pasamos por la planta de tratamiento y la planta piloto y
# cerramos en el área de microscopía. En cada parada anotamos el
# peligro que encontramos, decimos de qué tipo es y le asignamos una
# medida de control según la jerarquía de controles (eliminación,
# sustitución, controles de ingeniería, controles administrativos y
# equipo de protección personal). Al final contamos cuántos peligros
# hay de cada tipo y cuántos controles de cada nivel. La jerarquía
# manda: primero se elimina o se sustituye el peligro, y el equipo de
# protección personal es el último recurso.
#
# Referencia: jerarquía de controles de la NOM-030-STPS-2009 (servicios
# preventivos de seguridad y salud en el trabajo) y del sistema de
# gestión ISO 45001. Ruido: NOM-011-STPS-2006, nivel de exposición a
# ruido máximo de 90 dB(A) en jornada de 8 horas.
# ==========================================================================


# 1. PREPARACIÓN DE ENTORNO
# ------------------------------------------------------------------------------
if (!require("pacman")) install.packages("pacman")
pacman::p_load(ggplot2, dplyr)

# 2. LO QUE VAMOS ANOTANDO EN CADA PARADA DEL RECORRIDO
# ------------------------------------------------------------------------------
# Cada fila es un peligro encontrado en el recorrido, con su tipo y la
# medida de control que le toca. Empezamos en el laboratorio: la campana
# sin extracción, los solventes sin etiquetar, la falta de lavaojos, el
# hipoclorito sin equipo de protección, los derrames sin kit y la
# limpieza con thinner. Seguimos al almacén de reactivos, donde la luz
# es deficiente; en la planta de tratamiento escuchamos el compresor y
# vemos los lodos en contenedor abierto y el cableado junto a la toma
# de agua; en la planta piloto, el agitador sin guarda; y cerramos con
# la postura en microscopía y la carga de garrafones. La columna control
# indica el nivel de la jerarquía de controles que se aplica.
hallazgos <- data.frame(
  hallazgo = c(
    "Campana sin extracción localizada en uso",
    "Solventes sin etiquetar con pictogramas GHS",
    "Sin lavaojos en el área de manejo de ácidos",
    "Ruido de compresor: 88 dB(A) en jornada de 8 h",
    "Iluminación deficiente en almacén de reactivos",
    "Lodos con patógenos en contenedor abierto",
    "Postura forzada en microscopía prolongada",
    "Carga manual de garrafones de 20 L",
    "Agitador de reactor sin guarda de protección",
    "Cableado expuesto junto a toma de agua",
    "Sin equipo de protección para manejo de hipoclorito",
    "Derrames pequeños sin kit de contención",
    "Limpieza de vidriería con thinner"
  ),
  tipo = c(
    "Químico", "Químico", "Químico", "Físico", "Físico", "Biológico",
    "Ergonómico", "Ergonómico", "Mecánico", "Eléctrico", "Químico",
    "Químico", "Químico"
  ),
  control = c(
    "Ingeniería", "Administrativo", "Ingeniería", "Ingeniería",
    "Ingeniería", "Ingeniería", "Administrativo", "Administrativo",
    "Ingeniería", "Eliminación", "EPP", "Administrativo", "Sustitución"
  ),
  medida = c(
    "Instalar extracción localizada en la campana",
    "Etiquetar todos los solventes según NOM-018-STPS-2015",
    "Instalar lavaojos a menos de 10 s del área de ácidos",
    "Encerrar el compresor; el límite NOM-011 es 90 dB(A) en 8 h",
    "Aumentar luminarias en el almacén",
    "Contenedor cerrado con tapa para lodos",
    "Pausas y ajuste de altura de la silla y el microscopio",
    "Carrito de transporte para garrafones",
    "Colocar guarda fija en el agitador",
    "Reubicar el cableado lejos de la toma de agua",
    "Guantes y gafas para manejo de hipoclorito",
    "Kit de contención en cada área de trabajo",
    "Sustituir el thinner por detergente acuoso"
  ),
  stringsAsFactors = FALSE
)

# 3. AL TERMINAR EL RECORRIDO CONTAMOS LOS HALLAZGOS
# ------------------------------------------------------------------------------
# Con el recorrido terminado, contamos lo anotado: cuántos peligros de
# cada tipo encontramos y cuántos controles de cada nivel de la jerarquía.
conteo_tipo <- hallazgos %>%
  count(tipo, name = "n") %>%
  arrange(desc(n))

orden_controles <- c("Eliminación", "Sustitución", "Ingeniería",
                     "Administrativo", "EPP")
conteo_control <- hallazgos %>%
  count(control, name = "n") %>%
  mutate(control = factor(control, levels = orden_controles)) %>%
  arrange(control)

# Controles altos de la jerarquía: eliminación, sustitución e ingeniería.
n_altos <- sum(hallazgos$control %in% c("Eliminación", "Sustitución", "Ingeniería"))
pct_altos <- 100 * n_altos / nrow(hallazgos)

cat("--- HALLAZGOS POR TIPO DE PELIGRO ---\n")
print(conteo_tipo)
cat("\n--- HALLAZGOS POR NIVEL DE CONTROL ---\n")
print(conteo_control)
cat(sprintf("\nTotal de hallazgos: %d\n", nrow(hallazgos)))
cat(sprintf("Controles altos de la jerarquía (eliminación, sustitución, ingeniería): %d de %d (%.1f%%)\n",
            n_altos, nrow(hallazgos), pct_altos))

# 4. PRIMERA PARADA DE LOS RESULTADOS: HALLAZGOS POR TIPO DE PELIGRO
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
      plot.margin = margin(12, 18, 12, 12)
    )
}

# El primer gráfico resume dónde estuvo el problema durante el recorrido:
# qué tipo de peligro apareció más veces.
p1 <- ggplot(conteo_tipo, aes(x = reorder(tipo, n), y = n, fill = tipo)) +
  geom_col(width = 0.62, color = "#1A1A1A", linewidth = 0.55, show.legend = FALSE) +
  geom_text(aes(label = n), hjust = -0.35, fontface = "bold", size = 3.8, color = "#1A1A1A") +
  scale_fill_manual(values = c("Químico" = "#8E7CC3", "Físico" = "#FF6B00",
                               "Ergonómico" = "#FFB703", "Biológico" = "#90EE90",
                               "Mecánico" = "#5E4396", "Eléctrico" = "#E63946")) +
  scale_y_continuous(limits = c(0, max(conteo_tipo$n) + 1), expand = expansion(mult = c(0, 0))) +
  labs(
    title = "Peligros encontrados en la inspección, por tipo",
    subtitle = bquote("Recorrido de seguridad e higiene industrial (" * italic(n) == .(nrow(hallazgos)) * " hallazgos)"),
    x = "Tipo de peligro",
    y = "Número de hallazgos (conteo)"
  ) +
  coord_flip() +
  tema_publicacion()

# 5. SEGUIMOS: HALLAZGOS POR NIVEL DE LA JERARQUÍA DE CONTROLES
# ------------------------------------------------------------------------------
# El segundo gráfico dice cómo se controla cada peligro encontrado: de
# los niveles más eficaces de la jerarquía a los menos eficaces.
p2 <- ggplot(conteo_control, aes(x = control, y = n, fill = control)) +
  geom_col(width = 0.62, color = "#1A1A1A", linewidth = 0.55, show.legend = FALSE) +
  geom_text(aes(label = n), vjust = -0.45, fontface = "bold", size = 3.8, color = "#1A1A1A") +
  scale_fill_manual(values = c("Eliminación" = "#90EE90", "Sustitución" = "#8E7CC3",
                               "Ingeniería" = "#5E4396", "Administrativo" = "#FFB703",
                               "EPP" = "#E63946")) +
  scale_y_continuous(limits = c(0, max(conteo_control$n) + 1.2), expand = expansion(mult = c(0, 0))) +
  labs(
    title = "Medidas de control por nivel de la jerarquía (de más a menos eficaz)",
    subtitle = sprintf("Controles altos (eliminación, sustitución e ingeniería): %d de %d (%.1f%%)",
                       n_altos, nrow(hallazgos), pct_altos),
    x = "Nivel de la jerarquía de controles",
    y = "Número de hallazgos (conteo)"
  ) +
  tema_publicacion()

# 6. MIRAMOS LOS DOS RESÚMENES DEL RECORRIDO
# ------------------------------------------------------------------------------
print(p1)
print(p2)

# 7. EXPORTAR LOS GRÁFICOS ------------------------------------------------
ggsave("seguridad_tipo_peligro.png", plot = p1, width = 10, height = 6, dpi = 300, bg = "white")
ggsave("seguridad_jerarquia_controles.png", plot = p2, width = 10, height = 6, dpi = 300, bg = "white")

# 8. INTERPRETACIÓN ---------------------------------------------------------
# Al terminar el recorrido, los dos gráficos cuentan lo que encontramos.
# Gráfica 1 (por tipo): eje x, tipo de peligro; eje y, número de
# hallazgos (conteo, adimensional). La inspección encontró 13 peligros:
# 6 químicos, 2 físicos, 2 ergonómicos, 1 biológico, 1 mecánico y
# 1 eléctrico. El tipo químico domina (6 de 13, casi la mitad), lo
# esperado en un laboratorio que maneja ácidos, solventes e
# hipoclorito. El hallazgo físico del ruido es un caso medido: el
# compresor marca 88 dB(A) en jornada de 8 horas, por debajo del límite
# de 90 dB(A) de la NOM-011-STPS-2006, con un margen de solo 2 dB(A);
# aun cumpliendo el límite, se propone encerrarlo porque el margen es
# pequeño y el ruido depende de la carga de trabajo del día.
# Gráfica 2 (por control): eje x, nivel de la jerarquía de controles,
# ordenado de más eficaz (eliminación) a menos eficaz (EPP); eje y,
# número de hallazgos (conteo, adimensional). Los controles se reparten
# así: 1 eliminación (reubicar el cableado expuesto), 1 sustitución
# (detergente acuoso en lugar de thinner), 6 de ingeniería (extracción
# en campana, lavaojos, encerramiento del compresor, luminarias,
# contenedor cerrado para lodos, guarda del agitador), 4 administrativos
# (etiquetado, pausas, carrito, kit de contención) y 1 de EPP (guantes y
# gafas para hipoclorito). Los controles altos de la jerarquía
# (eliminación, sustitución e ingeniería) suman 8 de 13, es decir 61.5%:
# la mayoría de los peligros se controla en la fuente, no en la persona.

# 9. QUÉ APRENDIMOS ---------------------------------------------------------
# - La inspección se registra peligro por peligro, con su tipo y su
#   control: sin la tabla no hay conteo y sin conteo no se sabe dónde
#   está el problema (aquí, lo químico).
# - La jerarquía de controles tiene orden: eliminar y sustituir van
#   antes que la ingeniería, y el equipo de protección personal es el
#   último recurso, no el primero.
# - Cumplir un límite no siempre basta: el ruido de 88 dB(A) está por
#   debajo de los 90 dB(A) de la norma, pero el margen de 2 dB(A) es
#   pequeño y se controla de todos modos.
# - Un solo hallazgo puede cambiar de nivel: el thinner se controlaba
#   con EPP y se resolvió mejor sustituyéndolo por detergente acuoso.
# Terminamos el recorrido con la lista de 13 hallazgos y su control
# asignado: la mayoría se controla en la fuente, no en la persona.
