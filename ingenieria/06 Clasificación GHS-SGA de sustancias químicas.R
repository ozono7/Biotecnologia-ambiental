# ==========================================================================
# Clasificación GHS-SGA de sustancias químicas
# ==========================================================================
# Autor: Dr. José Juan Torres Martínez
# Docente de Ciencias Químicas
# Universidad Autónoma de San Luis Potosí (UASLP)
# México
#
# Material académico para estudiantes
# Serie: Biotecnología ambiental / Ingeniería - Clasificación GHS/SGA
#
# Descripción: Recorrido por el almacén de reactivos y las mesas del
# laboratorio, frasco por frasco. Tomamos 8 sustancias de uso común en
# el laboratorio y leemos su etiqueta y su hoja de datos de seguridad
# (sección 2), según el Sistema Globalmente Armonizado de
# Clasificación y Etiquetado de Productos Químicos (SGA/GHS). Para
# cada sustancia registramos sus pictogramas, sus frases de peligro
# (frases H) y su palabra de advertencia. El conteo de pictogramas y
# de frases H sale de la tabla: así se ve qué peligros se repiten en
# el laboratorio y qué sustancias acumulan más advertencias.
#
# Referencia: Sistema Globalmente Armonizado de Clasificación y
# Etiquetado de Productos Químicos (SGA/GHS), Naciones Unidas, y su
# adopción en México en la NOM-018-STPS-2015 (sistema armonizado para
# la identificación y comunicación de peligros y riesgos por sustancias
# químicas peligrosas en los centros de trabajo). Las clasificaciones
# de cada sustancia corresponden a las de su hoja de datos de
# seguridad (sección 2).
# ==========================================================================


# 1. PREPARACIÓN DE ENTORNO
# ------------------------------------------------------------------------------
if (!require("pacman")) install.packages("pacman")
pacman::p_load(ggplot2, dplyr)

# 2. LO QUE LEEMOS EN CADA FRASCO DEL RECORRIDO
# ------------------------------------------------------------------------------
# Empezamos por el estante de solventes: metanol, acetona, tolueno y
# etanol. Seguimos a los corrosivos: ácido sulfúrico concentrado,
# hidróxido de sodio e hipoclorito de sodio. Y cerramos con el
# formaldehído. Pictogramas y frases H separados por "; ". La palabra
# de advertencia es "Peligro" para las 8 sustancias: todas tienen al
# menos un peligro de categoría 1 o 2.
sustancias <- data.frame(
  sustancia = c(
    "Metanol",
    "Acetona",
    "Tolueno",
    "Ácido sulfúrico concentrado",
    "Hidróxido de sodio",
    "Hipoclorito de sodio (solución)",
    "Formaldehído (solución 37%)",
    "Etanol"
  ),
  pictogramas = c(
    "Llama; Calavera; Peligro para la salud",
    "Llama; Signo de exclamación",
    "Llama; Peligro para la salud; Signo de exclamación",
    "Corrosión",
    "Corrosión",
    "Corrosión; Medio ambiente",
    "Calavera; Corrosión; Peligro para la salud",
    "Llama; Signo de exclamación"
  ),
  frases_h = c(
    "H225; H301; H311; H331; H370",
    "H225; H319; H336",
    "H225; H304; H315; H336; H361d; H373",
    "H290; H314",
    "H290; H314",
    "H314; H400",
    "H301; H311; H314; H317; H331; H341; H350",
    "H225; H319"
  ),
  palabra_advertencia = rep("Peligro", 8),
  stringsAsFactors = FALSE
)

# Significado de las frases H usadas (para leer la tabla):
# H225 líquido y vapores muy inflamables; H290 puede ser corrosivo para
# los metales; H301 tóxico en caso de ingestión; H304 puede ser mortal
# en caso de ingestión y penetración en las vías respiratorias; H311
# tóxico en contacto con la piel; H314 provoca quemaduras graves en la
# piel y lesiones oculares graves; H315 provoca irritación cutánea;
# H317 puede provocar una reacción alérgica en la piel; H319 provoca
# irritación ocular grave; H331 tóxico en caso de inhalación; H336
# puede provocar somnolencia o vértigo; H341 se sospecha que provoca
# defectos genéticos; H350 puede provocar cáncer; H361d se sospecha
# que daña al feto; H370 provoca daños en los órganos; H373 puede
# provocar daños en los órganos tras exposiciones prolongadas o
# repetidas; H400 muy tóxico para los organismos acuáticos.

# 3. AL TERMINAR EL RECORRIDO CONTAMOS LO LEÍDO
# ------------------------------------------------------------------------------
# Con los 8 frascos revisados, contamos lo que trae cada etiqueta:
# número de pictogramas y de frases H por sustancia, y cuántas
# sustancias llevan cada pictograma. Los conteos salen de la tabla,
# no se escriben a mano.
# Número de pictogramas y de frases H por sustancia, contados desde las
# columnas de texto.
sustancias <- sustancias %>%
  mutate(
    n_pictogramas = lengths(strsplit(pictogramas, "; ")),
    n_frases_h = lengths(strsplit(frases_h, "; "))
  )

# Conteo de sustancias por pictograma.
conteo_pictogramas <- as.data.frame(
  table(unlist(strsplit(sustancias$pictogramas, "; "))),
  stringsAsFactors = FALSE
)
names(conteo_pictogramas) <- c("pictograma", "n")
conteo_pictogramas <- conteo_pictogramas %>% arrange(desc(n))

cat("--- SUSTANCIAS CLASIFICADAS ---\n")
print(sustancias[, c("sustancia", "n_pictogramas", "n_frases_h", "palabra_advertencia")])
cat("\n--- SUSTANCIAS POR PICTOGRAMA ---\n")
print(conteo_pictogramas)
cat(sprintf("\nTotal de pictogramas en las 8 sustancias: %d\n",
            sum(sustancias$n_pictogramas)))
cat(sprintf("Total de frases H en las 8 sustancias: %d (promedio de %.1f por sustancia)\n",
            sum(sustancias$n_frases_h), mean(sustancias$n_frases_h)))

# 4. PRIMERA PARADA DE LOS RESULTADOS: SUSTANCIAS POR PICTOGRAMA GHS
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
      legend.title = element_text(face = "bold", size = base_size - 1.5, color = "#1A1A1A"),
      legend.text = element_text(size = base_size - 2, color = "#1A1A1A"),
      plot.background = element_rect(fill = "white", color = NA),
      panel.background = element_rect(fill = "white", color = NA),
      plot.margin = margin(12, 18, 12, 12)
    )
}

# El primer gráfico resume el estante completo: qué pictogramas
# aparecen en las etiquetas que leímos y en cuántas sustancias.
p1 <- ggplot(conteo_pictogramas, aes(x = reorder(pictograma, n), y = n, fill = pictograma)) +
  geom_col(width = 0.62, color = "#1A1A1A", linewidth = 0.55, show.legend = FALSE) +
  geom_text(aes(label = n), hjust = -0.35, fontface = "bold", size = 3.8, color = "#1A1A1A") +
  scale_fill_manual(values = c("Llama" = "#E63946", "Corrosión" = "#FF6B00",
                               "Peligro para la salud" = "#8E7CC3",
                               "Signo de exclamación" = "#FFB703",
                               "Calavera" = "#5E4396", "Medio ambiente" = "#90EE90")) +
  scale_y_continuous(limits = c(0, max(conteo_pictogramas$n) + 1), expand = expansion(mult = c(0, 0))) +
  labs(
    title = "Pictogramas GHS presentes en las sustancias del laboratorio",
    subtitle = bquote("Conteo según hojas de datos de seguridad (" * italic(n) == .(nrow(sustancias)) * " sustancias, NOM-018-STPS-2015)"),
    x = "Pictograma GHS",
    y = "Número de sustancias que lo llevan (conteo)"
  ) +
  coord_flip() +
  tema_publicacion()

# 5. SEGUIMOS FRASCO POR FRASCO: FRASES H POR SUSTANCIA
# ------------------------------------------------------------------------------
# El segundo gráfico vuelve a pasar por los 8 frascos y cuenta cuántas
# frases de peligro trae cada uno.
sust_ord <- sustancias %>% arrange(desc(n_frases_h))
sust_ord$sustancia <- factor(sust_ord$sustancia, levels = rev(sust_ord$sustancia))

p2 <- ggplot(sust_ord, aes(x = sustancia, y = n_frases_h, fill = n_frases_h)) +
  geom_col(width = 0.62, color = "#1A1A1A", linewidth = 0.55) +
  geom_text(aes(label = n_frases_h), hjust = -0.35, fontface = "bold", size = 3.8, color = "#1A1A1A") +
  scale_fill_gradientn(colors = c("#FFB703", "#FF6B00", "#E63946", "#9D0208"), name = "Frases H") +
  scale_y_continuous(limits = c(0, max(sust_ord$n_frases_h) + 1.2), expand = expansion(mult = c(0, 0))) +
  labs(
    title = "Frases de peligro (H) por sustancia",
    subtitle = "Cada frase H es un peligro distinto reconocido en la hoja de datos de seguridad",
    x = "Sustancia",
    y = "Número de frases H (conteo)"
  ) +
  coord_flip() +
  tema_publicacion()

# 6. MIRAMOS LOS DOS RESÚMENES DEL RECORRIDO
# ------------------------------------------------------------------------------
print(p1)
print(p2)

# 7. EXPORTAR LOS GRÁFICOS ------------------------------------------------
ggsave("ghs_pictogramas.png", plot = p1, width = 10, height = 6, dpi = 300, bg = "white")
ggsave("ghs_frases_h.png", plot = p2, width = 10, height = 6, dpi = 300, bg = "white")

# 8. INTERPRETACIÓN ---------------------------------------------------------
# Al terminar el recorrido por el estante, los dos gráficos cuentan lo
# que dicen las etiquetas. Gráfica 1 (por pictograma): eje x, pictograma GHS; eje y, número de
# sustancias que lo llevan (conteo, adimensional; una sustancia puede
# llevar varios pictogramas, por eso la suma es mayor que 8). En total
# hay 17 pictogramas repartidos en las 8 sustancias. Los más frecuentes
# son la llama y la corrosión, con 4 sustancias cada uno: la llama en
# metanol, acetona, tolueno y etanol (los 4 solventes inflamables) y la
# corrosión en ácido sulfúrico, hidróxido de sodio, hipoclorito de sodio
# y formaldehído. El pictograma de peligro para la salud aparece en 3
# (metanol, tolueno y formaldehído), el signo de exclamación en 3
# (acetona, tolueno y etanol) y la calavera en 2 (metanol y
# formaldehído). El pictograma de medio ambiente aparece solo en 1
# (hipoclorito de sodio, H400).
# Gráfica 2 (frases H por sustancia): eje x, sustancia; eje y, número
# de frases H (conteo, adimensional). Las 8 sustancias suman 29 frases
# H, con un promedio de 3.6 por sustancia. El formaldehído acumula 7
# frases H (H301, H311, H314, H317, H331, H341 y H350): es la sustancia
# con más peligros distintos, incluyendo toxicidad aguda, corrosión,
# sensibilización, mutagenicidad y carcinogenicidad. Le siguen el
# tolueno con 6 y el metanol con 5. El ácido sulfúrico, el hidróxido de
# sodio, el hipoclorito y el etanol tienen 2 cada uno, y la acetona 3.
# Las 8 sustancias llevan la palabra de advertencia "Peligro": ninguna
# queda en "Atención", porque todas tienen al menos un peligro de
# categoría 1 o 2.

# 9. QUÉ APRENDIMOS ---------------------------------------------------------
# - El pictograma se lee de un vistazo, pero la frase H dice el peligro
#   exacto: H314 (quemaduras graves) no es lo mismo que H315
#   (irritación cutánea), aunque ambas hablen de la piel.
# - Una sustancia puede llevar varios pictogramas: el metanol lleva 3
#   (llama, calavera y peligro para la salud) porque es inflamable,
#   tóxico y daña órganos.
# - Contar pictogramas y frases H muestra el perfil del laboratorio:
#   aquí dominan la inflamabilidad y la corrosión, y el formaldehído
#   es la sustancia con más peligros acumulados.
# - La clasificación GHS se toma de la hoja de datos de seguridad de
#   cada sustancia, no de memoria: la etiqueta del frasco debe
#   coincidir con la sección 2 de su hoja.
# Terminamos el recorrido dejando los 8 frascos en su lugar, con su
# etiqueta a la vista: dominan la inflamabilidad y la corrosión, y el
# formaldehído es la sustancia con más peligros acumulados.
