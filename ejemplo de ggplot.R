# ==========================================================================
# Ejemplo de gráfico con ggplot2
# ==========================================================================
# Autor: Dr. José Juan Torres Martínez
# Docente de Ciencias Químicas
# Universidad Autónoma de San Luis Potosí (UASLP)
# México
#
# Material académico para estudiantes
#
# Descripción: Ejemplo básico de creación de gráficos con ggplot2 en R.
# ==========================================================================


# 1. Cargar la librería
# install.packages("ggplot2")

library(ggplot2)

# 2. Crear datos 
datos <- data.frame(
  dia = 1:7,
  altura = c(2, 3.5, 4.2, 6.1, 8.5, 11.2, 15.0)
)

# 3. Construir el gráfico (estilo EVA-01 de publicación)
grafico <- ggplot(data = datos, aes(x = dia, y = altura)) +
  geom_line(color = "#5E4396", linewidth = 1.2) +
  geom_point(shape = 21, size = 3.6, fill = "#8E7CC3", color = "#1A1A1A", stroke = 0.85) +
  scale_x_continuous(breaks = 1:7) +
  scale_y_continuous(limits = c(0, NA), expand = expansion(mult = c(0, 0.12))) +
  labs(
    title = "Curva de crecimiento",
    subtitle = bquote("Seguimiento de altura de una planta (" * italic(n) == .(nrow(datos)) * " días)"),
    x = "Día de observación",
    y = "Altura (cm)"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14, hjust = 0.5, color = "#1A1A1A", margin = margin(b = 4)),
    plot.subtitle = element_text(size = 10.5, hjust = 0.5, color = "#4A4A4A", margin = margin(b = 10)),
    plot.title.position = "plot",
    axis.title = element_text(face = "bold", size = 12, color = "#1A1A1A"),
    axis.text = element_text(size = 10.5, color = "#1A1A1A"),
    axis.line = element_line(color = "#1A1A1A", linewidth = 0.7),
    axis.ticks = element_line(color = "#1A1A1A", linewidth = 0.6),
    panel.grid.major = element_line(color = "gray84", linetype = "dotted", linewidth = 0.45),
    panel.grid.minor = element_blank(),
    plot.background = element_rect(fill = "white", color = NA),
    panel.background = element_rect(fill = "white", color = NA),
    plot.margin = margin(12, 16, 12, 12)
  )

print(grafico)

# 4. EXPORTAR EL GRÁFICO ---------------------------------------------------
ggsave("ejemplo_curva_crecimiento.png", plot = grafico, width = 8, height = 5, dpi = 300, bg = "white")

# 5. INTERPRETACIÓN ---------------------------------------------------------
# El gráfico muestra la altura de una planta durante 7 días de observación.
# Eje x: día de observación (días). Eje y: altura (cm). Cada punto es una
# medición y la línea une las mediciones en orden.
# La altura pasa de 2 cm el día 1 a 15 cm el día 7. El crecimiento se acelera
# con el tiempo: entre el día 1 y el 2 la planta crece 1.5 cm, y entre el día
# 6 y el 7 crece 3.8 cm. La curva es creciente en todo el periodo, sin
# mesetas ni caídas.

# 6. QUÉ APRENDIMOS ---------------------------------------------------------
# - Con ggplot2, un gráfico de líneas con puntos se construye con geom_line()
#   y geom_point() sobre los mismos datos y la misma estética (x, y).
# - labs() pone el título, el subtítulo y los nombres de los ejes, siempre
#   con sus unidades (aquí, la altura en cm).
# - theme_minimal() da un fondo limpio para leer la curva sin distracciones.
