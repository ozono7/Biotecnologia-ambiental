# ==========================================================================
# Torre biológica vs. RBC
# ==========================================================================
# Autor: Dr. José Juan Torres Martínez
# Docente de Ciencias Químicas
# Universidad Autónoma de San Luis Potosí (UASLP)
# México
#
# Material académico para estudiantes
#
# Descripción: Comparación geométrica de dos alternativas de biopelícula aerobia (torre biológica y contactor biológico rotativo) para el tratamiento de aguas residuales.
# ==========================================================================


# 1. Torre Biológica (Filtro de percolación de alta tasa): Utilizando módulos 
# de plástico corrugado con un área superficial específica (a) de 200 m²/m³ 
# y una profundidad de 10 m. La carga superficial (Surface Loading, S.L.) 
# de diseño es de 4 kg DBO_L / 1,000 m²-d.

# 2. Contactor Biológico Rotatorio (RBC): Un sistema de múltiples etapas. 
# La carga superficial global de diseño para el RBC se basa típicamente en 
# la DBO soluble, siendo de 9 kg DBO_L(sol) / 1,000 m²-d. Se utilizarán ejes 
# estándar comerciales que proveen 10,000 m² de superficie cada uno y ocupan 
# un área física en planta de aproximadamente 30 m² por eje.
cat("
================================================================================
 (Torre Biológica vs. RBC)
================================================================================

1. 
Observen que el Filtro de Percolación requiere >312,000 m², mientras que el RBC 
solo necesita ~69,400 m². Analicen por qué la transferencia de oxígeno del RBC 
(giro mecánico) permite una carga superficial mayor que el flujo por gravedad 
del Filtro, reduciendo drásticamente la superficie de empaque necesaria.

2.  
Noten la inversión espacial en el gráfico: la Torre Biológica, al usar 10 metros 
de altura, ocupa solo ~156 m² de terreno, frente a los 210 m² de los ejes del 
RBC. ¿En qué escenarios industriales priorizarían la verticalidad de la Torre 
sobre la disposición horizontal del RBC?

3.  
Consideren que el RBC opera a ≈1.8 rpm sin necesidad de bombear agua a gran 
altura, a diferencia de la Torre de 10 metros. Evalúen la decisión ingenieril: 
¿Compensa el ahorro energético del RBC el mayor uso de superficie horizontal?
================================================================================
")

# Cargar librerías necesarias
library(ggplot2)
library(tidyr)

# =====================================================================
# 1. PARÁMETROS DE DISEÑO Y CARGAS MÁSICAS
# =====================================================================
Q <- 5000         # Caudal afluente (m3/d)
S0 <- 250         # Concentración DBO_L total (mg/L o g/m3)
frac_sol <- 0.5   # Fracción de DBO_L soluble (50%)

# Cálculos de Carga
Carga_Total <- (Q * S0) / 1000                  # kg DBO_L/d
Carga_Soluble <- Carga_Total * frac_sol         # kg DBO_L soluble/d

cat("--- CARGAS DEL SISTEMA ---\n")
cat(sprintf("Carga Másica Total: %.1f kg DBO_L/d\n", Carga_Total))
cat(sprintf("Carga Másica Soluble: %.1f kg DBO_L/d\n\n", Carga_Soluble))

# =====================================================================
# 2. DISEÑO DEL FILTRO DE PERCOLACIÓN (Torre Biológica)
# =====================================================================
SL_TF <- 4 / 1000     # Carga superficial (kg DBO_L / m2-d)
a_TF <- 200           # Área superficial específica del medio plástico (m2/m3)
h_TF <- 10            # Profundidad de la torre (m)

Area_TF <- Carga_Total / SL_TF
Vol_TF <- Area_TF / a_TF
Huella_TF <- Vol_TF / h_TF    # Área física en el terreno (m2)

# =====================================================================
# 3. DISEÑO DEL CONTACTOR BIOLÓGICO ROTATORIO (RBC)
# =====================================================================
SL_RBC <- 9 / 1000    # Carga superficial global (kg DBO_L soluble / m2-d)
Area_RBC <- Carga_Soluble / SL_RBC

# Cálculo de la huella física basándose en ejes comerciales
Area_por_eje <- 10000 # m2 de biopelícula por eje
Ejes_RBC <- ceiling(Area_RBC / Area_por_eje)
Huella_RBC <- Ejes_RBC * 30 # Asumiendo 30 m2 de terreno físico por eje

cat("--- RESULTADOS DEL DISEÑO GEOMÉTRICO ---\n")
cat(sprintf("Filtro Percolador - Área Total Biopelícula: %d m2 | Huella en Planta: %.1f m2\n", 
            Area_TF, Huella_TF))
cat(sprintf("RBC               - Área Total Biopelícula: %d m2 | Huella en Planta: %.1f m2 (En %d ejes)\n\n", 
            round(Area_RBC), Huella_RBC, Ejes_RBC))

# =====================================================================
# 4. VISUALIZACIÓN GRÁFICA CON GGPLOT2
# =====================================================================
# Preparar datos
df_plot <- data.frame(
  Tecnologia = c("Torre Biológica\n(Filtro Percolador)", "Contactor Biológico\nRotatorio (RBC)"),
  `Area_Biopelicula_m2` = c(Area_TF, Area_RBC),
  `Huella_Fisica_m2` = c(Huella_TF, Huella_RBC)
)

# Convertir a formato largo para ggplot
df_long <- pivot_longer(df_plot, cols = c("Area_Biopelicula_m2", "Huella_Fisica_m2"), 
                        names_to = "Parametro", values_to = "Metros_Cuadrados")

# Renombrar etiquetas para el gráfico
df_long$Parametro <- ifelse(df_long$Parametro == "Area_Biopelicula_m2", 
                            "Área Total de Biopelícula", "Huella Física en Planta")

# Gráfico estilo reporte técnico (EVA-01 / EVA-02)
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
      strip.text = element_text(face = "bold", size = base_size - 0.5, color = "#1A1A1A"),
      legend.position = "none",
      plot.background = element_rect(fill = "white", color = NA),
      panel.background = element_rect(fill = "white", color = NA),
      plot.margin = margin(12, 16, 12, 12)
    )
}

grafico <- ggplot(df_long, aes(x = Tecnologia, y = Metros_Cuadrados, fill = Parametro)) +
  geom_col(width = 0.58, color = "#1A1A1A", linewidth = 0.55) +
  geom_text(aes(label = paste0(format(round(Metros_Cuadrados, 1), big.mark = ","), " m²")),
            vjust = -0.45, fontface = "bold", size = 3.6, color = "#1A1A1A") +
  facet_wrap(~ Parametro, scales = "free_y") +
  scale_fill_manual(values = c("Área Total de Biopelícula" = "#8E7CC3",
                               "Huella Física en Planta" = "#FF6B00")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.16))) +
  labs(title = "Comparativa geométrica: Torre Biológica vs. RBC",
       subtitle = "Evaluación de requerimientos de superficie basados en carga orgánica (Q = 5,000 m³/d)",
       x = "Tecnología de biopelícula",
       y = expression(bold("Área requerida (m"^2 * ")"))) +
  tema_publicacion()

print(grafico)

# 5. EXPORTAR EL GRÁFICO ---------------------------------------------------
ggsave("torre_biologica_vs_rbc.png", plot = grafico, width = 10, height = 6, dpi = 300, bg = "white")

# 6. INTERPRETACIÓN ---------------------------------------------------------
# El gráfico compara dos tecnologías de biopelícula para el mismo caudal
# (5,000 m³/d) y la misma carga (1,250 kg DBO_L/d, de los cuales 625 kg/d
# son solubles). Eje x: tecnología. Eje y: área requerida (m²), con escala
# propia en cada panel porque las dos magnitudes son muy distintas.
# La Torre Biológica necesita 312,500 m² de biopelícula (a 4 kg DBO_L por
# cada 1,000 m² y día) frente a 69,444 m² del RBC (a 9 kg DBO_L soluble por
# cada 1,000 m² y día): el RBC aprovecha mejor cada metro cuadrado porque
# el giro mecánico transfiere más oxígeno que el flujo por gravedad.
# Pero la huella en planta se invierte: la torre, con 10 m de altura y un
# medio de 200 m²/m³, ocupa solo 156.25 m² de terreno, mientras los 7 ejes
# del RBC ocupan 210 m². La torre gana en verticalidad lo que pierde en
# superficie de empaque.

# 7. QUÉ APRENDIMOS ---------------------------------------------------------
# - La carga superficial manda en la superficie de biopelícula: duplicar la
#   carga de diseño reduce a la mitad el área necesaria.
# - La huella en planta no depende solo del área de biopelícula: la altura
#   de la torre (10 m) y el área específica del medio (200 m²/m³) la
#   reducen, mientras el RBC paga su eficiencia con ejes horizontales.
# - El RBC usa la carga soluble (625 kg/d) y la torre la carga total
#   (1,250 kg/d): compararlas con la misma carga sería un error.
# - El número de ejes se redondea hacia arriba (6.94 ejes no existen: son 7),
#   y eso fija la huella en 210 m².
