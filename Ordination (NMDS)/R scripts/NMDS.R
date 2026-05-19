#### 0. BORRAR TODO: MUY IMPORTANTE ####
rm(list = ls())  # limpia el ambiente entero

#### 1. Cargar paquetes ####
library(tidyverse)
library(vegan)
library(readxl)

#### 2. Leer datos ####
datos <- read_csv("plants_nmds1.csv") %>%
  mutate(treatment = sub("^[^_]+_", "", Site_treatment))

#### 3. Matriz de especies ####
especies <- datos %>%
  select(-Site_treatment, -treatment) %>%
  mutate(across(everything(), as.numeric))

# Eliminar filas con suma 0
filas_validas <- rowSums(especies, na.rm = TRUE) > 0
especies_filtradas <- especies[filas_validas, ]
datos_filtrados <- datos[filas_validas, ]

# Confirmar que todo coincide
cat("Filas válidas:", nrow(datos_filtrados), "\n")

#### 4. Crear NMDS solo con filas válidas ####
set.seed(123)
matriz_aves <- as.matrix(especies_filtradas)
rownames(matriz_aves) <- datos_filtrados$Site_treatment

# CREAR ord DESDE CERO
# NMDS
ord <- metaMDS(matriz_aves, distance = "bray", k =2, try = 50, trymax = 100, autotransform = FALSE)

# PERMANOVA
permanova_resultado <- adonis2(matriz_aves ~ treatment, data = datos_filtrados, method = "euclidean")


# ¿Cuántas filas tiene el resultado de scores(ord)?
nrow(scores(ord))

# ¿Cuántas filas tiene tu matriz de entrada?
nrow(matriz_aves)

# Ver nombres de las filas en scores
head(rownames(scores(ord)))
head(rownames(matriz_aves))

#### 5. Extraer coordenadas con seguridad ####
scores_ordinacion <- as.data.frame(scores(ord, display = "sites"))
scores_ordinacion$treatment <- datos_filtrados$treatment
scores_ordinacion$site_treatment <- datos_filtrados$Site_treatment

#### 6. Confirmar resultado ####
print(head(scores_ordinacion))

#### 6. Calcular centroides por tratamiento ####
centroides <- scores_ordinacion %>%
  group_by(treatment) %>%
  summarise(NMDS1_centroide = mean(NMDS1),
            NMDS2_centroide = mean(NMDS2))

#### 7. Crear segmentos desde puntos a centroides ####
segmentos <- scores_ordinacion %>%
  left_join(centroides, by = "treatment") %>%
  mutate(xend = NMDS1_centroide,
         yend = NMDS2_centroide)



#### 9. PERMANOVA ####
permanova_resultado <- adonis2(matriz_aves ~ treatment, data = datos_filtrados, method = "bray")
print(permanova_resultado)

#### 7. Agregar matriz secundaria ####
# Leer matriz secundaria
m_secundaria <- read_csv("/m_secundary.csv")

# Asegurar que filas coincidan con las del NMDS
m_secundaria <- m_secundaria %>%
  filter(Site_treatment %in% datos_filtrados$Site_treatment) %>%
  arrange(match(Site_treatment, datos_filtrados$Site_treatment))

#### 8. Ajustar variables ambientales con envfit ####
fit <- envfit(ord ~ Fruit_size +Phenophase+Lipid_amount+Bird_mass,
              data = m_secundaria, 
              permutations = 999)

# O más directo si quieres pasar toda la matriz secundaria
fit <- envfit(ord ~ ., data = m_secundaria %>% select(-Site_treatment), permutations = 999)

#### Extraer vectores de envfit ####
vectores <- as.data.frame(scores(fit, display = "vectors"))
vectores$variable <- rownames(vectores)


#### 8. Ajustar variables ambientales con envfit ####

# Eliminar filas con NA en las variables ambientales
m_secundaria<- m_secundaria %>%
  select(-Site_treatment) %>%
  na.omit()

# Ajustar envfit sobre el NMDS existente
fit <- envfit(ord ~ ., 
              data = m_secundaria, 
              permutations = 999)

#### 9. Extraer vectores de envfit ####
vectores <- as.data.frame(scores(fit, display = "vectors"))
vectores$variable <- rownames(vectores)

print(vectores)

########################GRAFICO CON ETIQUETAS##############################################33

library(ggplot2)
library(ggrepel)

ggplot(scores_ordinacion, aes(x = NMDS1, y = NMDS2, color = treatment, fill = treatment)) +
  # Elipses con relleno suave
  stat_ellipse(type = "norm", level = 0.68, geom = "polygon",
               alpha = 0.2, linetype = "dashed", color = NA, show.legend = FALSE) +
  # Bordes de las elipses
  stat_ellipse(type = "norm", level = 0.68,
               linetype = "dashed", linewidth = 1, show.legend = FALSE) +
  # Líneas hacia el centroide
  geom_segment(data = segmentos,
               aes(xend = xend, yend = yend),
               color = "gray70", show.legend = FALSE) +
  # Puntos de las muestras
  geom_point(size = 3, shape = 21, fill = "white", stroke = 1.2) +
  # Centroides
  geom_point(data = centroides,
             aes(x = NMDS1_centroide, y = NMDS2_centroide, fill = treatment),
             shape = 23, size = 6, color = "black", show.legend = TRUE) +
  # Flechas de la matriz secundaria (envfit)
  geom_segment(data = vectores,
               aes(x = 0, y = 0, xend = NMDS1, yend = NMDS2),
               arrow = arrow(length = unit(0.3, "cm"), type = "closed", angle = 25),
               color = "black", linewidth = 0.6, inherit.aes = FALSE) +
  # Etiquetas repelidas (sin negrita)
  geom_text_repel(data = vectores,
                  aes(x = NMDS1, y = NMDS2, label = variable),
                  size = 4, color = "black",
                  box.padding = 0.5,
                  point.padding = 0.3,
                  segment.color = "gray40",
                  segment.size = 0.6,
                  inherit.aes = FALSE) +
  coord_fixed() +
  labs(
    title = "NMDS de plantas por site y phenology",
    x = "NMDS1",
    y = "NMDS2",
    color = "Treatment",
    fill = "Treatment"
  ) + theme(
    panel.background = element_rect(fill = "white", color = NA),
    plot.background  = element_rect(fill = "white", color = NA),
    panel.grid = element_blank(),
    panel.border = element_rect(color = "black", linewidth = 0.5),
    axis.text = element_text(size = 13),
    axis.title = element_text(size = 15),
    legend.text = element_text(size = 12),
    legend.title = element_text(size = 13),
    plot.title = element_text(size = 16, hjust = 0.5)
  )


  theme_bw(base_size = 14) +
  theme(
    panel.grid = element_blank(),  # sin grillas
    panel.border = element_rect(color = "black", linewidth = 0.5),  # marco fino
    axis.text = element_text(size = 13),
    axis.title = element_text(size = 15),
    legend.text = element_text(size = 12),
    legend.title = element_text(size = 13),
    plot.title = element_text(size = 16, hjust = 0.5)
  )

########################GRAFICO SIN ETIQUETAS#############################
ggplot(scores_ordinacion, aes(x = NMDS1, y = NMDS2, color = treatment, fill = treatment)) +
  # Elipses con relleno suave
  stat_ellipse(type = "norm", level = 0.68, geom = "polygon",
               alpha = 0.2, linetype = "dashed", color = NA, show.legend = FALSE) +
  # Bordes de las elipses
  stat_ellipse(type = "norm", level = 0.68,
               linetype = "dashed", linewidth = 1, show.legend = FALSE) +
  # Líneas hacia el centroide
  geom_segment(data = segmentos,
               aes(xend = xend, yend = yend),
               color = "gray70", show.legend = FALSE) +
  # Puntos de las muestras
  geom_point(size = 3, shape = 21, fill = "white", stroke = 1.2) +
  # Centroides
  geom_point(data = centroides,
             aes(x = NMDS1_centroide, y = NMDS2_centroide, fill = treatment),
             shape = 23, size = 6, color = "black", show.legend = TRUE)+ theme(
               panel.background = element_rect(fill = "white", color = NA),
               plot.background  = element_rect(fill = "white", color = NA),
               panel.grid = element_blank(),
               panel.border = element_rect(color = "black", linewidth = 0.5),
               axis.text = element_text(size = 13),
               axis.title = element_text(size = 15),
               legend.text = element_text(size = 12),
               legend.title = element_text(size = 13),
               plot.title = element_text(size = 16, hjust = 0.5)
             ) +
  
  
   #Flechas de la matriz secundaria (envfit) 
    geom_segment(data = vectores,
               aes(x = 0, y = 0, xend = NMDS1 * 1.3, yend = NMDS2 * 1.2),
               arrow = arrow(length = unit(0.3, "cm"), type = "closed", angle = 25),
               color = "black", linewidth = 0.6, inherit.aes = FALSE) +
  coord_fixed() +
  labs(
    title = "NMDS de plantas por site y phenology",
    x = "NMDS1",
    y = "NMDS2",
    color = "Treatment",
    fill = "Treatment") +
 theme_bw(base_size = 14) +
 theme(
   panel.grid = element_blank(),  # sin grillas
    panel.border = element_rect(color = "black", linewidth = 0.5),  # marco fino
    axis.text = element_text(size = 13),
    axis.title = element_text(size = 15),
    legend.text = element_text(size = 12),
    legend.title = element_text(size = 13),
    plot.title = element_text(size = 16, hjust = 0.5))

