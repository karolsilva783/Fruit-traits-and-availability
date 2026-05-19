####Doing glmmm to compare traits of birds, plants, and phenophase######

library(glmmTMB)
library(ggplot2)
library(dplyr)
library(readxl)
library(sjPlot)
library(car)
library(broom.mixed)
library(knitr)
library(MASS) ##anadido
chapter1<-read.csv("/Users/karol/Desktop/glmm/glmm_all_traits_fruits_birds_average log.csv")

#####MEJOR MODELO ################
model_nb <- glm.nb(
  Interactions ~ scale(Fruit_size) +  
    scale(Bird_mass) + 
    scale(Phenophase) +
    scale(Fruit_size):scale(Bird_mass) + 
    scale(Diet)+
    scale(Total_fruit) +
    scale(Phenophase):scale(Bird_mass),data = chapter1) 

summary(model_nb) 


#library(car)
Anova(model_nb)

library(DHARMa)

res1 <- simulateResiduals(model_nb)
plot(res1)

library(sjPlot)
tab_model(model_nb)


####TABLES####

# --- Main table con tab_model ---
tab_model(model_nb,
          show.aic = TRUE,
          show.loglik = TRUE,
          show.se = TRUE,
          show.ci = FALSE,
          title = "Modelo GLMM-TMB (Distribución Negativa Binomial)")

# --- ANOVA type II con Chi² ---
anova_tab <- car::Anova(model_nb, type = "II")
anova_tab_df <- as.data.frame(anova_tab)
anova_tab_df <- tibble::rownames_to_column(anova_tab_df, "Variable")

# ---table Chi² ---
sjPlot::tab_df(anova_tab_df,
               title = "ANOVA tipo II (Chi² por término)",
               digits = 3)



###FINAL GRAFIPH#######
# --- 3)  Fruit_size as factor ---
chapter1 <- chapter1 %>%
  mutate(Fruit_size = factor(Fruit_size))

# --- 4) Figura tipo “Regression Plot”  ---
ggplot(chapter1, aes(x = logbody, y = loginter, color = Fruit_size)) +
  geom_point(alpha = 4, size = 0.5) +
  geom_smooth(
    method = "glm",
    method.args = list(family = "poisson"),
    se = FALSE,
    size = 1.2
  ) +
  scale_color_manual(values = c("#D28EF4", "skyblue", "#E94C3D", "#66B032")) +
  labs(
    x = "Body mass (log)",
    y = "Interactions (log)",
    color = "Fruit size"
  ) +
  theme_classic(base_size = 18) +  # aumenta tamaño base de fuente
  theme(
    legend.position = "right",
    legend.title = element_text(size = 17),
    legend.text = element_text(size = 15),
    axis.title = element_text(size = 18),
    axis.text = element_text(size = 16, color = "black"),
    axis.line = element_line(color = "black", size = 0.8),
    axis.ticks = element_line(color = "black", size = 0.8),
    panel.grid = element_blank()
  )


###FIGURA 2 CON PUNTOS NEGROS#####

# --- 4) Figura tipo “Regression Plot” con puntos negros ---
ggplot(chapter1, aes(x = logbody, y = loginter)) +
  geom_point(color = "black", alpha = 0.6, size = 2) +
  geom_smooth(
    aes(color = Fruit_size),
    method = "glm",
    method.args = list(family = "poisson"),
    se = FALSE,
    size = 1.2
  ) +
  scale_color_manual(values = c("#D28EF4", "skyblue","#E94C3D","#66B032")) +
  labs(
    x = "Body mass (log)",
    y = "Interactions (log)",
    color = "Fruit size"
  ) +
  theme_classic(base_size = 14) +
  theme(
    legend.position = "right",
    axis.line = element_line(color = "black", size = 0.6),
    axis.ticks = element_line(color = "black", size = 0.6),
    panel.grid = element_blank()
  )

###BIRDS_MASS####################### 24/11/25

model_mass <- glmmTMB(
  Bird_mass ~ Plant_species+(1 | Site) ,
  data = chapter1,
  weights = Interactions
)
summary(model_mass)
tab_model(model_mass)
