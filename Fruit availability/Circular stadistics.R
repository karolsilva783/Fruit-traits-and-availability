library(circular)
library(dplyr)
library(ggplot2)
library(sjPlot)

# cargar datos
data <- read.csv("/Users/karol/Desktop/Phenophase /phenology per months_circular .csv")

# =========================
# FORMAT MONTHS
# =========================
month_order <- c(
  "January", "February", "March", "April", "May", "June",
  "July", "August", "September", "October", "November", "December"
)

month_labels <- c(
  "Jan", "Feb", "Mar", "Apr", "May", "Jun",
  "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"
)

month_num <- c(
  January = 1, February = 2, March = 3, April = 4,
  May = 5, June = 6, July = 7, August = 8,
  September = 9, October = 10, November = 11, December = 12
)

data$Month <- factor(data$Month, levels = month_order)
data$month_num <- month_num[as.character(data$Month)]

# =========================
# CIRCULAR STATISTICS
# =========================
results <- data %>%
  group_by(Plant_species) %>%
  do({
    
    expanded_months <- rep(.$month_num, .$Total)
    
    angles <- circular(
      expanded_months * 30,
      units = "degrees",
      template = "clock24"
    )
    
    data.frame(
      mean_angle = as.numeric(mean.circular(angles)),
      r = rho.circular(angles),
      rayleigh_statistic = rayleigh.test(angles)$statistic,
      rayleigh_p = rayleigh.test(angles)$p.value
    )
  })

# correct negative angles
results <- results %>%
  mutate(
    mean_angle_corrected = ifelse(mean_angle < 0,
                                  mean_angle + 360,
                                  mean_angle),
    
    peak_month_num = round(mean_angle_corrected / 30)
  )

results$peak_month_num[results$peak_month_num == 0] <- 12

results$peak_month <- month_labels[results$peak_month_num]

print(results)

tab_df(results)

write.csv(
  results,
  "circular_statistics_results.csv",
  row.names = FALSE
)

# =========================
# SUMMARIZE FOR PLOT
# =========================
monthly_year <- data %>%
  group_by(Plant_species, Year, Month) %>%
  summarise(
    total_abundance = sum(Total, na.rm = TRUE),
    .groups = "drop"
  )

monthly_year$Plant_species <- factor(
  monthly_year$Plant_species,
  levels = c(
    "Casearia_sylvestris",
    "Trema_micrantha",
    "Capsicum_baccatum",
    "Acnistus_arborescens"
  ),
  labels = c(
    "Casearia sylvestris",
    "Trema micrantha",
    "Capsicum baccatum",
    "Acnistus arborescens"
  )
)

results$Plant_species <- factor(
  results$Plant_species,
  levels = c(
    "Casearia_sylvestris",
    "Trema_micrantha",
    "Capsicum_baccatum",
    "Acnistus_arborescens"
  ),
  labels = c(
    "Casearia sylvestris",
    "Trema micrantha",
    "Capsicum baccatum",
    "Acnistus arborescens"
  )
)

# =========================
# COLORS
# =========================
species_colors <- c(
  "Casearia sylvestris" = "#7EC8E3",
  "Trema micrantha" = "#7B68EE",
  "Capsicum baccatum" = "#4CAF50",
  "Acnistus arborescens" = "#D84B4B"
)

# =========================
# PLOT
# =========================
p <- ggplot(
  monthly_year,
  aes(
    x = Month,
    y = total_abundance,
    fill = Plant_species,
    alpha = factor(Year)
  )
) +
  
  geom_col(
    position = position_dodge(width = 0.9),
    width = 0.9,
    color = "white",
    linewidth = 0.3
  ) +
  
  coord_polar(start = -pi/12) +
  
  facet_wrap(
    ~Plant_species,
    ncol = 2,
    scales = "free_y"
  ) +
  
  scale_fill_manual(values = species_colors) +
  
  scale_alpha_manual(
    values = c(
      "2023" = 0.35,
      "2024" = 0.7,
      "2025" = 1
    )
  ) +
  
  scale_x_discrete(labels = month_labels) +
  
  labs(
    x = NULL,
    y = NULL,
    alpha = "Year"
  ) +
  
  theme_minimal(base_size = 13) +
  theme(
    legend.position = "bottom",
    legend.title = element_text(face = "bold"),
    
    panel.grid.major.y = element_line(
      color = "grey80",
      linewidth = 0.4
    ),
    
    panel.grid.major.x = element_line(
      color = "grey90",
      linewidth = 0.25
    ),
    
    panel.grid.minor = element_blank(),
    
    axis.text.y = element_blank(),
    axis.ticks = element_blank(),
    
    axis.text.x = element_text(
      size = 10,
      face = "bold",
      color = "black"
    ),
    
    strip.text = element_text(
      size = 12,
      face = "bold",
      color = "black"
    )
  )

print(p)

# =========================
# EXPORT FIGURE
# =========================
ggsave(
  "phenology_circular_final.png",
  plot = p,
  width = 11,
  height = 9,
  dpi = 600,
  bg = "white"
)

