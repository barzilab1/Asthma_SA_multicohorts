# Create the forest plot for YRBSS (MS and HS) and ABCD 
# ○     Model 1: sex, age, race, ethnicity 
# ○ ·   Model 2: depression 

# ABCD 1.57	1.14 - 2.17         1.63	1.18 - 2.25
# YRBSS HS 1.33	1.103 - 1.603      1.171	0.966 - 1.420
# YRBSS MS 1.44	1.251 - 1.657      NULL

library(ggplot2)
library(dplyr)

# Data
df <- data.frame(
  OR = c(1.57, 1.63, 1.33, 1.171, 1.44),
  low_CI = c(1.14, 1.18, 1.103, 0.966, 1.251),
  High_CI = c(2.17, 2.25, 1.603, 1.420, 1.657),
  Model = c("Model 1", "Model 2", "Model 1", "Model 2", "Model 1"),
  Dataset = c("ABCD", "ABCD", "YRBSS High School", "YRBSS High School", "YRBSS Middle School")
)
df <- df %>%
  mutate(
    facet_order = factor(Dataset, levels = c("ABCD", "YRBSS Middle School", "YRBSS High School"))
  )


# Factor for plotting (reverse for top-to-bottom appearance)
df$Model_plot <- factor(df$Model, levels = rev(c("Model 1", "Model 2")))

# Factor for legend (in correct display order)
df$Model_legend <- factor(df$Model, levels = c("Model 1", "Model 2"))

# Labels
model_labels <- c(
  "Model 1" = "Model 1: Covary for age, sex, race, ethnicity",
  "Model 2" = "Model 2: Covary for age, sex, race, ethnicity, psychopathology"
)

# Plot
p <- ggplot(df, aes(y = Model_plot, x = OR, color = Model_legend, fill = Model_legend)) +
  geom_errorbar(aes(xmin = low_CI, xmax = High_CI),
                width = 0.2, size = 1.5, position = position_dodge(width = 0.6)) +
  geom_point(size = 8, position = position_dodge(width = 0.6)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "darkgreen", size = 1.2) +
  scale_x_continuous(
    name = "Odds Ratio (95% Confidence Interval)",
    breaks = seq(1.0, 2.3, by = 0.1),
    labels = scales::number_format(accuracy = 0.1)
  ) +
  scale_color_manual(values = c("Model 1" = "#3299FF", "Model 2" = "#F06292"), labels = model_labels) +
  scale_fill_manual(values = c("Model 1" = "#3299FF", "Model 2" = "#F06292"), labels = model_labels) +
  facet_wrap(~factor(Dataset, c("ABCD", "YRBSS Middle School", "YRBSS High School")), ncol = 1) +
  theme_bw(base_size = 14) +
  theme(
    strip.text = element_text(size = 20, face = "bold", color = "blue"),
    axis.text.y = element_text(size = 19, face = "bold", color = "black"),
    axis.text.x = element_text(size = 20, face = "bold", color = "black"),
    axis.title.x = element_text(size = 21, face = "bold", margin = margin(t = 15)),
    axis.title.y = element_blank(),
    legend.position = "top",
    legend.box = "horizontal",
    legend.text = element_text(size = 16, face = "bold", color = "black"),
    legend.title = element_text(size = 16, face = "bold")
  ) +
  geom_text(
    data = data.frame(
      Dataset = "YRBSS Middle School",
      Model_plot = "Model 2",
      OR = 1.6,
      label = "No psychopathology available"
    ),
    aes(x = OR, y = Model_plot, label = label),
    inherit.aes = FALSE,
    color = "gray10",
    size = 6,
    fontface = "bold.italic"
  ) +
  guides(
    color = guide_legend(title = NULL, nrow = 2),
    fill = guide_legend(title = NULL, nrow = 2)
  )


ggsave(p, filename = "plots/figure2_051025.pdf", dpi = 320, width = 10, height = 8)

