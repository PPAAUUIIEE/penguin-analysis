# =============================================================================
# Project 1: Categorical Distributions & Morphized Anatomy (Midterm)
# Dataset: palmerpenguins
# Output: penguin_distribution.png
# =============================================================================

# --- Load Required Packages ---
library(palmerpenguins)
library(ggplot2)
library(grid)

# --- Load Dataset ---
data("penguins")

# --- Define Custom Color Palette ---
species_colors <- c(
  "Adelie" = "#E07B39",
  "Chinstrap" = "#6A4C93",
  "Gentoo" = "#2E9E6B"
)

# --- Build Multi-Panel Violin + Boxplot Figure ---
p <- ggplot(
  data = na.omit(penguins),
  aes(x = sex, y = body_mass_g, fill = species)
) +

  geom_violin(
    alpha = 0.7,
    trim = FALSE,
    color = NA
  ) +

  geom_boxplot(
    width = 0.15,
    alpha = 0.4,
    color = "#2B2B2B",
    outlier.shape = 21,
    outlier.size = 1.8,
    outlier.fill = "white",
    outlier.stroke = 0.5
  ) +

  facet_wrap(~species, ncol = 3) +

  scale_fill_manual(values = species_colors) +

  labs(
    title = "Body Mass Distribution Across Antarctic Penguin Species",
    subtitle = "Violin plots with overlaid boxplots, separated by sex and faceted by species",
    x = "Sex",
    y = "Body Mass (g)",
    fill = "Species",
    caption = "Source: palmerpenguins R package | Palmer Station LTER, Antarctica"
  ) +

  theme_minimal(base_size = 13) +

  theme(
    plot.title = element_text(
      face = "bold",
      size = 15,
      hjust = 0.5,
      margin = margin(b = 6)
    ),

    plot.subtitle = element_text(
      size = 11,
      hjust = 0.5,
      color = "#555555",
      margin = margin(b = 12)
    ),

    plot.caption = element_text(
      size = 9,
      color = "#888888",
      hjust = 1
    ),

    strip.text = element_text(
      face = "bold",
      size = 12,
      color = "#2B2B2B"
    ),

    strip.background = element_rect(
      fill = "#F0F0F0",
      color = NA
    ),

    axis.title = element_text(
      face = "bold",
      size = 11
    ),

    axis.text = element_text(
      size = 10,
      color = "#333333"
    ),

    axis.text.x = element_text(
      margin = margin(t = 4)
    ),

    legend.position = "bottom",
    legend.title = element_text(face = "bold"),
    legend.key.size = unit(0.8, "cm"),

    panel.grid.major = element_line(color = "#E8E8E8"),
    panel.grid.minor = element_blank(),
    panel.spacing = unit(1.2, "lines"),

    plot.margin = margin(20, 20, 15, 20)
  )

# Display Plot
print(p)

# Save PNG
ggsave(
  filename = "penguin_distribution.png",
  plot = p,
  width = 14,
  height = 7,
  dpi = 300,
  bg = "white"
)

message("Saved: penguin_distribution.png")

# =============================================================================
# INTERPRETATION
# =============================================================================
#
# - Gentoo penguins have notably higher body mass compared to Adelie and
#   Chinstrap species.
#
# - Male penguins generally have higher median body mass than females.
#
# - Adelie and Chinstrap distributions overlap considerably, suggesting
#   similar size characteristics.
#
# - The violin plots reveal differences in distribution spread and density
#   among the three penguin species.
#
# =============================================================================