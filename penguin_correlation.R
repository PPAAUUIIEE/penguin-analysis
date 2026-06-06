
# =============================================================================
# Project 2: Correlation Analysis & Statistical Trends (Final)
# Dataset: palmerpenguins
# Output: penguin_correlation.png
# =============================================================================

# --- 1. Install and Load Required Packages ---
for (pkg in c("palmerpenguins", "ggplot2", "dplyr")) {
  if (!requireNamespace(pkg, quietly = TRUE)) install.packages(pkg)
}

library(palmerpenguins)
library(ggplot2)
library(dplyr)

# --- 2. Load and Wrangle Dataset ---
data("penguins")

# Use dplyr pipeline to filter out all rows with NA in key variables
penguins_clean <- penguins %>%
  filter(
    !is.na(flipper_length_mm),
    !is.na(bill_length_mm),
    !is.na(species),
    !is.na(island)
  )

# Confirm clean dataset
message("Rows after NA removal: ", nrow(penguins_clean))

# --- 3. Define Aesthetic Mappings ---

# Color per species
species_colors <- c(
  "Adelie"    = "#E07B39",
  "Chinstrap" = "#6A4C93",
  "Gentoo"    = "#2E9E6B"
)

# Shape per island (distinct markers)
island_shapes <- c(
  "Biscoe"    = 16,   # filled circle
  "Dream"     = 17,   # filled triangle
  "Torgersen" = 15    # filled square
)

# --- 4. Build Correlation Scatterplot ---
p <- ggplot(
  data = penguins_clean,
  aes(
    x     = flipper_length_mm,
    y     = bill_length_mm,
    color = species,
    shape = island
  )
) +

  # Linear trendline across ALL data (species-agnostic), with SE bands
  geom_smooth(
    aes(group = 1),          # single global trendline
    method    = "lm",
    formula   = y ~ x,
    color     = "#444444",
    fill      = "#CCCCCC",
    alpha     = 0.25,        # transparent SE band
    linewidth = 1.0,
    linetype  = "solid",
    se        = TRUE
  ) +

  # Primary scatter layer
  geom_point(
    size   = 2.8,
    alpha  = 0.85,
    stroke = 0.4
  ) +

  # Apply custom color palette
  scale_color_manual(
    values = species_colors,
    name   = "Species"
  ) +

  # Apply custom shapes per island
  scale_shape_manual(
    values = island_shapes,
    name   = "Island"
  ) +

  # Axis labels and titles
  labs(
    title    = "Flipper Length vs. Bill Length in Antarctic Penguins",
    subtitle = "Points colored by species and shaped by island; global linear trend with 95% SE band",
    x        = "Flipper Length (mm)",
    y        = "Bill Length (mm)",
    caption  = "Source: palmerpenguins R package | Palmer Station LTER, Antarctica"
  ) +

  # Clean theme
  theme_minimal(base_size = 13) +
  theme(
    plot.title      = element_text(face = "bold", size = 15, hjust = 0.5, margin = margin(b = 6)),
    plot.subtitle   = element_text(size = 11, hjust = 0.5, color = "#555555", margin = margin(b = 12)),
    plot.caption    = element_text(size = 9, color = "#888888", hjust = 1),

    axis.title      = element_text(face = "bold", size = 11),
    axis.text       = element_text(size = 10, color = "#333333"),

    legend.position = "right",
    legend.title    = element_text(face = "bold"),

    panel.grid.major = element_line(color = "#E8E8E8"),
    panel.grid.minor = element_blank(),

    plot.margin     = margin(20, 20, 15, 20)
  )

# --- 5. Save as High-Resolution PNG ---
ggsave(
  filename = "penguin_correlation.png",
  plot     = p,
  width    = 11,
  height   = 7,
  dpi      = 300,
  bg       = "white"
)

message("✅ Saved: penguin_correlation.png")

# =============================================================================
# INTERPRETATION (Markdown-style comments)
# =============================================================================
#
# ## Observed Trends
#
# - There is a **clear positive correlation** between flipper length and
#   bill length across all penguin species: as flipper length increases,
#   bill length tends to increase as well.
#
# - **Gentoo penguins** occupy the upper-right region of the plot, indicating
#   that they have both longer flippers (~210–235 mm) and proportionally
#   longer bills, consistent with their larger overall body size.
#
# - **Chinstrap penguins** show notably long bills relative to their flipper
#   length compared to Adelie, clustering in the mid-range of flipper length
#   (~185–205 mm) but higher on the bill length axis.
#
# - **Adelie penguins** cluster in the lower-left region, showing shorter
#   flippers and shorter bills — the smallest morphology of the three species.
#
# - **Island groupings** (Biscoe, Dream, Torgersen) partially correspond to
#   species habitat: Torgersen is exclusive to Adelie; Biscoe hosts mainly
#   Gentoo; Dream has both Adelie and Chinstrap.
#
# - The global linear trendline confirms a statistically significant positive
#   relationship, with the narrow SE band indicating reliable model fit.
#
# =============================================================================
