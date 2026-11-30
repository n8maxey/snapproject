# ============================================================
# Figure: Food Insecurity Risk Stratification
# Based on Table 4
# ------------------------------------------------------------
# UPDATED:
#   * Colorblind-safe palette (Okabe-Ito)
#   * Sized / scaled to fit a 24 x 36 in poster at 300 dpi
# ============================================================

# Install packages if they are not already installed
packages <- c("ggplot2", "scales")

# setwd("C:/Users/natmaxey/OneDrive - Indiana University/Desktop/snap project/code/")

new_packages <- packages[!(packages %in% installed.packages()[, "Package"])]
if (length(new_packages) > 0) {
  install.packages(new_packages)
}

library(ggplot2)
library(scales)


# ------------------------------------------------------------
# Figure dimensions  (24 x 36 in poster)
# ------------------------------------------------------------
# Portrait poster (24 wide x 36 tall): use 22 x 12.5 in
# Landscape poster (36 wide x 24 tall): use 34 x 18 in
FIG_W <- 22
FIG_H <- 12.5
FIG_DPI <- 300


# ------------------------------------------------------------
# Poster type scale (all sizes in POINTS)
# ------------------------------------------------------------
# ------------------------------------------------------------
# Poster type scale (SMALLER fonts)
# ------------------------------------------------------------
BASE_PT   <- 18   # base theme size
TITLE_PT  <- 30   # plot title
SUB_PT    <- 17   # subtitle
AXIS_X_PT <- 17   # x-axis category labels
AXIS_Y_PT <- 16   # y-axis tick labels
AXIS_T_PT <- 19   # y-axis title
LABEL_PT  <- 17   # in-bar annotation text
CAP_PT    <- 11   # caption

# ggplot2's geom_text "size" is in mm, not points -> convert
mm <- function(pt) pt * 25.4 / 72.27

# ggplot2's geom_text "size" is in mm, not points -> convert
mm <- function(pt) pt * 25.4 / 72.27


# ------------------------------------------------------------
# Enter Table 4 data
# ------------------------------------------------------------
risk_data <- data.frame(
  Group = c(
    "Standard risk",
    "High risk\nAffirmative assistance response",
    "High risk\nAssistance status incomplete"
  ),
  Weighted_N = c(54524427, 10185220, 3595659),
  Population_Percent = c(79.8, 14.9, 5.3),
  Mean_Risk_Score = c(0.0368, 0.3129, 0.2755),
  Assistance_Label = c(
    "Affirmative indicator: 33.2%",
    "Assistance item: Yes",
    "No affirmative response; at least one missing item"
  )
)

# Set order of groups
risk_data$Group <- factor(risk_data$Group, levels = risk_data$Group)


# ------------------------------------------------------------
# Labels for the graph
# ------------------------------------------------------------
risk_data$Label <- paste0(
  "Risk: ", percent(risk_data$Mean_Risk_Score, accuracy = 0.1),
  "\n", risk_data$Assistance_Label
)


# ------------------------------------------------------------
# COLORBLIND-SAFE PALETTE (Okabe-Ito)
# ------------------------------------------------------------
# Blue / bluish-green / vermillion: distinguishable under
# deuteranopia, protanopia, and tritanopia, and they also
# separate well in grayscale (varying lightness).
cb_palette <- setNames(
  c("#0072B2", "#009E73", "#D55E00"),
  levels(risk_data$Group)
)


# ------------------------------------------------------------
# Publication-style ggplot
# ------------------------------------------------------------
p <- ggplot(
  risk_data,
  aes(x = Group, y = Mean_Risk_Score, fill = Group)
) +
  
  geom_col(
    width = 0.62,
    show.legend = FALSE,
    color = "grey20",   # thin outline helps in grayscale / B&W printing
    linewidth = 0.6
  ) +
  
  geom_text(
    aes(label = Label),
    vjust = -0.45,
    size = mm(LABEL_PT),
    fontface = "bold",
    lineheight = 1.05,
    color = "grey15"
  ) +
  
  scale_y_continuous(
    labels = percent_format(accuracy = 1),
    limits = c(0, 0.45),                 # headroom so labels never clip
    breaks = seq(0, 0.40, by = 0.10),
    expand = expansion(mult = c(0, 0.01))
  ) +
  
  scale_fill_manual(values = cb_palette) +
  
  labs(
    title = "Risk Stratification and Recorded Assistance Indicators",
    subtitle = "Later-wave evaluation using the survey-weighted 80th-percentile threshold",
    x = NULL,
    y = "Mean Predicted Food-Insufficiency Risk",
    caption = paste0(
      "Sum of person weights in the complete-case evaluation sample: ",
      comma(sum(risk_data$Weighted_N)),
      "\nRecorded Yes responses and incomplete assistance status are shown separately."
    )
  ) +
  
  theme_minimal(base_size = BASE_PT) +
  
  theme(
    # ---- titles -------------------------------------------------
    plot.title = element_text(
      face = "bold",
      size = TITLE_PT,
      margin = margin(b = 10)
    ),
    plot.subtitle = element_text(
      size = SUB_PT,
      color = "grey25",
      margin = margin(b = 26)
    ),
    
    # ---- axes ---------------------------------------------------
    axis.text.x = element_text(
      size = AXIS_X_PT,
      face = "bold",
      color = "grey15",
      margin = margin(t = 14)
    ),
    axis.text.y = element_text(
      size = AXIS_Y_PT,
      color = "grey25"
    ),
    axis.title.y = element_text(
      size = AXIS_T_PT,
      face = "bold",
      margin = margin(r = 16)
    ),
    axis.ticks = element_blank(),
    
    # ---- grid ---------------------------------------------------
    panel.grid.major.x = element_blank(),
    panel.grid.minor   = element_blank(),
    panel.grid.major.y = element_line(color = "grey88", linewidth = 0.6),
    
    # ---- caption -------------------------------------------------
    plot.caption = element_text(
      hjust = 0,
      size = CAP_PT,
      color = "grey35",
      margin = margin(t = 18)
    ),
    
    # ---- margins -------------------------------------------------
    # Big margins keep large text from being cropped on export.
    plot.margin = margin(28, 34, 20, 26)
  ) +
  
  # Lets annotation text overflow the panel without being clipped
  coord_cartesian(clip = "off")


# Display graph
p


# ------------------------------------------------------------
# Save high-resolution figure (poster-ready)
# ------------------------------------------------------------
ggsave(
  filename = "food_insecurity_risk_stratification.png",
  plot = p,
  width = FIG_W,
  height = FIG_H,
  units = "in",
  dpi = FIG_DPI,
  bg = "white"
)

# Vector version (scales to any poster size with no quality loss)
ggsave(
  filename = "food_insecurity_risk_stratification.pdf",
  plot = p,
  width = FIG_W,
  height = FIG_H,
  units = "in",
  bg = "white"
)