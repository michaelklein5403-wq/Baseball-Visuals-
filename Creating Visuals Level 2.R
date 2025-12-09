
library(ggpubr)

# Loaind Data 
TestTrackMan_2 <- fread("C:/Users/hocke/Downloads/TestTrackMan2.csv")

TestTrackMan_2 <- subset(TestTrackMan_2, select = -c(V1))

# Filtering Data only by Column Value -- Pitcher Name 

unique(TestTrackMan_2$Pitcher)

library(dplyr)
library(ggplot2)

# Filter for Larry
Larry <- TestTrackMan_2 %>%
  filter(Pitcher == "Foster, Larry")

# Strike zone dimensions
Left   <- -8.5/12
Right  <-  8.5/12
Bottom <- 18.29/12
Top    <- 44.08/12

Width  <- (Right - Left) / 3
Height <- (Top - Bottom) / 3

# Save LARRY plot as an object
LarryPlot <- ggplot(Larry, aes(x = PlateLocSide, y = PlateLocHeight)) +
  geom_point(aes(color = TaggedPitchType), size = 3) +
  scale_color_manual(values = c(
    ChangeUp = "blue", Fastball = "black",
    Slider = "orange", Curveball = "red",
    Cutter = "green", Sinker = "grey",
    Splitter = "purple"
  )) +
  
  # Outer strike zone
  geom_segment(x = Left, y = Bottom, xend = Right, yend = Bottom) +
  geom_segment(x = Left, y = Top, xend = Right, yend = Top) +
  geom_segment(x = Left, y = Bottom, xend = Left, yend = Top) +
  geom_segment(x = Right, y = Bottom, xend = Right, yend = Top) +
  
  # Horizontal thirds
  geom_segment(x = Left, y = Bottom + Height, xend = Right, yend = Bottom + Height) +
  geom_segment(x = Left, y = Top - Height, xend = Right, yend = Top - Height) +
  
  # Vertical thirds
  geom_segment(x = Left + Width, y = Bottom, xend = Left + Width, yend = Top) +
  geom_segment(x = Right - Width, y = Bottom, xend = Right - Width, yend = Top) +
  
  # Home plate
  geom_segment(x = Left, y = 0, xend = Right, yend = 0) +
  geom_segment(x = Left, y = 0, xend = Left, yend = 4.25/12) +
  geom_segment(x = Left, y = 4.25/12, xend = 0, yend = 8.5/12) +
  geom_segment(x = Right, y = 4.25/12, xend = Right, yend = 0) +
  geom_segment(x = 0, y = 8.5/12, xend = Right, yend = 4.25/12) +
  
  theme(
    plot.title = element_text(hjust = 0.5),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.background = element_blank()
  ) +
  
  xlim(-2.5, 2.5) +
  ylim(-.5, 5) +
  ggtitle("Larry")

# Filter for Carson 
Carson <- TestTrackMan_2 %>%
  filter(Pitcher == "Sentz, Carson")

# Reuse the same strike zone dimensions from above:
# Left, Right, Bottom, Top, Width, Height

# Save CARSON plot as an object
CarsonPlot <- ggplot(Carson, aes(x = PlateLocSide, y = PlateLocHeight)) +
  geom_point(aes(color = TaggedPitchType), size = 3) +
  scale_color_manual(values = c(
    ChangeUp = "blue", Fastball = "black",
    Slider = "orange", Curveball = "red",
    Cutter = "green", Sinker = "grey",
    Splitter = "purple"
  )) +
  
  # Outer strike zone
  geom_segment(x = Left, y = Bottom, xend = Right, yend = Bottom) +
  geom_segment(x = Left, y = Top, xend = Right, yend = Top) +
  geom_segment(x = Left, y = Bottom, xend = Left, yend = Top) +
  geom_segment(x = Right, y = Bottom, xend = Right, yend = Top) +
  
  # Horizontal thirds
  geom_segment(x = Left, y = Bottom + Height, xend = Right, yend = Bottom + Height) +
  geom_segment(x = Left, y = Top - Height, xend = Right, yend = Top - Height) +
  
  # Vertical thirds
  geom_segment(x = Left + Width, y = Bottom, xend = Left + Width, yend = Top) +
  geom_segment(x = Right - Width, y = Bottom, xend = Right - Width, yend = Top) +
  
  # Home plate
  geom_segment(x = Left, y = 0, xend = Right, yend = 0) +
  geom_segment(x = Left, y = 0, xend = Left, yend = 4.25/12) +
  geom_segment(x = Left, y = 4.25/12, xend = 0, yend = 8.5/12) +
  geom_segment(x = Right, y = 4.25/12, xend = Right, yend = 0) +
  geom_segment(x = 0, y = 8.5/12, xend = Right, yend = 4.25/12) +
  
  theme(
    plot.title = element_text(hjust = 0.5),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.background = element_blank()
  ) +
  
  xlim(-2.5, 2.5) +
  ylim(-.5, 5) +
  ggtitle("Carson")


ggarrange(LarryPlot, CarsonPlot, ncol = 2, nrow = 1)



 
 