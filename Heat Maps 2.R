# Create a Color Pallete, reversed (Blue/Less Frequrent to Red/More Frequent) with 9 colors 

heat_colors_interpolated <- colorRampPalette(
  paletteer::paletteer_d("RColorBrewer::RdBu", n = 9, direction = -1)
)(16)

# Show The Color Scale 

heat_colors_interpolated %>% scales::show_col()

# Filter By Pitcher 

pp1 <- TestTrackMan_2%>%
  filter(Pitcher == "Foster, Larry")

# Create a table for usage % per pitch 

freq <- pp1%>%group_by(Pitcher, TaggedPitchType)%>%tally()
total <- as.numeric(sum(freq$n))
freq$'usage %' <- round((freq$n/total)*100, digits = 0)
freq <- subset(freq, select = -c(n))

# merge main dataset with usage %

pp1 <- merge(pp1, freq)

# Add in parameters for Strikezone / plate 

Left   <- -8.5/12
Right  <-  8.5/12
Bottom <- 18.29/12
Top    <- 44.08/12

# This is to make a 3x3 Strike zone (vertical and horizontal lines in zone)

Width <- (Right - Left) / 3
Height <- (Top - Bottom) / 3

# Replace the :Fastball" with input... to make it reactive 

pp1 <- pp1%>%filter(TaggedPitchType == "Fastball")

ggplot(pp1, mapping = aes(x=PlateLocSide, y = PlateLocHeight))+
  stat_density2d_filled() +
  scale_fill_manual(values = c(heat_colors_interpolated), aesthetics = c("fill", "color")) +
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
  
  xlim(-3,3) + ylim(0,5) + ggtitle(paste("Fastball"), paste(pp1$'usage %', "%")) +
  theme(
    legend.position = "none",
    plot.title = element_text(color = "black", size = 15, face = "bold"),
    axis.title.x = element_blank(),
    axis.title.y = element_blank(),
    panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
    panel.background = element_blank(),
    panel.border = element_rect(color = "black", size = 1.5, fill = NA))