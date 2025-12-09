# Load Data 
TestTrackMan_2 <- fread("C:/Users/hocke/Downloads/TestTrackMan2.csv")

#Line Graph - Velo Per Pitch; by Pitcher, TaggedPitchType

TestTrackMan_2%>%
  filter(Pitcher == "Foster, Larry") %>%
  ggplot(TestTrackMan_2, mapping = aes(x=PitchNo, y = RelSpeed, colour = TaggedPitchType))+
  geom_line() + geom_point() +
  scale_color_manual(values = c(ChangeUp = "blue", Fastball = "black",
                                Slider = "orange", Curveball = "red",
                                Cutter = "green", Sinker = "grey",
                                Splitter = "purple")) +
  
ggtitle("Velocity / Pitch") +
  xlab("Pitch") + ylab("Velocity") + theme(
    plot.title = element_text(color = "black", size = 15, face = "bold", hjust = 0.5), 
    axis.title.x = element_text(color = "black", size = 13, face = "bold"),
    axis.title.y = element_text(color = "black", size = 13, face="bold"),
    panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
    panel.background = element_blank())+
      geom_hline(yintercept = seq(from=70, to=100, by=5))