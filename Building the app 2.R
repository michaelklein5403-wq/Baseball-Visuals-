library(shiny)
library(ggplot2)
library(plyr)
library(dplyr)
library(devtools)
library(DT)
library(ggrepel)
library(ggthemes)
library(gridExtra)
library(janitor)
library(plotly)
library(stringr)
library(tidyr)
library(tidyselect)
library(tidyverse)
library(data.table)
library(reactable)
library(ggpubr)
library(paletteer) # Added for color palette

# --- Data Loading and Prep ---
# NOTE: Ensure the file path and file exist on your system!
TestTrackMan_2 <- fread("C:/Users/hocke/Downloads/TestTrackMan2.csv")
TestTrackMan_2 <- subset(TestTrackMan_2, select = -c(V1))
TestTrackMan_2$Date <- as.Date(TestTrackMan_2$Date, format = "%m/%d/%Y")

# --- UI (User Interface) ---
ui <- navbarPage(
  "Title of App",
  theme = "flatly",
  
  # ======================================================
  # MAIN TAB — PLAYERS
  # ======================================================
  tabPanel(
    "Players",
    
    tabsetPanel(
      
      # ------------------------------------------
      # SUB-TAB 1 — PITCHERS (Original Content)
      # ------------------------------------------
      tabPanel(
        "Pitchers",
        
        sidebarLayout(
          
          sidebarPanel(
            
            selectInput(
              "Team", 
              label = "Choose Team",
              choices = levels(as.factor(TestTrackMan_2$PitcherTeam))
            ),
            
            selectInput(
              "Pitcher", 
              label = "Choose Pitcher",
              choices = levels(as.factor(TestTrackMan_2$Pitcher))
            ),
            
            dateRangeInput(
              "Date", 
              label = "Choose Date Range",
              start = min(TestTrackMan_2$Date),
              end   = max(TestTrackMan_2$Date),
              min   = min(TestTrackMan_2$Date),
              max   = max(TestTrackMan_2$Date),
              format = "yyyy-mm-dd",
              separator = "to"
            ),
            
            # Multi-select input for Percentiles
            checkboxGroupInput(
              "Pitch", 
              label = "Choose Pitch Type(s) for Percentiles",
              choices = levels(as.factor(TestTrackMan_2$TaggedPitchType))
            ),
            
            width = 2
          ),
          
          mainPanel(
            fluidRow(plotOutput("Percentiles")),
            br(),br(),br(),br(),br(),
            fluidRow(DTOutput("Percentiles_Data")),
            br(),br(),br(),br(),br(),
            fluidRow(plotOutput("Velo_Chart")),
            br(),br(),br(),br(),br(),
            fluidRow(plotOutput("Strike_Zone")),
            
          )
        )
      ), # <--- COMMA ADDED HERE to separate tabPanels
      
      # ------------------------------------------
      # SUB-TAB 2 — HEAT MAPS (New Content)
      # ------------------------------------------
      tabPanel(
        "Heat Maps",
        
        sidebarLayout(
          
          sidebarPanel(
            
            # Reusing the inputs for consistency (these will be dynamically updated)
            selectInput(
              "Team_HM", 
              label = "Choose Team",
              choices = levels(as.factor(TestTrackMan_2$PitcherTeam))
            ),
            
            selectInput(
              "Pitcher_HM", 
              label = "Choose Pitcher",
              choices = levels(as.factor(TestTrackMan_2$Pitcher))
            ),
            
            dateRangeInput(
              "Date_HM", 
              label = "Choose Date Range",
              start = min(TestTrackMan_2$Date),
              end   = max(TestTrackMan_2$Date),
              min   = min(TestTrackMan_2$Date),
              max   = max(TestTrackMan_2$Date),
              format = "yyyy-mm-dd",
              separator = "to"
            ),
            
            # Single-select input for Heat Map
            selectInput(
              "HeatMap_Pitch",
              label = "Choose Single Pitch for Heat Map",
              choices = levels(as.factor(TestTrackMan_2$TaggedPitchType))
            ),
            
            width = 2
          ),
          
          mainPanel(
            h3("Pitch Density and Usage"),
            plotOutput("PitchHeatMap")
          )
        )
      )
      
    ) 
  ) 
)


# --- SERVER LOGIC ---
server <- function(input, output, session) {
  
  # --- Input Reactions: Pitchers Tab (updates inputs in both tabs since IDs match) ---
  
  # Pitchers Based on Team 
  # Note: The original had multiple observeEvents updating the same inputs.
  # We consolidate them for better performance and clarity.
  observeEvent(
    input$Team,
    {
      # Update Pitcher input in the main Pitchers tab
      updateSelectInput(session,
                        "Pitcher", "Choose Pitcher",
                        choices = levels(factor(filter(TestTrackMan_2,
                                                       PitcherTeam == isolate(input$Team))$Pitcher)))
      # Update Pitcher input in the Heat Maps tab
      updateSelectInput(session,
                        "Pitcher_HM", "Choose Pitcher",
                        choices = levels(factor(filter(TestTrackMan_2,
                                                       PitcherTeam == isolate(input$Team))$Pitcher)))
    })
  
  # Date Range Based on when Pitcher Threw 
  observeEvent(
    input$Pitcher,
    updateDateRangeInput(session,
                         "Date", "Choose Date Range",
                         start = min(TestTrackMan_2$Date),
                         end = max(TestTrackMan_2$Date)))
  
  # Pitch Types Based on Pitcher (Updates the multi-select input)
  observeEvent(
    input$Pitcher,
    updateCheckboxGroupInput(session,
                             "Pitch", "Choose Pitch Type(s) for Percentiles",
                             choices = levels(factor(filter(TestTrackMan_2,
                                                            Pitcher == isolate(input$Pitcher))$TaggedPitchType))))
  
  # Pitch Types Based on Pitcher (Updates the single-select input for the Heat Map)
  observeEvent(
    input$Pitcher,
    updateSelectInput(session,
                      "HeatMap_Pitch", "Choose Single Pitch for Heat Map",
                      choices = levels(factor(filter(TestTrackMan_2,
                                                     Pitcher == isolate(input$Pitcher))$TaggedPitchType))))
  
  
  # --- Outputs: Percentiles Plot ---
  output$Percentiles <- renderPlot({
    
    # Ensure data is in data.table format
    TestTrackMan_2_dt <- as.data.table(TestTrackMan_2)
    
    # 1. Calculate Max Velo and Max Spin for all Pitcher/PitchType combinations
    Tm_Percentiles <- TestTrackMan_2_dt[, .(
      MaxVelo = max(RelSpeed, na.rm = TRUE),
      MaxSpin = max(SpinRate, na.rm = TRUE)),
      by=.(Pitcher, TaggedPitchType)]
    
    # Rounding
    Tm_Percentiles$MaxVelo <- round(Tm_Percentiles$MaxVelo, digits = 1)
    Tm_Percentiles$MaxSpin <- round(Tm_Percentiles$MaxSpin, digits = 0)
    
    # 2. Generalize Ranking and Percentile Calculation for ALL Pitch Types
    
    # Calculate Rank and Percentile for Max Velo (GROUPED by PitchType)
    Tm_Percentiles <- Tm_Percentiles %>%
      dplyr::group_by(TaggedPitchType) %>%
      dplyr::mutate(
        MaxVelo_ranking = rank(desc(MaxVelo), ties.method = "min"),
        MaxVelo_percentile = round((1 - (MaxVelo_ranking / max(MaxVelo_ranking, na.rm = TRUE))) * 100, 0)
      ) %>%
      dplyr::ungroup()
    
    # Calculate Rank and Percentile for Max Spin (GROUPED by PitchType)
    Tm_Percentiles <- Tm_Percentiles %>%
      dplyr::group_by(TaggedPitchType) %>%
      dplyr::mutate(
        MaxSpin_ranking = rank(desc(MaxSpin), ties.method = "min"),
        MaxSpin_percentile = round((1 - (MaxSpin_ranking / max(MaxSpin_ranking, na.rm = TRUE))) * 100, 0)
      ) %>%
      dplyr::ungroup()
    
    # Filter Tm_Percentiles to only include the selected pitcher
    Pitcher_Data <- Tm_Percentiles %>%
      dplyr::filter(Pitcher == input$Pitcher)
    
    
    # Define the exact column order required for successful rbind
    Target_Cols <- c("Pitcher", "TaggedPitchType", "MaxVelo", "MaxSpin", 
                     "MaxVelo_percentile", "MaxVelo_ranking", 
                     "MaxSpin_percentile", "MaxSpin_ranking")
    
    Pitcher_Data <- Pitcher_Data[, Target_Cols]
    
    # 3. Add High and Low Dummy Data (for color scale and axis limits)
    selected_pitches <- unique(Pitcher_Data$TaggedPitchType)
    
    All_Data_Low <- data.frame(
      Pitcher = input$Pitcher,
      TaggedPitchType = selected_pitches,
      MaxVelo = 0, MaxSpin = 0,
      MaxVelo_percentile = -5, MaxVelo_ranking = 20,
      MaxSpin_percentile = -5, MaxSpin_ranking = 20
    )
    
    All_Data_High <- data.frame(
      Pitcher = input$Pitcher,
      TaggedPitchType = selected_pitches,
      MaxVelo = 100, MaxSpin = 100,
      MaxVelo_percentile = 105, MaxVelo_ranking = 1,
      MaxSpin_percentile = 105, MaxSpin_ranking = 1
    )
    
    LowHigh <- rbind(All_Data_Low, All_Data_High)
    Plot_Data <- rbind(Pitcher_Data, LowHigh)
    
    # 4. Filter Plot Data based on selected input$Pitch (PITCH TYPE)
    pitches_to_plot <- c(input$Pitch, "High", "Low")
    Plot_Data_Filtered <- Plot_Data %>%
      dplyr::filter(TaggedPitchType %in% pitches_to_plot)
    
    # 5. Create Plots (Max Velo and Max Spin)
    Plot_Data_Filtered$TaggedPitchType <- factor(Plot_Data_Filtered$TaggedPitchType, 
                                                 levels = c("High", input$Pitch, "Low"))
    
    # Max Velo Plot (Plotting code omitted for brevity, but remains as you wrote it)
    MaxVelo <- Plot_Data_Filtered %>%
      ggplot(mapping = aes(x= MaxVelo_percentile, y= TaggedPitchType, fill = MaxVelo_percentile)) +
      geom_segment(aes(x = 0, xend = 100, y = TaggedPitchType, yend = TaggedPitchType), color = "#9b9b9b", size = 1) +
      geom_point(aes(x = 0, y = TaggedPitchType), color = "#9b9b9b", size = 5)+
      geom_point(aes(x = 50, y = TaggedPitchType), color = "#9b9b9b", size = 5) +
      geom_point(aes(x = 100, y = TaggedPitchType), color = "#9b9b9b", size = 5) +
      geom_point(data = Plot_Data_Filtered %>% filter(!TaggedPitchType %in% c("High", "Low")), pch = 21, color = "black", size = 10) +
      geom_text(data = Plot_Data_Filtered %>% filter(!TaggedPitchType %in% c("High", "Low")), aes(label=MaxVelo_percentile), hjust=.5, vjust=.4, color = "white", size = 5) +
      ggtitle("Max Velo Percentile") + xlim(0, 100) + xlab("") + ylab("") + 
      scale_fill_gradient2(midpoint = 50, low = "#CC0000", mid = "#ffffff", high = "#2952a3", na.value = "grey50") +
      theme_void() + 
      theme(plot.title = element_text(color = "black", size = 15, face = "italic", hjust = 0.5), axis.text.y = element_text(size = 12, face = "italic", colour = "black"), legend.position = "none")
    
    # Max Spin Plot (Plotting code omitted for brevity, but remains as you wrote it)
    MaxSpin<- Plot_Data_Filtered %>%
      ggplot(mapping = aes(x= MaxSpin_percentile, y= TaggedPitchType, fill = MaxSpin_percentile)) +
      geom_segment(aes(x = 0, xend = 100, y = TaggedPitchType, yend = TaggedPitchType), color = "#9b9b9b", size = 1) +
      geom_point(aes(x = 0, y = TaggedPitchType), color = "#9b9b9b", size = 5) + geom_point(aes(x = 50, y = TaggedPitchType), color = "#9b9b9b", size = 5) + geom_point(aes(x = 100, y = TaggedPitchType), color = "#9b9b9b", size = 5) +
      geom_point(data = Plot_Data_Filtered %>% filter(!TaggedPitchType %in% c("High", "Low")), pch = 21, color = "black", size = 10) +
      geom_text(data = Plot_Data_Filtered %>% filter(!TaggedPitchType %in% c("High", "Low")), aes(label=MaxSpin_percentile), hjust=.5, vjust=.4, color = "white", size = 5) +
      ggtitle("Max Spin Percentile") + xlim(0, 100) + xlab("") + ylab("") + 
      scale_fill_gradient2(midpoint = 50, low = "#CC0000", mid = "#ffffff", high = "#2952a3", na.value = "grey50") +
      theme_void() + 
      theme(plot.title = element_text(color = "black", size = 15, face = "italic", hjust = 0.5), axis.text.y = element_blank(), legend.position = "none")
    
    # Arrange the plots side-by-side
    ggarrange(MaxVelo, MaxSpin ,nrow = 1, ncol = 2)
  }) 
  
  # --- Outputs: Heat Map Plot ---
  output$PitchHeatMap <- renderPlot({
    
    # Create a Color Pallete
    heat_colors_interpolated <- colorRampPalette(
      paletteer::paletteer_d("RColorBrewer::RdBu", n = 9, direction = -1)
    )(16)
    
    # Filter By Pitcher (uses Pitcher_HM input from Heat Maps sidebar)
    pp1 <- TestTrackMan_2 %>%
      filter(Pitcher == input$Pitcher_HM) 
    
    # Create a table for usage % per pitch
    freq <- pp1 %>% group_by(Pitcher, TaggedPitchType) %>% tally()
    total <- as.numeric(sum(freq$n))
    freq$'usage %' <- round((freq$n / total) * 100, digits = 0)
    freq <- subset(freq, select = -c(n))
    
    # merge main dataset with usage %
    pp1 <- merge(pp1, freq)
    
    # Add in parameters for Strikezone / plate
    Left   <- -8.5/12
    Right  <-  8.5/12
    Bottom <- 18.29/12
    Top    <- 44.08/12
    Width <- (Right - Left) / 3
    Height <- (Top - Bottom) / 3
    
    # Filter by the reactive pitch type input
    pp1 <- pp1 %>% filter(TaggedPitchType == input$HeatMap_Pitch) 
    
    # Extract the usage % for the currently selected pitch for the title
    current_usage_pct <- unique(pp1$'usage %')
    
    if(length(current_usage_pct) == 0) {
      current_usage_label <- "N/A"
    } else {
      current_usage_label <- paste0(current_usage_pct[1], "%")
    }
    
    # Generate the ggplot heat map
    ggplot(pp1, mapping = aes(x=PlateLocSide, y = PlateLocHeight)) +
      stat_density2d_filled() +
      scale_fill_manual(values = c(heat_colors_interpolated), aesthetics = c("fill", "color")) +
      
      # Strike zone and plate geometry... (Added back for completeness)
      geom_segment(x = Left, y = Bottom, xend = Right, yend = Bottom) +
      geom_segment(x = Left, y = Top, xend = Right, yend = Top) +
      geom_segment(x = Left, y = Bottom, xend = Left, yend = Top) +
      geom_segment(x = Right, y = Bottom, xend = Right, yend = Top) +
      geom_segment(x = Left, y = Bottom + Height, xend = Right, yend = Bottom + Height) +
      geom_segment(x = Left, y = Top - Height, xend = Right, yend = Top - Height) +
      geom_segment(x = Left + Width, y = Bottom, xend = Left + Width, yend = Top) +
      geom_segment(x = Right - Width, y = Bottom, xend = Right - Width, yend = Top) +
      geom_segment(x = Left, y = 0, xend = Right, yend = 0) +
      geom_segment(x = Left, y = 0, xend = Left, yend = 4.25/12) +
      geom_segment(x = Left, y = 4.25/12, xend = 0, yend = 8.5/12) +
      geom_segment(x = Right, y = 4.25/12, xend = Right, yend = 0) +
      geom_segment(x = 0, y = 8.5/12, xend = Right, yend = 4.25/12) +
      
      # Styling and Titles
      xlim(-3,3) + ylim(0,5) + 
      ggtitle(paste(input$HeatMap_Pitch), current_usage_label) + 
      theme(
        legend.position = "none",
        plot.title = element_text(color = "black", size = 15, face = "bold"),
        axis.title.x = element_blank(),
        axis.title.y = element_blank(),
        panel.grid.major = element_blank(), panel.grid.minor = element_blank(),
        panel.background = element_blank(),
        panel.border = element_rect(color = "black", size = 1.5, fill = NA))
  })
}

# --- Run the App ---
shinyApp(ui = ui, server = server)

