# ------------------------------------------------------   FINAL PROJECT   --------------------------------- 

# Library loading

library(shiny)
library(bslib)
library(tidyverse)
library(ggrepel)
library(png)

# Color Library

#013369 NFL Blue
#D50A0A NFL Red

#1E1E1E Dark Grey
#2E2E2E Lighter Grey

#ED5757 Darker Red

#64B7F6 Blue 
#F94449 Red

#90CBF9 Light Blue
#F3CFCE Light Red
#FFFFDB Light Yellow
#BAED91 Light Green

fluidPage(
  
  # Setting the theme for the shiny app
  
  theme = bs_theme(
    bg = "#1E1E1E",
    fg = "white",
    primary = "#90CBF9",
    secondary = "yellow",
    #success = "red",
    #base_font = font_google("Inter"),
    #code_font = font_google("JetBrains Mono")
  ),
  
  # Title
  
  img(src='nfl-league-logo.png', align = "left", height = 100),
  titlePanel(
             div(
               em("   Combine & NFL Insights"),
               style = "color: white; background-color: #2E2E2E; padding: 20px; border-radius: 5px; 
                        font-size: 50px; font-weight: bold;"
             ),
  ),
  
  tags$div(style = "margin-bottom: 20px;"), # - SPACING -
  
  # Following text
  div(
    h2("Is combine performance a good indicator of future performance in the NFL?"),
    h3("Are there better predictors out there?"),
    style = "color: white; background-color: #2E2E2E; padding: 20px; border-radius: 5px;"
  ),
  
  # What is the combine?
  
  card(layout_columns( 
    card(
      h2("What is the combine?"),
      h4("The NFL Combine is a 3-day annual showcase of the top prospects entering the NFL Draft.
        Scouts and the NFL spend a lot of time and money on the combine to evaluate these players."),
      h4("Prospects participate in drills testing a wide range of athletic skills.
      The athletes' performaces are evaluated by scouts from NFL teams."),
      h4("But is this effort worth it?")
    ),
    #card(
    #  img(src='nfl-combine.jpg', align = "center", height = 300)
    #),
    card(
      img(src='3combineplayers.jpg', align = "center", height = 400)
    ),
    col_widths = c(5, 7)
    )),
  
  tags$div(style = "margin-bottom: 60px;"), # - SPACING -
  
  # Beginning of the plots
  
  page_fillable(
    # ______________________________________________________________________________________________________________
    # BEGINNING
    
    # Row 1: Johnny Plot   -----------------------------------------------------------------------------------------
    h2("What kind of players do we have?"),
    
    tags$div(style = "margin-bottom: 30px;"), # - SPACING -
    
    card(plotOutput(outputId = "johnnyplot2", height = 650)),
    
    
    tags$div(style = "margin-bottom: 80px;"), # - SPACING -
    
    # Row 2: Tarun Plot   ------------------------------------------------------------------------------------------
    h2("How much does \"athleticism\" matter to each position?"),
    
    tags$div(style = "margin-bottom: 30px;"), # - SPACING -
    
    card(plotOutput(outputId = "tarunplot2", height = 650)),
    
    # ______________________________________________________________________________________________________________
    # COMBINE VS COLLEGE PRODUCTION
    
    tags$div(style = "margin-bottom: 80px;"), # - SPACING -
    
    # Tab 1: Tarun's Plots -----------------------------------------------------------------------------------------
    h2("Which is better?"),
    h3(
      span("Combine Athleticism Score ", style = "color: #F3CFCE;"),
      span("vs. ", style = "color: white;"),
      span("College Production Score", style = "color: #FFFFDB;")
    ),
    
    tags$div(style = "margin-bottom: 30px;"), # - SPACING -
    
    navset_tab(
      # Tab 2: Tarun's Plots ----------------------------------------------------------------------------------------
      
      nav_panel("Draft Pick", 
                
                card(
                  # Tarun's two plots for this
                  layout_columns(
                    card(
                        checkboxInput(inputId = "yesRegression3",
                                    label = "Regression Line",
                                    value = FALSE),
                        selectInput(inputId = "desiredPosition1",
                                     label = "Which position would you like to examine?",
                                     choices = c("All", "Wide Receiver", "Cornerback", "Guard", "Tackle", 
                                                 "Defensive Tackle", "Tight End", "Defensive End", 
                                                 "Outside Linebacker",
                                                 "Strong Safety", "Free Safety", "Center"),
                                     selected = "All",
                                     multiple = FALSE)),
                    card(plotOutput(outputId = "tarunplot1a", height = 550)),
                    card(plotOutput(outputId = "tarunplot1b", height = 550)),
                    col_widths = c(2, 5, 5)
                  ) 
                )),
                
    # Tab 2: Sara's Plots -----------------------------------------------------------------------------------------
    
      nav_panel("Percentage of Games Started", 
                  # Sara's two plots for this
                card(
                  layout_columns(
                    card(
                      checkboxInput(inputId = "yesRegression1",
                                    label = "Regression Line",
                                    value = FALSE),
                      selectInput(inputId = "desiredPosition2",
                                  label = "Which position would you like to examine?",
                                  choices = c("All", "Wide Receiver", "Cornerback", "Guard", "Tackle", 
                                              "Defensive Tackle", "Tight End", "Defensive End", 
                                              "Outside Linebacker",
                                              "Strong Safety", "Free Safety", "Center"),
                                  selected = "All",
                                  multiple = FALSE)),
                    card(plotOutput(outputId = "myplot1a", height = 550)),
                    card(plotOutput(outputId = "myplot1b", height = 550)),
                    col_widths = c(2, 5, 5)
                  ) 
                )
              )
    ),
    
    tags$div(style = "margin-bottom: 120px;"), # - SPACING -
    
    # ______________________________________________________________________________________________________________
    # RANDOM COMBINE CHALLENGE + RELATED NFL OUTCOME
    
    h2("4 Combine Metrics + Their Correlation With Specific NFL Outcomes"),
    
    tags$div(style = "margin-bottom: 20px;"), # - SPACING -
    
    navset_tab(
      # Sara Plot: 3 Cone Time vs Target Percentage --------------------------------------------------------------
      nav_panel("3 Cone Time", 
                card(
                  layout_columns(
                    # Photos
                    card(img(src='3conedrill.jpeg', align = "left", height = 240),
                         img(src='3conecombine.jpg', align = "left", height = 180),
                         img(src='overheadview.jpg', align = "left", height = 180),
                         ),
                    # Plot
                    card(
                      checkboxInput(inputId = "yesRegression2",
                                    label = "Regression Line",
                                    value = FALSE), 
                      plotOutput(outputId = "myplot2", height = 600)
                    ),
                    col_widths = c(4, 8)
                  ),
                )
      ),
      
      # Johnny Plot: 40 yard time vs top speed in games ----------------------------------------------------------
      nav_panel("40 Yard Time", 
                card(
                  layout_columns(
                    # Photos
                    card(img(src='40guy.jpg', align = "left", height = 650),
                    ),
                    # Plot
                    card(
                      plotOutput(outputId = "johnnyplot1", height = 650)
                    ),
                    col_widths = c(4, 8)
                  ),
                )
      ),
      
      # Ron Plot: 10 Yard Split Time -----------------------------------------------------------------------------
      nav_panel("10 Yard Split Time", 
                card(
                  layout_columns(
                    # Photos
                    card(img(src='prunningqb.jpg', align = "left", height = 300),
                         img(src='sackingqb.jpg', align = "left", height = 300),
                    ),
                    # Plot
                    card(
                      checkboxInput(inputId = "ronRegression2",
                                    label = "Regression Line",
                                    value = FALSE
                      ),
                      plotOutput("ronplot2", height = 600)   
                    ),
                    col_widths = c(4, 8)
                  ),
                )
      ),
      
      # Ron Plot: Bench Press Performance ------------------------------------------------------------------------
      nav_panel("Bench Press Performance", 
                card(
                  layout_columns(
                    # Photos
                    card(img(src='benchpress.jpeg', align = "left", height = 300),
                         img(src='passprotection2.jpg', align = "left", height = 300),
                    ),
                    # Plot
                    card(
                      checkboxInput(inputId = "ronRegression1",
                                    label = "Regression Line",
                                    value = FALSE
                      ),
                      plotOutput("ronplot1", height = 600)   
                    ),
                    col_widths = c(4, 8)
                  ),
                )
      ),
  
  # ______________________________________________________________________________________________________________
  ),
  
  tags$div(style = "margin-bottom: 60px;"), # - SPACING -
  
  # Conclusion
  
  div(
    h2("What's the verdict?"),
    h3("Performance in the combine, on its own, isn't that great at predicting future NFL success."), 
    h3("Other metrics, like college production scores, could be more reliable."),
    style = "color: white; background-color: #2E2E2E; padding: 20px; border-radius: 5px;"
  ),
  
  # Credits
  # I did the work in Shiny and had a hand in editing and unifying all the plots used
        
  tags$div(style = "margin-bottom: 40px;"), # - SPACING -
  p("Sara Thomas, Johnny Kress, Tarun Ganesh, Ron Bhattacharya"),
  tags$div(style = "margin-bottom: 40px;"), # - SPACING -
  
  )
)