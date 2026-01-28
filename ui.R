# ui.R

library(shiny)
library(shinyWidgets)
library(ggplot2)
library(readr)
#library(baseballr)
library(dplyr)
library(readr)
library(plotly)
library(ggiraph)
library(rsconnect)

batter <- read_csv("WSH_Batter_2019_Full.csv")

ui <- fluidPage(
  
  # Application title
  titlePanel("Washington Nationals 2019 Season"),
  
  sidebarLayout(
    sidebarPanel(
      sliderInput("date_range", "Date Range:",
                  min = as.Date("2019-03-01"),
                  max = as.Date("2019-10-31"),
                  value = c(as.Date("2019-03-10"), as.Date("2019-10-31")),
                  timeFormat = "%Y-%m-%d"),
      pickerInput("player_filter", "Player:",
                  choices = c("All", unique(batter$player_name)),
                  selected = "All",
                  options = list(`actions-box` = TRUE)),  # Add this for "Select All" option
      
      pickerInput("game_phase_filter", "Game Phase:",
                  choices = c("1-3 Innings", "4-6 Innings", "7-8 Innings","9 Innings", "Extra Innings"),
                  selected = c("1-3 Innings", "4-6 Innings", "7-8 Innings","9 Innings", "Extra Innings"),
                  multiple = TRUE),
      pickerInput("situation_filter", "Situation:",
                  choices = c("Bases Empty", "Runner on First", "Scoring Position", "Bases Loaded"),
                  selected = c("Bases Empty", "Runner on First", "Scoring Position", "Bases Loaded"),
                  multiple = TRUE),
      pickerInput("events_filter", "Events:",
                  choices = c("Out", "Single","Double","Advancements", "Home Run" ,"Other", "Triple"),
                  selected = c("Out", "Single","Double","Advancements", "Home Run" ,"Other", "Triple"),
                  multiple = TRUE),
      pickerInput("scenario_filter", "Scenario:",
                  choices = c("Behind by 1-3", "Behind by 4-6", "Tie","Behind by 7+","Lead by 1-3","Lead by 4-6","Lead by 7+"),
                  selected = c("Behind by 1-3", "Behind by 4-6", "Tie","Behind by 7+","Lead by 1-3","Lead by 4-6","Lead by 7+"),
                  multiple = TRUE),
      selectInput("y_axis_var", "Select Outcome Stats:",
                  choices = c("avg_BA", "avg_woba", "avg_iso", "avg_hard_hit_pct"),
                  selected = "avg_BA")
    ),
    
    mainPanel(
      tabsetPanel(
        tabPanel("Spray Chart", plotOutput("spray_chart", width = "100%", height = "800px")),
        tabPanel("Launch Speed vs Angle", plotOutput("launch_chart", width = "100%", height = "800px")),
        tabPanel("Bat Direction", plotOutput("direction_chart", width = "100%", height = "800px")),
        tabPanel("Pitch Type", plotlyOutput("monthly_performance", width = "100%", height = "500px")),
        tabPanel("Plate Discipline", plotlyOutput("performance_over_time", width = "100%", height = "500px"))
      )
    )
  )
)
