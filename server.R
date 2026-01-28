# server.R

library(rsconnect)
library(shinyWidgets)
library(shiny)
library(ggplot2)
library(readr)
#library(baseballr)
library(dplyr)
library(plotly)
library(gridExtra)
library(ggiraph)
library(readr)
library(tidyr)

server <- function(input, output) {
  
  # 載入資料 (與 Rmd 相同)
  batter <- read_csv("WSH_Batter_2019_Full.csv")
  batter <- batter %>%
    mutate(month = format(as.Date(game_date), "%Y-%m"))
  
  # 定義 geom_spray 函數 (與 Rmd 相同)
  geom_spray <- function() {
    list(
      geom_curve(x = 33, xend = 223, y = -100, yend = -100, curvature = -.65),
      geom_segment(x = 128, xend = 33, y = -208, yend = -100),
      geom_segment(x = 128, xend = 223, yend = -100, y = -208),
      geom_curve(x = 83, xend = 173, y = -155, yend = -156, curvature = -.65, linetype = "dotted"),
      coord_fixed(),
      scale_x_continuous(NULL, limits = c(25, 225)),
      scale_y_continuous(NULL, limits = c(-225, -25))
    )
  }
  
  # 資料處理 (與 Rmd 相同，但使用 reactive 表達式)
  batter_events <- reactive({
    batter %>%
      filter(!is.na(events)) %>%
      mutate(
        situation = case_when(
          is.na(on_1b) & is.na(on_2b) & is.na(on_3b) ~ "Bases Empty",
          !is.na(on_1b) & is.na(on_2b) & is.na(on_3b) ~ "Runner on First",
          !is.na(on_1b) & !is.na(on_2b) & !is.na(on_3b) ~ "Bases Loaded",
          (!is.na(on_2b) | !is.na(on_3b)) ~ "Scoring Position",
          TRUE ~ "Other"
        ),
        game_phase = case_when(
          inning %in% 1:3 ~ "1-3 Innings",
          inning %in% 4:6 ~ "4-6 Innings",
          inning %in% 7:8 ~ "7-8 Innings",
          inning %in% 9:9 ~ "9 Innings",
          inning > 9 ~ "Extra Innings",
          TRUE ~ "Unknown"
        ),
        count = paste(balls, strikes, sep = "-"),
        hard_hit = ifelse(launch_speed >= 95, "Hard Hit", "No")
      ) %>%
      select(player_name, stand, game_date, month, events, bb_type, count, situation, outs_when_up, game_phase,
             bat_score_diff, pitch_name, hc_x, hc_y, launch_speed, launch_angle,hard_hit, woba_value, iso_value, delta_run_exp, delta_home_win_exp) %>%
      # 計算 Spray Angle
      #filter(!is.na(hc_x) & !is.na(hc_y) & hc_y < 210) %>%
      mutate(
        dx = hc_x - 130,
        dy = -hc_y - (-210),
        original_spray_angle = atan(dy/dx) * 180/pi,
        spray_angle = ifelse(
          original_spray_angle < 0,
          -(90 - abs(original_spray_angle)),
          90 - abs(original_spray_angle)
        ),
        bat_location = case_when(
          spray_angle <= -30 ~ "Left",
          spray_angle > -30 & spray_angle <= -15 ~ "Left-Center",
          spray_angle > -15 & spray_angle <= 0 ~ "Center-Left",
          spray_angle > 0 & spray_angle <= 15 ~ "Center-Right",
          spray_angle > 15 & spray_angle <= 30 ~ "Right-Center",
          spray_angle > 30 ~ "Right"
        ),
        bat_direction = case_when(
          stand == "L" & bat_location %in% c("Right", "Right-Center") ~ "Pull",
          stand == "L" & bat_location %in% c("Left", "Left-Center") ~ "Opposite",
          stand == "R" & bat_location %in% c("Left", "Left-Center") ~ "Pull",
          stand == "R" & bat_location %in% c("Right", "Right-Center") ~ "Opposite",
          bat_location %in% c("Center-Right", "Center-Left") ~ "Center"
        )
      ) %>%
      select(-dx, -dy, -original_spray_angle) %>%
      mutate(
        event_type = case_when(
          events == "single" ~ "Single",
          events == "double" ~ "Double",
          events == "triple" ~ "Triple",
          events == "home_run" ~ "Home Run",
          events %in% c("strikeout", "field_out", "force_out", "strikeout_double_play", "double_play",
                        "sac_fly_double_play", "grounded_into_double_play", "fielders_choice_out") ~ "Out",
          events %in% c("sac_fly", "sac_bunt", "hit_by_pitch", "walk","truncated_pa") ~ "Advancements",
          events %in% c("field_error", "fielders_choice") ~ "Other",
          TRUE ~ "Unknown"
        )
      ) %>%
      mutate(
        scenario = case_when(
          bat_score_diff == 0 ~ "Tie",
          bat_score_diff > 0 & bat_score_diff <= 3 ~ "Lead by 1-3",
          bat_score_diff > 3 & bat_score_diff <= 6 ~ "Lead by 4-6",
          bat_score_diff > 6 ~ "Lead by 7+",
          bat_score_diff < 0 & bat_score_diff >= -3 ~ "Behind by 1-3",
          bat_score_diff < -3 & bat_score_diff >= -6 ~ "Behind by 4-6",
          bat_score_diff < -6 ~ "Behind by 7+"
        )
      ) %>%
      mutate(
        is_hit = case_when(
          event_type %in% c("Single", "Double", "Triple", "Home Run") ~ 1,
          TRUE ~ 0
        ),
        is_at_bat = case_when(
          event_type %in% c("Advancements") ~ 1,
          TRUE ~ 1
        )
      )
  })
  
  # 根據使用者輸入篩選資料 (使用 reactive 表達式)
  filtered_batter_events <- reactive({
    data <- batter_events() %>%
      filter(
        game_date >= input$date_range[1] & game_date <= input$date_range[2],
        game_phase %in% input$game_phase_filter,
        situation %in% input$situation_filter,
        event_type %in% input$events_filter,
        scenario %in% input$scenario_filter
      )
    
    # 篩選球員
    if (!("All" %in% input$player_filter)) {
      data <- data %>% filter(player_name %in% input$player_filter)
    }
    
    data
  })
  
  # 計算每個球種、每月的數據 (使用 reactive 表達式)
  pitch_month_summary <- reactive({
    filtered_batter_events() %>%
      group_by(pitch_name, month) %>%
      summarise(
        counts = n(),
        total_hits = sum(is_hit),
        total_at_bats = sum(is_at_bat),
        avg_BA = ifelse(total_at_bats > 0, total_hits / total_at_bats, NA),
        avg_woba = mean(woba_value, na.rm = TRUE),
        avg_iso = mean(iso_value, na.rm = TRUE),
        avg_hard_hit_pct = mean(hard_hit == "Hard Hit", na.rm = TRUE),
        .groups = 'drop'
      ) %>%
      mutate(
        hover_text = paste(
          "Pitch Type:", pitch_name, "<br>",
          "Month:", month, "<br>",
          "Count:", counts, "<br>",
          "Avg BA:", round(avg_BA, 3), "<br>",
          "Avg Hard Hit%:", round(avg_hard_hit_pct, 1), "<br>",
          "Avg wOBA:", round(avg_woba, 3), "<br>",
          "Avg ISO:", round(avg_iso, 3)
        )
      )
  })
  
  # 按 count 和 hard_hit 分組 (使用 reactive 表達式)
  count_summary <- reactive({
    filtered_batter_events() %>%
      group_by(count, month) %>%
      summarise(
        counts = n(),
        total_hits = sum(is_hit),
        total_at_bats = sum(is_at_bat),
        avg_BA = ifelse(total_at_bats > 0, total_hits / total_at_bats, NA),
        avg_woba = mean(woba_value, na.rm = TRUE),
        avg_iso = mean(iso_value, na.rm = TRUE),
        avg_hard_hit_pct = mean(hard_hit == "Hard Hit", na.rm = TRUE)
      ) %>%
      mutate(
        hover_text = paste(
          "Pitch Counts:", count, "<br>",
          "Month:", month, "<br>",
          "Numbers:", counts, "<br>",
          "Avg BA:", round(avg_BA, 3), "<br>",
          "Avg Hard Hit%:", round(avg_hard_hit_pct, 1), "<br>",
          "Avg wOBA:", round(avg_woba, 3), "<br>",
          "Avg ISO:", round(avg_iso, 3)
        )
      ) %>%
      ungroup()
  })
  
  # 繪製圖表 (使用 renderPlot 和 renderPlotly)
  output$spray_chart <- renderPlot({
    
    
    p1 <- ggplot(filtered_batter_events(), aes(x = hc_x, y = -hc_y, color = pitch_name)) +
      geom_spray() +
      facet_wrap(~stand) +
      geom_point(alpha = 0.6, size = 0.8) +
      labs(
        title = "Batted Ball Spray Chart",
        subtitle = "Batted Ball Locations by Stands",
        x = "Horizontal Position (hc_x)",
        y = "Vertical Position (hc_y)",
        color = "Pitch Name"
      ) +
      theme_linedraw()
    
    
    p2 <- ggplot(filtered_batter_events(), aes(x = hc_x, y = -hc_y, color = hard_hit)) +
      geom_spray() +
      facet_wrap(~situation, ncol = 4) +
      geom_point(alpha = 0.6, size = 0.8) +
      labs(
        title = "Batted Ball Spray Chart",
        subtitle = "Batted Ball Locations by Situations",
        x = "Horizontal Position (hc_x)",
        y = "Vertical Position (hc_y)",
        color = "Hard Hit"
      ) +
      theme_linedraw()
    
    # 使用 grid.arrange() 函數將兩張圖表合併，並設定 heights 參數
    grid.arrange(p1, p2, ncol = 1)  # ncol = 2 表示並排顯示兩張圖表
  })
  
   output$launch_chart <- renderPlot({
      
      # 建立第一張圖表 (以 situation 作為顏色分類)
      p1 <- ggplot(filtered_batter_events(), aes(x = launch_angle, y = launch_speed, color = situation)) +
        geom_point(alpha = 0.2, size = 1) +
        geom_smooth(method = "lm", se = FALSE) +
        labs(
          title = "Launch Speed vs Launch Angle (by Situation)",
          x = "Launch Angle (degrees)",
          y = "Launch Speed (mph)"
        ) +
        theme_linedraw()
      
      # 建立第二張圖表 (以 pitch_name 作為顏色分類)
      p2 <- ggplot(filtered_batter_events(), aes(x = launch_angle, y = launch_speed, color = pitch_name)) +
        geom_point(alpha = 0.2, size = 1) +
        geom_smooth(method = "lm", se = FALSE) +
        labs(
          title = "Launch Speed vs Launch Angle (by Pitch Type)",
          x = "Launch Angle (degrees)",
          y = "Launch Speed (mph)"
        ) +
        theme_linedraw()
      
      p3 <- ggplot(filtered_batter_events(), aes(x = hc_x, y = -hc_y, color = launch_angle)) +
        geom_spray() +
        facet_wrap(stand ~ situation, ncol = 4) +  # 使用 situation 分 facet
        geom_point(alpha = 0.6, size = 0.8) +
        labs(
          title = "Spray Chart by Launch Angle and Situation",
          x = "Horizontal Position (hc_x)",
          y = "Vertical Position (hc_y)",
          color = "Launch Angle"
        ) +
        theme_linedraw()+
        scale_color_gradient(low = "yellow", high = "blue") 
      
      # 使用 grid.arrange() 函數將三張圖表合併
      grid.arrange(p3, p1, p2, ncol = 2, nrow=2, layout_matrix = rbind(c(1, 1), c(2, 3))) 
    })
  
  
   output$direction_chart <- renderPlot({
     
     # 建立第一張圖表 (boxplot)
     p1 <- ggplot(filtered_batter_events(), aes(x = bat_direction, y = delta_run_exp, fill = hard_hit)) +
       geom_boxplot() +
       labs(
         title = "Outcome by Batted Direction",
         subtitle = "Comparing Delta Run Exp by Direction",
         x = "Batted Direction",
         y = "Delta Run Expectancy",
         fill = "Hard Hit"
       ) +
       theme_linedraw()
     
     # 建立第二張圖表 (spray chart with facet)
     p2 <- ggplot(filtered_batter_events(), aes(x = hc_x, y = -hc_y, color = bat_direction)) +
       geom_spray() +
       facet_wrap(stand~ hard_hit, ncol = 3) +  # 使用 hard_hit 分 facet
       geom_point(alpha = 0.6, size = 0.8) +
       labs(
         title = "Spray Chart by Batted Direction and Hard Hit",
         x = "Horizontal Position (hc_x)",
         y = "Vertical Position (hc_y)",
         color = "Batted Direction"
       ) +
       theme_linedraw()
     
     p1 <- p1 + theme(aspect.ratio = 0.5, legend.position = "right")  
     p2 <- p2 + theme(legend.position = "right") 
     
     # 使用 grid.arrange() 函數將兩張圖表合併
     grid.arrange(p2, p1, ncol = 1)  # ncol = 1 表示垂直排列
   })
   
  
  output$monthly_performance <- renderPlotly({
    plot_ly(
      data = pitch_month_summary(),
      x = ~month,
      y = as.formula(paste0("~", input$y_axis_var)),
      type = 'scatter',
      mode = 'markers+lines',
      color = ~pitch_name,
      text = ~hover_text,
      hoverinfo = 'text',
      marker = list(size = 10, opacity = 0.7)
    ) %>%
      layout(
        title = paste("Monthly Performance by Pitch Type -", input$y_axis_var),
        xaxis = list(title = "Month"),
        yaxis = list(title = paste("Average", gsub("_", " ", input$y_axis_var))),
        legend = list(title = list(text = "Pitch Type"))
      )
  })
  
  output$performance_over_time <- renderPlotly({
    count_summary() %>%
      plot_ly(
        x = ~month,
        y = as.formula(paste0("~", input$y_axis_var)),
        type = 'scatter',
        mode = 'lines+markers',
        color = ~count,
        text = ~hover_text,
        hoverinfo = 'text'
      ) %>%
      layout(
        title = paste("Performance Over Time -", input$y_axis_var),
        xaxis = list(title = "Month"),
        yaxis = list(title = input$y_axis_var),
        legend = list(title = list(text = "Count"))
      )
  })
  
}