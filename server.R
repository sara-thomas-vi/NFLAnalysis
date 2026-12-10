# ------------------------------------------------------   FINAL PROJECT   --------------------------------- 
server <- function(input, output) {
  
  # --------------------------------------- DEFINE THE PLOTS -----------------------------------------------
  
  # Sara Plot 1a: Athleticism Score vs Games Started (NO LINEAR REGRESSION LINE)
  plot1a_all <- inner_join(sp1df, cs, by = "nfl_id") %>% filter(career_games_active >= 10) %>% 
    ggplot(aes(x = ngs_athleticism_score, y = career_games_started / career_games_active)) +
    geom_point(color = "#F3CFCE", size = 1.5) +
    scale_y_continuous(labels = scales::percent, limits = 0:1) +
    ggtitle("Combine Athleticism Score & \nPercentage of Games Started in the NFL",
            subtitle = "For athletes with at least 10 games active") +
    ylab("Percentage of Games Started") +
    xlab("NGS Combine Athleticism Score") +
    theme_minimal(paper = "#1E1E1E", ink = "white", accent = "green", base_size = 18) +
    theme(
      plot.title = element_text(face = "bold.italic")
    )
  
  # Filtered down below
  
  # Sara Plot 1b: College Production Score vs Games Started (NO LINEAR REGRESSION LINE)
  plot1b_all <- inner_join(sp1df, cs, by = "nfl_id") %>% filter(career_games_active >= 10) %>% 
  ggplot(aes(x = ngs_college_production_score, y = career_games_started / career_games_active)) +
    geom_point(color = "#FFFFDB", size = 1.5) +
    ggtitle("College Production Score & \nPercentage of Games Started in the NFL",
            subtitle = "For athletes with at least 10 games active") +
    ylab("Percentage of Games Started") +
    xlab("NGS College Production Score") +
    scale_y_continuous(labels = scales::percent, limits = 0:1) +
    theme_minimal(paper = "#1E1E1E", ink = "white", accent = "green", base_size = 18) +
    theme(
      plot.title = element_text(face = "bold.italic")
    )
  
  # Filtered down below
  
  # Sara Plot 2: 3 cone time vs targets (NO REGRESSION LINE)
  plot2 <- sp2DF %>% filter(Ratio <= 1) %>% ggplot(aes(x = threeConeTime, y = Ratio)) +
    geom_point() +
    scale_y_continuous(labels = scales::percent, limits = c(0, 0.5)) +
    theme_minimal(paper = "#1E1E1E", ink = "white", accent = "green", base_size = 18) +
    ggtitle("Does Three Cone Time Help Predict Future Target Percentages?", 
            subtitle = "For wide receivers who submitted three cone times") +
    xlab("Three Cone Time") +
    ylab("Percentage of Targets to Career Offensive Snaps") +
    theme(
      plot.title = element_text(face = "bold")
    ) +
    scale_x_reverse()
  
  # Johnny Plot 1: 
  johnnyp1 <- ggplot(mapping = aes(x = metric, y = rank, group = nfl_id, color = highlight)) +
    geom_line(data = bg_df, linewidth = 0.4, alpha = 0.6) +
    geom_line(data = hl_df, linewidth = 1) +
    geom_point(data = hl_df, size = 5) +
    # names on the left (combine) and right (game) ends
    geom_text_repel(data = filter(hl_df, metric == "40-yard dash"),
                    aes(label = label_text), nudge_x = -0.06, hjust = 1,
                    direction = "y", size = 6, segment.size = 0.2,
                    min.segment.length = 0, show.legend = FALSE) +
    geom_text_repel(data = filter(hl_df, metric == "Top-3 in-game speed"),
                    aes(label = label_text), nudge_x = 0.06, hjust = 0,
                    direction = "y", size = 6, segment.size = 0.2,
                    min.segment.length = 0, show.legend = FALSE) +
    scale_color_manual(values = cols, breaks = names(cols)[1:2], name = NULL) +
    scale_y_reverse(breaks = c(1, seq(10, 600, by = 10))) +
    scale_x_discrete(expand = expansion(add = 0.8)) +
    labs(
      title = "Does Combine Speed Translate to the Field?",
      subtitle = paste0("40-yard dash rank vs. 2025 average top-3 in-game speed rank (for Wide Receivers and Defensive Backs)\n",
                        "n = ", nrow(numrows), " players with at least ", min_snaps,
                        " tracked plays"),
      x = NULL,
      y = "Rank (1 = fastest)"
    ) +
    theme_minimal(paper = "#1E1E1E", ink = "white", base_size = 18) +
    theme(
      plot.title.position = "plot",
      plot.title = element_text(face = "bold"),
      plot.subtitle = element_text(),
      axis.text.x = element_text(size = 18),
      panel.grid.major.x = element_blank(),
      panel.grid.minor = element_blank(),
      strip.text = element_text(face = "bold"),
      legend.position = "top",
      legend.text = element_text(size = 18)
    ) 
  
  # Johnny Plot 2:
  johnnyp2 <- ggplot(pos_counts, aes(x = n, y = pos, fill = low_n)) +
    geom_col(width = 0.7) +
    geom_vline(xintercept = thr, linetype = "dashed", color = "white") +
    geom_text(
      aes(label = sprintf("n=%d (%.0f%%)", n, pct * 100)),
      hjust = -0.1, size = 5
    ) +
    scale_fill_manual(
      values = c(`FALSE` = "#64B7F6", `TRUE` = "#F94449"),
      labels = c(`FALSE` = paste0("n \u2265 ", thr),
                 `TRUE`  = paste0("n < ", thr, " (interpret with caution)")),
      name = NULL
    ) +
    scale_x_continuous(expand = expansion(mult = c(0, 0.2))) +
    labs(
      title = "Combine Participants by NFL Position",
      x = "Number of Players", y = NULL
    ) +
    theme_minimal(paper = "#1E1E1E", ink = "white", accent = "#BAED91", base_size = 18) +
    theme(
      panel.grid.major.y = element_blank(),
      panel.grid.minor   = element_blank(),
      legend.position    = "top",
      legend.justification = "left",
      axis.text = element_text(color = "white", face = "bold"),
      plot.title = element_text(face = "bold.italic", size = 30)
    )
  
  # Tarun Plot 1a:
  
  # All
  tarunp1a_all <- ggplot(athletic_score,
         aes(y = draft_overall_pick, x = ngs_athleticism_score)) +
    geom_point(color = "#F3CFCE",
               size = 1.5) +
    labs(
      title = "Combine Athleticsm Score & \nNFL Draft Position",
      #subtitle = "How does NFL draft position compare with the athleticsm score in the combine?",
      y = "Overall Draft Pick",
      x = "NGS Combine Athleticism Score"
    ) +
    theme_minimal(paper = "#1E1E1E", ink = "white", accent = "green", base_size = 18) +
    theme(
      plot.title = element_text(face = "bold.italic")
    ) +
    scale_y_reverse(limits = c(250, 0)) 
  
  # Filtered down below
  
  # Tarun Plot 1b:
  
  # All
  tarunp1b_all <- ggplot(draft_data,
                     aes(y = draft_overall_pick, x = ngs_college_production_score, color = "black")) +
    geom_point(size = 1.5, color = "#FFFFDB") +
    geom_point(data = top_players,
               color = "yellow",
               size = 3) +
    geom_text_repel(data = top_players,
                    aes(label = display_name),
                    color = "white",
                    size = 5) +
    labs(
      title = "College Production Score & \nNFL Draft Position",
      subtitle = "Highlighting the top 3 College Production Scores \nfrom each draft class",
      y = "Overall Draft Pick",
      x = "NGS College Production Score",
    ) +
    theme_minimal(paper = "#1E1E1E", ink = "white", accent = "green", base_size = 18) +
    theme(
      plot.title = element_text(face = "bold.italic"),
      legend.position = "none"
    ) +
    scale_y_reverse(limits = c(250, 0)) 
  
  # Filtered Down Below
  
  # Tarun Plot 2:
  tarunp2 <- ggplot(position_data,
         aes(x = nfl_position, y = ngs_athleticism_score, fill = nfl_position)) +
    geom_boxplot(alpha = 0.75, outlier.size = 1.5) +
    labs(
      title = "Athleticism Score in Combine By Position",
      #subtitle = "How much does athleticism matter to each position? ",
      x = "NFL Position",
      y = "Athleticsm Score in Combine"
    ) +
    scale_fill_discrete(labels = c(
      "DB" = "DB: Defensive Back",
      "NT" = "NT: Nose Tackle",
      "ILB" = "ILB: Inside Linebacker",
      "RB" = "RB: Running back",
      "CB" = "CB: Cornerback",
      "DT" = "DT: Defensive Tackle",
      "FB" = "FB: Fullback",
      "TE" = "TE: Tight End",
      "DE" = "DE: Defensive End",
      "FS" = "FS: Free Safety",
      "SS" = "SS: Strong Safety",
      "OLB" = "OLB: Outside Linebacker",
      "MLB" = "MLB: Middle Linebacker",
      "T" = "T: Tackle",
      "WR" = "WR: Wide Receiver",
      "G" = "G: Guard",
      "C" = "C: Center"
    )) +
    theme_minimal(paper = "#1E1E1E", ink = "white", accent = "green", base_size = 18) +
    theme(
      plot.title = element_text(face = "bold.italic", size = 30),
      legend.position = "left",
      legend.text = element_text(size = 15),
      legend.key.spacing.y = unit(0.5, "cm")
    ) 
  
  # Ron plots down below
  
  # --------------------------------------- OUTPUT THE PLOTS -----------------------------------------------
  
  # Sara plots 1a-2
  
  output$myplot1a <- renderPlot({
    if (input$yesRegression1) {
      if (input$desiredPosition2 == "All") {
        plot1a_all + geom_smooth(method = "lm", color = "#ED5757")
      } else {
        inner_join(sp1df, cs, by = "nfl_id") %>% filter(career_games_active >= 10, 
                                                        nfl_position == input$desiredPosition2) %>% 
          ggplot(aes(x = ngs_athleticism_score, y = career_games_started / career_games_active)) +
          geom_point(color = "#F3CFCE", size = 1.5) +
          scale_y_continuous(labels = scales::percent, limits = 0:1) +
          ggtitle("Combine Athleticism Score & \nPercentage of Games Started in the NFL",
                  subtitle = "For athletes with at least 10 games active") +
          ylab("Percentage of Games Started") +
          xlab("NGS Combine Athleticism Score") +
          theme_minimal(paper = "#1E1E1E", ink = "white", accent = "green", base_size = 18) +
          theme(
            plot.title = element_text(face = "bold.italic")
          ) + geom_smooth(method = "lm", color = "#ED5757") +
          scale_x_continuous(limits = c(50, 100))
      }
    } else {
      if (input$desiredPosition2 == "All") {
        plot1a_all
      } else {
        inner_join(sp1df, cs, by = "nfl_id") %>% 
          filter(career_games_active >= 10, nfl_position == input$desiredPosition2) %>% 
          ggplot(aes(x = ngs_athleticism_score, y = career_games_started / career_games_active)) +
          geom_point(color = "#F3CFCE", size = 1.5) +
          scale_y_continuous(labels = scales::percent, limits = 0:1) +
          ggtitle("Combine Athleticism Score & \nPercentage of Games Started in the NFL",
                  subtitle = "For athletes with at least 10 games active") +
          ylab("Percentage of Games Started") +
          xlab("NGS Combine Athleticism Score") +
          theme_minimal(paper = "#1E1E1E", ink = "white", accent = "green", base_size = 18) +
          theme(
            plot.title = element_text(face = "bold.italic")
          ) +
          scale_x_continuous(limits = c(50, 100))
      }
    }
  })
  
  output$myplot1b <- renderPlot({
    if (input$yesRegression1) {
      if (input$desiredPosition2 == "All") {
        plot1b_all + geom_smooth(method = "lm", color = "yellow")
      } else {
        inner_join(sp1df, cs, by = "nfl_id") %>% 
          filter(career_games_active >= 10, nfl_position == input$desiredPosition2) %>% 
          ggplot(aes(x = ngs_college_production_score, y = career_games_started / career_games_active)) +
          geom_point(color = "#FFFFDB", size = 1.5) +
          ggtitle("College Production Score & \nPercentage of Games Started in the NFL",
                  subtitle = "For athletes with at least 10 games active") +
          ylab("Percentage of Games Started") +
          xlab("NGS College Production Score") +
          scale_y_continuous(labels = scales::percent, limits = 0:1) +
          theme_minimal(paper = "#1E1E1E", ink = "white", accent = "green", base_size = 18) +
          theme(
            plot.title = element_text(face = "bold.italic")
          ) + geom_smooth(method = "lm", color = "yellow") +
          scale_x_continuous(limits = c(50, 100))
      }
    } else {
      if (input$desiredPosition2 == "All") {
        plot1b_all
      } else {
        inner_join(sp1df, cs, by = "nfl_id") %>% 
          filter(career_games_active >= 10, nfl_position == input$desiredPosition2) %>% 
          ggplot(aes(x = ngs_college_production_score, y = career_games_started / career_games_active)) +
          geom_point(color = "#FFFFDB", size = 1.5) +
          ggtitle("College Production Score & \nPercentage of Games Started in the NFL",
                  subtitle = "For athletes with at least 10 games active") +
          ylab("Percentage of Games Started") +
          xlab("NGS College Production Score") +
          scale_y_continuous(labels = scales::percent, limits = 0:1) +
          theme_minimal(paper = "#1E1E1E", ink = "white", accent = "green", base_size = 18) +
          theme(
            plot.title = element_text(face = "bold.italic")
          ) +
          scale_x_continuous(limits = c(50, 100))
      }
    }
  })
  
  output$myplot2 <- renderPlot({
    if (input$yesRegression2) {
      plot2 + geom_smooth(method = "lm", color = "#64B7F6")
    } else {
      plot2
    }
  })
  
  # Johnny Plots 1-2
  
  output$johnnyplot1 <- renderPlot(johnnyp1)
  
  output$johnnyplot2 <- renderPlot(johnnyp2)
  
  # Tarun Plots 1a-2
  
  output$tarunplot1a <- renderPlot({
    if (input$yesRegression3) {
      if (input$desiredPosition1 == "All") {
        tarunp1a_all + geom_smooth(method = "lm", color = "#ED5757")
      } else {
        ggplot(athletic_score %>% filter(nfl_position == input$desiredPosition1),
               aes(y = draft_overall_pick, x = ngs_athleticism_score)) +
          geom_point(color = "#F3CFCE",
                     size = 1.5) +
          labs(
            title = "Combine Athleticsm Score & \nNFL Draft Position",
            #subtitle = "How does NFL draft position compare with the athleticsm score in the combine?",
            y = "Overall Draft Pick",
            x = "NGS Combine Athleticism Score"
          ) +
          theme_minimal(paper = "#1E1E1E", ink = "white", accent = "green", base_size = 18) +
          theme(
            plot.title = element_text(face = "bold.italic")
          ) + geom_smooth(method = "lm", color = "#ED5757") +
          scale_x_continuous(limits = c(50, 100)) +
          scale_y_reverse(limits = c(250, 0)) 
      }
    } else {
      if (input$desiredPosition1 == "All") {
        tarunp1a_all
      } else {
        ggplot(athletic_score %>% filter(nfl_position == input$desiredPosition1),
               aes(y = draft_overall_pick, x = ngs_athleticism_score)) +
          geom_point(color = "#F3CFCE",
                     size = 1.5) +
          labs(
            title = "Combine Athleticsm Score & \nNFL Draft Position",
            #subtitle = "How does NFL draft position compare with the athleticsm score in the combine?",
            y = "Overall Draft Pick",
            x = "NGS Combine Athleticism Score"
          ) +
          theme_minimal(paper = "#1E1E1E", ink = "white", accent = "green", base_size = 18) +
          theme(
            plot.title = element_text(face = "bold.italic")
          ) +
          scale_x_continuous(limits = c(50, 100)) +
          scale_y_reverse(limits = c(250, 0)) 
      }
    }
  })

  output$tarunplot1b <- renderPlot({
    if (input$yesRegression3) {
      if (input$desiredPosition1 == "All") {
        tarunp1b_all + geom_smooth(method = "lm", color = "yellow")
      } else {
        ggplot(draft_data %>% filter(nfl_position == input$desiredPosition1),
               aes(y = draft_overall_pick, x = ngs_college_production_score, color = "black")) +
          geom_point(size = 1.5, color = "#FFFFDB") +
          geom_point(data = top_players %>% filter(nfl_position == input$desiredPosition1),
                     color = "yellow",
                     size = 3) +
          geom_text_repel(data = top_players %>% filter(nfl_position == input$desiredPosition1),
                          aes(label = display_name),
                          color = "white",
                          size = 5) +
          labs(
            title = "College Production Score & \nNFL Draft Position",
            subtitle = "Highlighting the top 3 College Production Scores \nfrom each draft class",
            y = "Overall Draft Pick",
            x = "NGS College Production Score",
          ) +
          theme_minimal(paper = "#1E1E1E", ink = "white", accent = "green", base_size = 18) +
          theme(
            plot.title = element_text(face = "bold.italic"),
            legend.position = "none"
          ) +
          scale_x_continuous(limits = c(50, 100)) +
          scale_y_reverse(limits = c(250, 0)) +
          geom_smooth(method = "lm", color = "yellow") 
      }
    } else {
      if (input$desiredPosition1 == "All") {
        tarunp1b_all
      } else {
        ggplot(draft_data %>% filter(nfl_position == input$desiredPosition1),
               aes(y = draft_overall_pick, x = ngs_college_production_score, color = "black")) +
          geom_point(size = 1.5, color = "#FFFFDB") +
          geom_point(data = top_players %>% filter(nfl_position == input$desiredPosition1),
                     color = "yellow",
                     size = 3) +
          geom_text_repel(data = top_players %>% filter(nfl_position == input$desiredPosition1),
                          aes(label = display_name),
                          color = "white",
                          size = 5) +
          labs(
            title = "College Production Score & \nNFL Draft Position",
            subtitle = "Highlighting the top 3 College Production Scores \nfrom each draft class",
            y = "Overall Draft Pick",
            x = "NGS College Production Score",
          ) +
          theme_minimal(paper = "#1E1E1E", ink = "white", accent = "green", base_size = 18) +
          theme(
            plot.title = element_text(face = "bold.italic"),
            legend.position = "none"
          ) +
          scale_x_continuous(limits = c(50, 100)) +
          scale_y_reverse(limits = c(250, 0)) 
      }
    }
  })
  
  output$tarunplot2 <- renderPlot(tarunp2)
  
  # Ron plots 1-2
  
  output$ronplot1 <- renderPlot({
    
    p <- ggplot(bench_data, aes(x = bench_reps, y = pressure_rate)) +
      geom_hline(
        yintercept = mean(bench_data$pressure_rate),
        linetype = "dashed",
        color = "gray60"
      ) +
      geom_point(aes(color = position), size = 3.5, alpha = 0.85) +
      scale_color_manual(
        values = c(
          "Center" = "yellow",
          "Guard" = "#F94449",
          "Tackle" = "#64B7F6"
        )
      ) +
      scale_y_continuous(
        labels = scales::label_number(suffix = "%")
      ) +
      labs(
        title = "More Bench Press Reps Don't Necessarily Mean Better Pass Protection",
        subtitle = paste0(
          nrow(bench_data),
          " offensive linemen with at least 100 recorded blocking plays",
          "\nPearson r = ",
          round(cor(bench_data$bench_reps,
                    bench_data$pressure_rate), 2)
        ),
        x = "Combine Bench Press Repetitions",
        y = "Pressure Allowed (%) — Lower Is Better",
        color = NULL,
        caption = "Each point represents one player. Dashed line represents the sample average."
      ) +
      theme_minimal(
        paper = "#1E1E1E",
        ink = "white",
        accent = "green",
        base_size = 16
      ) +
      theme(
        plot.title = element_text(face = "bold"),
        legend.position = "top",
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        axis.title = element_text(face = "bold"),
        plot.caption = element_text(hjust = 0, size = 10)
      )
    
    if (isTRUE(input$ronRegression1)) {
      p + geom_smooth(
        method = "lm",
        formula = y ~ x,
        color = "white",
        fill = "gray60",
        alpha = 0.2
      )
    } else {
      p
    }
  })
  
  output$ronplot2 <- renderPlot({
    
    split_plot_data <- split_data %>%
      mutate(
        position = recode(
          nfl_position,
          "DE" = "Defensive End",
          "DT" = "Defensive Tackle",
          "NT" = "Nose Tackle",
          "OLB" = "Outside Linebacker"
        )
      )
    
    p <- ggplot(
      split_plot_data,
      aes(x = ten_yd_split, y = avg_pressure_time)
    ) +
      geom_hline(
        yintercept = mean(split_plot_data$avg_pressure_time),
        linetype = "dashed",
        color = "gray60"
      ) +
      geom_point(aes(color = position), size = 3.5, alpha = 0.85) +
      scale_color_manual(
        values = c(
          "Defensive End" = "yellow",
          "Defensive Tackle" = "#F94449",
          "Nose Tackle" = "green",
          "Outside Linebacker" = "#64B7F6"
        )
      ) +
      scale_x_continuous(
        labels = scales::label_number(accuracy = 0.01)
      ) +
      scale_y_continuous(
        labels = scales::label_number(accuracy = 0.1)
      ) +
      labs(
        title = "Faster Combine Acceleration Shows Limited Association With Quicker QB Pressure",
        subtitle = paste0(
          nrow(split_plot_data),
          " players with at least 10 recorded pressures",
          "\nPearson r = ",
          round(cor(split_plot_data$ten_yd_split,
                    split_plot_data$avg_pressure_time), 2)
        ),
        x = "Combine 10-Yard Split (Seconds)",
        y = "Average Time to Pressure (Seconds)",
        color = NULL,
        caption = paste0(
          "Each point represents one player. Dashed line represents the sample average.\n",
          "Only plays resulting in recorded pressure are included."
        )
      ) +
      theme_minimal(
        paper = "#1E1E1E",
        ink = "white",
        accent = "green",
        base_size = 16
      ) +
      theme(
        plot.title = element_text(face = "bold"),
        legend.position = "top",
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank(),
        axis.title = element_text(face = "bold"),
        plot.caption = element_text(hjust = 0, size = 10)
      )
    
    if (isTRUE(input$ronRegression2)) {
      p + geom_smooth(
        method = "lm",
        formula = y ~ x,
        color = "white",
        fill = "gray60",
        alpha = 0.2
      )
    } else {
      p
    }
  })
  
}

