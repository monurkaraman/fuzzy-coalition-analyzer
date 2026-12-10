# ============================================================
# FUZZY COALITION GAME ANALYZER
# R Shiny Application
# Based on: "Determining Risk Levels to Enter a Coalition 
#           in Multiplayer Fuzzy Cooperative Games"
# ============================================================

library(shiny)
library(shinyjs)

# ============================================================
# HELPER FUNCTIONS
# ============================================================

# Generate all possible coalitions for n players
generate_coalitions <- function(n) {
  players <- LETTERS[1:n]
  coalitions <- list()
  
  # Single players
  for (p in players) {
    coalitions[[p]] <- p
  }
  
  # Multi-player coalitions (2 to n players)
  if (n >= 2) {
    for (size in 2:n) {
      combs <- combn(players, size, simplify = FALSE)
      for (comb in combs) {
        name <- paste(comb, collapse = ",")
        coalitions[[name]] <- comb
      }
    }
  }
  
  return(coalitions)
}

# Fuzzy subtraction: (a1,b1,c1) - (a2,b2,c2) = (a1-c2, b1-b2, c1-a2)
fuzzy_subtract <- function(f1, f2) {
  c(f1[1] - f2[3], f1[2] - f2[2], f1[3] - f2[1])
}

# Fuzzy addition
fuzzy_add <- function(f1, f2) {
  c(f1[1] + f2[1], f1[2] + f2[2], f1[3] + f2[3])
}

# Scalar multiplication
fuzzy_scalar <- function(s, f) {
  s * f
}

# Calculate Shapley coefficient
shapley_coef <- function(k, n) {
  factorial(k - 1) * factorial(n - k) / factorial(n)
}

# Calculate Fuzzy Shapley Value for a player
calculate_fuzzy_shapley <- function(player, players, fuzzy_values) {
  n <- length(players)
  shapley <- c(0, 0, 0)
  
  # Get all coalitions containing the player
  for (size in 1:n) {
    coalitions_with_player <- combn(players, size, simplify = FALSE)
    
    for (coal in coalitions_with_player) {
      if (player %in% coal) {
        # Coalition K with player
        K_name <- paste(sort(coal), collapse = ",")
        
        # Coalition K without player
        K_without <- coal[coal != player]
        
        if (length(K_without) == 0) {
          K_without_name <- "empty"
          v_without <- c(0, 0, 0)
        } else {
          K_without_name <- paste(sort(K_without), collapse = ",")
          v_without <- fuzzy_values[[K_without_name]]
        }
        
        v_with <- fuzzy_values[[K_name]]
        
        # Marginal contribution
        mc <- fuzzy_subtract(v_with, v_without)
        
        # Shapley coefficient
        k <- length(coal)
        coef <- shapley_coef(k, n)
        
        # Add to Shapley value
        shapley <- fuzzy_add(shapley, fuzzy_scalar(coef, mc))
      }
    }
  }
  
  return(shapley)
}

# Find intersection point (critical alpha)
find_critical_alpha <- function(w_vals, T_vals) {
  w_L <- w_vals[1]; w_M <- w_vals[2]
  T_L <- T_vals[1]; T_M <- T_vals[2]
  
  # Check if lines intersect on left side
  num <- w_L * (T_M - T_L) - T_L * (w_M - w_L)
  den <- (T_M - T_L) - (w_M - w_L)
  
  if (abs(den) < 1e-10) {
    return(list(x = NA, alpha = NA, valid = FALSE))
  }
  
  x_int <- num / den
  alpha_int <- (x_int - w_L) / (w_M - w_L)
  
  # Check validity
  if (alpha_int >= 0 && alpha_int <= 1 && x_int >= w_L && x_int <= w_M) {
    return(list(x = x_int, alpha = alpha_int, valid = TRUE))
  } else if (alpha_int < 0) {
    return(list(x = NA, alpha = 0, valid = TRUE))  # Always rational
  } else {
    return(list(x = NA, alpha = NA, valid = FALSE))
  }
}

# ============================================================
# UI
# ============================================================

ui <- fluidPage(
  useShinyjs(),
  
  titlePanel("Fuzzy Coalition Game Analyzer"),
  
  tags$head(
    tags$style(HTML("
      .well { background-color: #f8f9fa; }
      .result-box { 
        background-color: #e7f3ff; 
        padding: 15px; 
        border-radius: 5px; 
        margin: 10px 0;
      }
      .warning-box {
        background-color: #fff3cd;
        padding: 10px;
        border-radius: 5px;
        margin: 10px 0;
      }
      .info-text { color: #666; font-size: 12px; }
      h4 { color: #2c3e50; margin-top: 20px; }
      .btn-primary { background-color: #3498db; }
    "))
  ),
  
  sidebarLayout(
    sidebarPanel(
      width = 4,
      
      h4("1. Game Setup"),
      numericInput("n_players", "Number of Players:", 
                   value = 4, min = 2, max = 6, step = 1),
      
      numericInput("extension", "Fuzzification Extension (%):", 
                   value = 50, min = 10, max = 100, step = 10),
      p(class = "info-text", 
        "Extension determines the uncertainty level. Higher values mean more uncertainty."),
      
      hr(),
      
      h4("2. Coalition Values"),
      p(class = "info-text", 
        "Enter the crisp (mid) values for each coalition. Values will be fuzzified automatically."),
      
      uiOutput("coalition_inputs"),
      
      hr(),
      
      actionButton("calculate", "Analyze", 
                   class = "btn-primary btn-block"),
      
      br(), br(),
      
      downloadButton("download_report", "Download Report")
    ),
    
    mainPanel(
      width = 8,
      
      tabsetPanel(
        tabPanel("Results",
                 br(),
                 h4("Fuzzy Coalition Values"),
                 tableOutput("fuzzy_coalitions_table"),
                 
                 h4("Fuzzy Shapley Values"),
                 div(class = "result-box",
                     tableOutput("shapley_table")
                 ),
                 
                 h4("Group Rationality Check"),
                 htmlOutput("efficiency_check"),
                 
                 h4("Critical α-Levels (Risk Thresholds)"),
                 div(class = "result-box",
                     tableOutput("alpha_table"),
                     p(class = "info-text",
                       "α* represents the minimum risk level at which joining the coalition becomes rational for each player. 
                       Lower α* means the player is more willing to join even under high uncertainty.")
                 )
        ),
        
        tabPanel("Graphs",
                 br(),
                 uiOutput("graph_selector"),
                 plotOutput("membership_plot", height = "450px"),
                 br(),
                 htmlOutput("graph_info")
        ),
        
        tabPanel("Interpretation",
                 br(),
                 h4("How to Interpret Results"),
                 
                 h5("Fuzzy Shapley Value"),
                 p("The Fuzzy Shapley Value T(i) = (L, M, U) represents each player's expected payoff 
                   from the grand coalition under uncertainty:"),
                 tags$ul(
                   tags$li("L (Lower): Pessimistic estimate"),
                   tags$li("M (Mid): Most likely value"),
                   tags$li("U (Upper): Optimistic estimate")
                 ),
                 
                 h5("Critical α-Level (α*)"),
                 p("The critical α-level indicates when coalition participation becomes rational:"),
                 tags$ul(
                   tags$li("α* close to 0: Player is willing to join even under high uncertainty"),
                   tags$li("α* close to 1: Player requires low uncertainty before joining"),
                   tags$li("Higher payoff players typically have lower α* values")
                 ),
                 
                 h5("Individual Rationality"),
                 p("A player should join the coalition only if their Shapley value is at least 
                   as high as their individual payoff (what they can achieve alone)."),
                 
                 h5("Efficiency Property"),
                 p("The sum of all Shapley values equals the grand coalition payoff v(N), 
                   ensuring fair distribution of total gains.")
        ),
        
        tabPanel("About",
                 br(),
                 h4("About This Application"),
                 p("This application implements the methodology from:"),
                 tags$blockquote(
                   "\"Determining Risk Levels to Enter a Coalition in Multiplayer Fuzzy Cooperative Games\"",
                   tags$br(),
                   " The Author names are masked for blind review"
                 ),
                 
                 h5("Methodology"),
                 tags$ol(
                   tags$li("Coalition values are fuzzified using triangular membership functions"),
                   tags$li("Fuzzy Shapley values are calculated using fuzzy arithmetic"),
                   tags$li("Critical α-levels are determined by comparing individual payoffs with Shapley values"),
                   tags$li("The intersection point of membership functions defines the risk threshold")
                 ),
                 
                 h5("References"),
                 p("Mares, M. (2001). Fuzzy cooperative games, cooperation with vague expectations. Springer-Verlag."),
                 p("Shapley, L.S. (1953). A value for n-person games. Contributions to the Theory of Games.")
        )
      )
    )
  )
)

# ============================================================
# SERVER
# ============================================================

server <- function(input, output, session) {
  
  # Reactive: Generate coalition input fields
  output$coalition_inputs <- renderUI({
    n <- input$n_players
    players <- LETTERS[1:n]
    coalitions <- generate_coalitions(n)
    
    inputs <- lapply(names(coalitions), function(coal_name) {
      # Determine default value based on coalition size
      size <- length(coalitions[[coal_name]])
      default_val <- size * 20  # Simple default
      
      numericInput(
        inputId = paste0("coal_", gsub(",", "_", coal_name)),
        label = paste0("v(", coal_name, "):"),
        value = default_val,
        min = 0,
        step = 1
      )
    })
    
    do.call(tagList, inputs)
  })
  
  # Reactive: Get coalition values from inputs
  coalition_values <- reactive({
    req(input$n_players)
    n <- input$n_players
    coalitions <- generate_coalitions(n)
    
    values <- list()
    for (coal_name in names(coalitions)) {
      input_id <- paste0("coal_", gsub(",", "_", coal_name))
      val <- input[[input_id]]
      if (!is.null(val)) {
        values[[coal_name]] <- val
      }
    }
    
    return(values)
  })
  
  # Reactive: Calculate fuzzy values
  fuzzy_values <- reactive({
    req(input$calculate)
    
    crisp <- coalition_values()
    ext <- input$extension / 100
    
    fuzzy <- list()
    for (name in names(crisp)) {
      mid <- crisp[[name]]
      lower <- mid * (1 - ext)
      upper <- mid * (1 + ext)
      fuzzy[[name]] <- c(lower, mid, upper)
    }
    
    return(fuzzy)
  })
  
  # Reactive: Calculate Shapley values
  shapley_values <- reactive({
    req(input$calculate)
    
    n <- input$n_players
    players <- LETTERS[1:n]
    fuzzy <- fuzzy_values()
    
    shapley <- list()
    for (p in players) {
      shapley[[p]] <- calculate_fuzzy_shapley(p, players, fuzzy)
    }
    
    return(shapley)
  })
  
  # Reactive: Calculate critical alpha values
  critical_alphas <- reactive({
    req(input$calculate)
    
    n <- input$n_players
    players <- LETTERS[1:n]
    fuzzy <- fuzzy_values()
    shapley <- shapley_values()
    
    alphas <- list()
    for (p in players) {
      w_p <- fuzzy[[p]]  # Individual payoff
      T_p <- shapley[[p]]  # Shapley value
      
      result <- find_critical_alpha(w_p, T_p)
      alphas[[p]] <- result
    }
    
    return(alphas)
  })
  
  # Output: Fuzzy coalitions table
  output$fuzzy_coalitions_table <- renderTable({
    req(input$calculate)
    
    fuzzy <- fuzzy_values()
    
    df <- data.frame(
      Coalition = names(fuzzy),
      Lower = sapply(fuzzy, function(x) round(x[1], 2)),
      Mid = sapply(fuzzy, function(x) round(x[2], 2)),
      Upper = sapply(fuzzy, function(x) round(x[3], 2))
    )
    
    df
  }, rownames = FALSE)
  
  # Output: Shapley values table
  output$shapley_table <- renderTable({
    req(input$calculate)
    
    shapley <- shapley_values()
    
    df <- data.frame(
      Player = names(shapley),
      `T_Lower` = sapply(shapley, function(x) round(x[1], 2)),
      `T_Mid` = sapply(shapley, function(x) round(x[2], 2)),
      `T_Upper` = sapply(shapley, function(x) round(x[3], 2))
    )
    
    colnames(df) <- c("Player", "T (Lower)", "T (Mid)", "T (Upper)")
    df
  }, rownames = FALSE)
  
  # Output: Efficiency check
  output$efficiency_check <- renderUI({
    req(input$calculate)
    
    n <- input$n_players
    players <- LETTERS[1:n]
    grand_coal <- paste(players, collapse = ",")
    
    fuzzy <- fuzzy_values()
    shapley <- shapley_values()
    
    v_N_mid <- fuzzy[[grand_coal]][2]
    sum_shapley_mid <- sum(sapply(shapley, function(x) x[2]))
    
    result <- paste0(
      "Grand Coalition v(N) Mid Value: ", round(v_N_mid, 2), "<br>",
      "Sum of Shapley Values (Mid): ", round(sum_shapley_mid, 2), "<br>",
      "Difference: ", round(abs(v_N_mid - sum_shapley_mid), 4), "<br><br>"
    )
    
    if (abs(v_N_mid - sum_shapley_mid) < 0.1) {
      result <- paste0(result, 
                       "<span style='color:green;font-weight:bold;'>✓ Group Rationality is SATISFIED!</span><br>",
                       "The grand coalition payoff is fairly distributed among all players.")
    } else {
      result <- paste0(result,
                       "<span style='color:orange;font-weight:bold;'>⚠ Group Rationality NOT satisfied. Check calculations.</span>")
    }
    
    HTML(paste0("<div style='background-color:#f5f5f5; padding:10px; border-radius:5px; font-family:monospace;'>", 
                result, "</div>"))
  })
  
  # Output: Critical alpha table
  output$alpha_table <- renderTable({
    req(input$calculate)
    
    alphas <- critical_alphas()
    fuzzy <- fuzzy_values()
    shapley <- shapley_values()
    
    df <- data.frame(
      Player = names(alphas),
      `Individual_Payoff` = sapply(names(alphas), function(p) {
        paste0("(", paste(round(fuzzy[[p]], 2), collapse = ", "), ")")
      }),
      `Shapley_Value` = sapply(names(alphas), function(p) {
        paste0("(", paste(round(shapley[[p]], 2), collapse = ", "), ")")
      }),
      `Critical_Alpha` = sapply(alphas, function(x) {
        if (is.na(x$alpha)) {
          "N/A"
        } else if (x$alpha == 0) {
          "0 (Always rational)"
        } else {
          round(x$alpha, 4)
        }
      }),
      `Interpretation` = sapply(alphas, function(x) {
        if (is.na(x$alpha)) {
          "Cannot determine"
        } else if (x$alpha == 0) {
          "Willing to join under any uncertainty"
        } else if (x$alpha < 0.5) {
          "Willing to take moderate risk"
        } else if (x$alpha < 0.8) {
          "Cautious about joining"
        } else {
          "Requires low uncertainty"
        }
      })
    )
    
    colnames(df) <- c("Player", "w(i) Individual Payoff", "T(i) Shapley Value", 
                      "α* Critical Level", "Interpretation")
    df
  }, rownames = FALSE)
  
  # Output: Graph selector
  output$graph_selector <- renderUI({
    req(input$calculate)
    
    n <- input$n_players
    players <- LETTERS[1:n]
    
    selectInput("selected_player", "Select Player:",
                choices = players,
                selected = players[1])
  })
  
  # Output: Membership function plot
  output$membership_plot <- renderPlot({
    req(input$calculate, input$selected_player)
    
    player <- input$selected_player
    fuzzy <- fuzzy_values()
    shapley <- shapley_values()
    alphas <- critical_alphas()
    
    w_vals <- fuzzy[[player]]
    T_vals <- shapley[[player]]
    alpha_info <- alphas[[player]]
    
    # Determine x limits
    all_vals <- c(w_vals, T_vals)
    xlim_range <- c(min(all_vals) - 10, max(all_vals) + 10)
    
    par(mar = c(5, 5, 3, 2))
    plot(NULL, xlim = xlim_range, ylim = c(-0.1, 1.2),
         xlab = "", ylab = "", axes = FALSE,
         main = paste("Membership Functions for Player", player))
    
    # w(player) - dashed blue line
    lines(w_vals, c(0, 1, 0), col = "blue", lwd = 2, lty = 2)
    points(w_vals, c(0, 1, 0), col = "blue", pch = 18, cex = 2)
    
    # T(player) - solid orange line
    lines(T_vals, c(0, 1, 0), col = "#C55A11", lwd = 2, lty = 1)
    points(T_vals, c(0, 1, 0), col = "#C55A11", pch = 15, cex = 1.5)
    
    # Intersection point
    if (alpha_info$valid && !is.na(alpha_info$x)) {
      x_int <- alpha_info$x
      alpha_int <- alpha_info$alpha
      
      points(x_int, alpha_int, col = "red", pch = 19, cex = 2)
      lines(c(0, x_int), c(alpha_int, alpha_int), col = "red", lty = 3, lwd = 1.5)
      lines(c(x_int, x_int), c(-0.08, alpha_int), col = "red", lty = 3, lwd = 1.5)
      
      text(5, alpha_int + 0.06, paste0("α* = ", round(alpha_int, 3)), 
           cex = 1, col = "red", font = 2)
      text(x_int, -0.12, round(x_int, 2), cex = 0.9, col = "red")
    }
    
    # Axes with arrows
    arrows(xlim_range[1], 0, xlim_range[2] - 5, 0, length = 0.1, lwd = 1.5)
    arrows(0, 0, 0, 1.15, length = 0.1, lwd = 1.5)
    
    # Axis labels
    text(xlim_range[2] - 2, -0.05, expression(italic(x)), cex = 1.2)
    text(3, 1.18, expression(mu(x)), cex = 1.2)
    
    # Y axis labels
    text(-5, 0, "0", cex = 1)
    text(-5, 1, "1", cex = 1)
    segments(-1, c(0, 1), 1, c(0, 1))
    
    # X axis ticks
    tick_seq <- seq(floor(xlim_range[1]/20)*20, ceiling(xlim_range[2]/20)*20, by = 20)
    segments(tick_seq, -0.02, tick_seq, 0.02)
    text(tick_seq, -0.07, tick_seq, cex = 0.9)
    
    # Legend
    legend("topright",
           legend = c(paste0("w(", player, ") Individual Payoff"),
                      paste0("T(", player, ") Shapley Value"),
                      ifelse(alpha_info$valid, 
                             paste0("α* = ", round(alpha_info$alpha, 3)), 
                             "No intersection")),
           col = c("blue", "#C55A11", "red"),
           lty = c(2, 1, NA), lwd = c(2, 2, NA),
           pch = c(18, 15, 19), pt.cex = c(1.5, 1.2, 1.5),
           bty = "o", bg = "white", cex = 1)
  })
  
  # Output: Graph info
  output$graph_info <- renderUI({
    req(input$calculate, input$selected_player)
    
    player <- input$selected_player
    fuzzy <- fuzzy_values()
    shapley <- shapley_values()
    alphas <- critical_alphas()
    
    result <- paste0(
      "<b>Player: ", player, "</b><br><br>",
      "Individual Payoff w(", player, ") = (", 
      paste(round(fuzzy[[player]], 2), collapse = ", "), ")<br>",
      "Shapley Value T(", player, ") = (", 
      paste(round(shapley[[player]], 2), collapse = ", "), ")<br><br>"
    )
    
    alpha_info <- alphas[[player]]
    if (alpha_info$valid) {
      result <- paste0(result, "<b>Critical α* = ", round(alpha_info$alpha, 4), "</b><br><br>")
      
      if (alpha_info$alpha < 0.5) {
        result <- paste0(result, 
                         "<i>Interpretation: Player ", player, " is relatively willing to join the coalition<br>",
                         "even under moderate uncertainty levels.</i>")
      } else {
        result <- paste0(result,
                         "<i>Interpretation: Player ", player, " is cautious and prefers to wait until<br>",
                         "uncertainty is sufficiently reduced before joining the coalition.</i>")
      }
    } else {
      result <- paste0(result, "Critical α* could not be determined.")
    }
    
    HTML(paste0("<div style='background-color:#f5f5f5; padding:10px; border-radius:5px;'>", 
                result, "</div>"))
  })
  
  # Download report
  output$download_report <- downloadHandler(
    filename = function() {
      paste("fuzzy_coalition_report_", Sys.Date(), ".txt", sep = "")
    },
    content = function(file) {
      n <- input$n_players
      players <- LETTERS[1:n]
      fuzzy <- fuzzy_values()
      shapley <- shapley_values()
      alphas <- critical_alphas()
      
      sink(file)
      cat("FUZZY COALITION GAME ANALYSIS REPORT\n")
      cat("====================================\n\n")
      cat("Date:", as.character(Sys.Date()), "\n")
      cat("Number of Players:", n, "\n")
      cat("Extension Level:", input$extension, "%\n\n")
      
      cat("FUZZY SHAPLEY VALUES\n")
      cat("--------------------\n")
      for (p in players) {
        cat("T(", p, ") = (", paste(round(shapley[[p]], 2), collapse = ", "), ")\n", sep = "")
      }
      
      cat("\nCRITICAL α-LEVELS\n")
      cat("-----------------\n")
      for (p in players) {
        alpha_info <- alphas[[p]]
        if (alpha_info$valid) {
          cat("Player", p, ": α* =", round(alpha_info$alpha, 4), "\n")
        } else {
          cat("Player", p, ": α* = N/A\n")
        }
      }
      
      sink()
    }
  )
}

# ============================================================
# RUN APP
# ============================================================

shinyApp(ui = ui, server = server)