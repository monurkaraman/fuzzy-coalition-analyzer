# ============================================================
# FUZZY COALITION GAME ANALYZER
# R Shiny Application
# Based on: "Determining Risk Levels to Enter a Coalition
#           in Multiplayer Fuzzy Cooperative Games"
# Membership functions: triangular, trapezoidal, gaussian
# (unified L-R representation)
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

# ------------------------------------------------------------
# L-R fuzzy numbers
# Every fuzzy number is stored as c(l, r, a, b):
#   l, r : left and right ends of the core (l = r for triangular/gaussian)
#   a, b : left and right spreads
# Triangular  (A_L, A_M, A_H)        -> (A_M, A_M, A_M - A_L, A_H - A_M)
# Trapezoidal (A_L, A_M1, A_M2, A_H) -> (A_M1, A_M2, A_M1 - A_L, A_H - A_M2)
# Gaussian    (A_M, sigma)           -> (A_M, A_M, sigma, sigma)
# ------------------------------------------------------------

# Shape function L(k) and its inverse
shape_L <- function(k, type) {
  if (type == "gaussian") exp(-k^2 / 2) else pmax(0, 1 - k)
}
shape_L_inv <- function(alpha, type) {
  if (type == "gaussian") sqrt(-2 * log(alpha)) else 1 - alpha
}

# Fuzzification of a crisp (mid) value with extension ext (0-1)
# d = ext * mid is the half-width of the triangular support
fuzzify <- function(mid, ext, type = "triangular", rho = 0.25, kappa = 0.4) {
  d <- ext * mid
  switch(type,
         triangular  = c(mid, mid, d, d),
         trapezoidal = c(mid - rho * d, mid + rho * d, (1 - rho) * d, (1 - rho) * d),
         gaussian    = c(mid, mid, kappa * d, kappa * d))
}

# Fuzzy addition: add the parameters
fuzzy_add <- function(f1, f2) {
  f1 + f2
}

# Fuzzy subtraction: X - Y = (l1 - r2, r1 - l2, a1 + b2, b1 + a2)
fuzzy_subtract <- function(f1, f2) {
  c(f1[1] - f2[2], f1[2] - f2[1], f1[3] + f2[4], f1[4] + f2[3])
}

# Scalar multiplication (s > 0)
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
  shapley <- c(0, 0, 0, 0)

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
          v_without <- c(0, 0, 0, 0)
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

# Critical alpha (unified L-R rule, left branches)
#   k* = (m_T - m_w) / (s_T - s_w),  alpha* = L(k*)
#   m = left end of the core, s = left spread
find_critical_alpha <- function(w_vals, T_vals, type = "triangular") {
  m_w <- w_vals[1]; s_w <- w_vals[3]
  m_T <- T_vals[1]; s_T <- T_vals[3]

  # T(i) does not lie to the right of w(i): no alpha level is attainable
  if (m_T <= m_w + 1e-10) {
    return(list(x = NA, alpha = NA, valid = FALSE))
  }
  # Left spread of T(i) not wider than w(i): rational at every level
  if (s_T <= s_w + 1e-10) {
    return(list(x = NA, alpha = 0, valid = TRUE))
  }

  k_star <- (m_T - m_w) / (s_T - s_w)
  alpha <- shape_L(k_star, type)
  if (alpha <= 0) {
    return(list(x = NA, alpha = 0, valid = TRUE))
  }
  x_int <- m_T - s_T * k_star
  return(list(x = x_int, alpha = alpha, valid = TRUE))
}

# Membership degree of x for an L-R number
membership <- function(x, f, type) {
  l <- f[1]; r <- f[2]; a <- f[3]; b <- f[4]
  mu <- rep(1, length(x))
  left <- x < l; right <- x > r
  mu[left]  <- if (a > 0) shape_L((l - x[left]) / a, type) else 0
  mu[right] <- if (b > 0) shape_L((x[right] - r) / b, type) else 0
  mu
}

# Parameters shown to the user, in the notation of the paper
param_names <- function(type) {
  switch(type,
         triangular  = c("Lower", "Mid", "Upper"),
         trapezoidal = c("Lower", "Mid1", "Mid2", "Upper"),
         gaussian    = c("Mid", "Spread (σ)"))
}
lr_to_params <- function(f, type) {
  switch(type,
         triangular  = c(f[1] - f[3], f[1], f[2] + f[4]),
         trapezoidal = c(f[1] - f[3], f[1], f[2], f[2] + f[4]),
         gaussian    = c(f[1], f[3]))
}
params_text <- function(f, type) {
  paste0("(", paste(round(lr_to_params(f, type), 2), collapse = ", "), ")")
}

type_label <- function(type) {
  switch(type, triangular = "Triangular", trapezoidal = "Trapezoidal",
         gaussian = "Gaussian")
}

# Case study of the paper (medians of the expert assessments)
case_study_values <- c(
  "A" = 20, "B" = 20, "C" = 17, "D" = 5,
  "A,B" = 60, "A,C" = 48, "A,D" = 40, "B,C" = 50, "B,D" = 26, "C,D" = 25,
  "A,B,C" = 85, "A,B,D" = 75, "A,C,D" = 75, "B,C,D" = 60,
  "A,B,C,D" = 95
)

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

      selectInput("mf_type", "Membership Function:",
                  choices = c("Triangular" = "triangular",
                              "Trapezoidal" = "trapezoidal",
                              "Gaussian" = "gaussian"),
                  selected = "triangular"),
      conditionalPanel(
        condition = "input.mf_type == 'trapezoidal'",
        numericInput("rho", "Core width coefficient (ρ):",
                     value = 0.25, min = 0, max = 0.95, step = 0.05)
      ),
      conditionalPanel(
        condition = "input.mf_type == 'gaussian'",
        numericInput("kappa", "Spread coefficient (κ):",
                     value = 0.4, min = 0.05, max = 1, step = 0.05)
      ),
      p(class = "info-text",
        "All shapes share the same mid value and extension. Trapezoidal: the core covers ρ of the extension on each side. Gaussian: σ = κ × extension."),

      hr(),

      h4("2. Coalition Values"),
      p(class = "info-text",
        "Enter the crisp (mid) values for each coalition. Values will be fuzzified automatically."),
      actionButton("load_case", "Load Case Study Values",
                   class = "btn-default btn-sm"),
      br(), br(),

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
                       Lower α* means the player is more willing to join even under high uncertainty.
                       \"–\" means that no α-level guarantees an absolute gain from the coalition.")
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
                 p("The Fuzzy Shapley Value T(i) represents each player's expected payoff
                   from the grand coalition under uncertainty. It is reported in the parameters
                   of the selected membership function:"),
                 tags$ul(
                   tags$li("Triangular (Lower, Mid, Upper): pessimistic, most likely and optimistic estimates"),
                   tags$li("Trapezoidal (Lower, Mid1, Mid2, Upper): Mid1–Mid2 is the interval of most likely values"),
                   tags$li("Gaussian (Mid, σ): most likely value and spread")
                 ),

                 h5("Critical α-Level (α*)"),
                 p("The critical α-level indicates when coalition participation becomes rational:"),
                 tags$ul(
                   tags$li("α* close to 0: Player is willing to join even under high uncertainty"),
                   tags$li("α* close to 1: Player requires low uncertainty before joining"),
                   tags$li("Higher payoff players typically have lower α* values"),
                   tags$li("No α* (–): no α-level can guarantee an absolute gain from the coalition")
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
                   tags$li("Coalition values are fuzzified using triangular, trapezoidal or gaussian membership functions (L-R fuzzy numbers)"),
                   tags$li("Fuzzy Shapley values are calculated using L-R fuzzy arithmetic"),
                   tags$li("Critical α-levels are determined by comparing individual payoffs with Shapley values"),
                   tags$li("The intersection point of membership functions defines the risk threshold: α* = L(k*), k* = (m_T − m_w)/(s_T − s_w)")
                 ),

                 h5("References"),
                 p("Dubois, D., & Prade, H. (1980). Fuzzy sets and systems: Theory and applications. Academic Press."),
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

  # Load the case study of the paper (4 players)
  observeEvent(input$load_case, {
    updateNumericInput(session, "n_players", value = 4)
    shinyjs::delay(300, {
      for (nm in names(case_study_values)) {
        updateNumericInput(session, paste0("coal_", gsub(",", "_", nm)),
                           value = unname(case_study_values[nm]))
      }
    })
  })

  # Selected membership function and its parameter
  mf <- reactive({
    req(input$calculate)
    isolate(list(type = input$mf_type,
                 rho = ifelse(is.null(input$rho), 0.25, input$rho),
                 kappa = ifelse(is.null(input$kappa), 0.4, input$kappa)))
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

  # Reactive: Calculate fuzzy values (L-R form)
  fuzzy_values <- eventReactive(input$calculate, {
    crisp <- coalition_values()
    ext <- input$extension / 100
    m <- list(type = input$mf_type,
              rho = ifelse(is.null(input$rho), 0.25, input$rho),
              kappa = ifelse(is.null(input$kappa), 0.4, input$kappa))

    fuzzy <- list()
    for (name in names(crisp)) {
      fuzzy[[name]] <- fuzzify(crisp[[name]], ext, m$type, m$rho, m$kappa)
    }

    return(fuzzy)
  })

  # Reactive: Calculate Shapley values
  shapley_values <- reactive({
    req(input$calculate)

    fuzzy <- fuzzy_values()
    players <- names(fuzzy)[nchar(names(fuzzy)) == 1]

    shapley <- list()
    for (p in players) {
      shapley[[p]] <- calculate_fuzzy_shapley(p, players, fuzzy)
    }

    return(shapley)
  })

  # Reactive: Calculate critical alpha values
  critical_alphas <- reactive({
    req(input$calculate)

    fuzzy <- fuzzy_values()
    shapley <- shapley_values()
    type <- mf()$type

    alphas <- list()
    for (p in names(shapley)) {
      w_p <- fuzzy[[p]]  # Individual payoff
      T_p <- shapley[[p]]  # Shapley value

      alphas[[p]] <- find_critical_alpha(w_p, T_p, type)
    }

    return(alphas)
  })

  # Output: Fuzzy coalitions table
  output$fuzzy_coalitions_table <- renderTable({
    req(input$calculate)

    fuzzy <- fuzzy_values()
    type <- mf()$type

    pars <- t(sapply(fuzzy, lr_to_params, type = type))
    df <- data.frame(Coalition = names(fuzzy), round(pars, 2),
                     check.names = FALSE)
    colnames(df) <- c("Coalition", param_names(type))
    df
  }, rownames = FALSE)

  # Output: Shapley values table
  output$shapley_table <- renderTable({
    req(input$calculate)

    shapley <- shapley_values()
    type <- mf()$type

    pars <- t(sapply(shapley, lr_to_params, type = type))
    df <- data.frame(Player = names(shapley), round(pars, 2),
                     check.names = FALSE)
    colnames(df) <- c("Player", paste0("T (", param_names(type), ")"))
    df
  }, rownames = FALSE)

  # Output: Efficiency check (core centres are additive)
  output$efficiency_check <- renderUI({
    req(input$calculate)

    fuzzy <- fuzzy_values()
    shapley <- shapley_values()
    grand_coal <- paste(names(shapley), collapse = ",")

    v_N_mid <- mean(fuzzy[[grand_coal]][1:2])
    sum_shapley_mid <- sum(sapply(shapley, function(x) mean(x[1:2])))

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
    type <- mf()$type

    df <- data.frame(
      Player = names(alphas),
      `Individual_Payoff` = sapply(names(alphas), function(p) params_text(fuzzy[[p]], type)),
      `Shapley_Value` = sapply(names(alphas), function(p) params_text(shapley[[p]], type)),
      `Critical_Alpha` = sapply(alphas, function(x) {
        if (is.na(x$alpha)) {
          "–"
        } else if (x$alpha == 0) {
          "0 (Always rational)"
        } else {
          format(round(x$alpha, 3), nsmall = 3)
        }
      }),
      `Interpretation` = sapply(alphas, function(x) {
        if (is.na(x$alpha)) {
          "No α-level guarantees an absolute gain"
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

    players <- names(shapley_values())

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
    type <- mf()$type

    w_vals <- fuzzy[[player]]
    T_vals <- shapley[[player]]
    alpha_info <- alphas[[player]]

    # Support used for drawing (gaussian: centre +/- 3 sigma)
    reach <- if (type == "gaussian") 3 else 1
    supp <- function(f) c(f[1] - reach * f[3], f[2] + reach * f[4])

    # Determine x limits
    all_vals <- c(supp(w_vals), supp(T_vals), 0)
    xlim_range <- c(min(all_vals) - 10, max(all_vals) + 10)

    par(mar = c(5, 5, 3, 2))
    plot(NULL, xlim = xlim_range, ylim = c(-0.1, 1.2),
         xlab = "", ylab = "", axes = FALSE,
         main = paste0("Membership Functions for Player ", player,
                       " (", type_label(type), ")"))

    # Corner points of the membership functions
    knots <- function(f) {
      if (type == "gaussian") return(list(x = f[1], y = 1))
      if (type == "triangular") return(list(x = c(f[1] - f[3], f[1], f[2] + f[4]), y = c(0, 1, 0)))
      list(x = c(f[1] - f[3], f[1], f[2], f[2] + f[4]), y = c(0, 1, 1, 0))
    }
    draw_mf <- function(f, col, lty, pch, cex) {
      s <- supp(f)
      xs <- seq(s[1], s[2], length.out = 400)
      lines(xs, membership(xs, f, type), col = col, lwd = 2, lty = lty)
      k <- knots(f)
      points(k$x, k$y, col = col, pch = pch, cex = cex)
    }

    # w(player) - dashed blue line
    draw_mf(w_vals, "blue", 2, 18, 2)

    # T(player) - solid orange line
    draw_mf(T_vals, "#C55A11", 1, 15, 1.5)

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
    type <- mf()$type

    result <- paste0(
      "<b>Player: ", player, "</b> (", type_label(type), " membership function)<br><br>",
      "Individual Payoff w(", player, ") = ", params_text(fuzzy[[player]], type), "<br>",
      "Shapley Value T(", player, ") = ", params_text(shapley[[player]], type), "<br><br>"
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
      result <- paste0(result, "Critical α* could not be determined: no α-level guarantees an absolute gain from the coalition.")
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
      fuzzy <- fuzzy_values()
      shapley <- shapley_values()
      alphas <- critical_alphas()
      m <- mf()
      players <- names(shapley)

      sink(file)
      cat("FUZZY COALITION GAME ANALYSIS REPORT\n")
      cat("====================================\n\n")
      cat("Date:", as.character(Sys.Date()), "\n")
      cat("Number of Players:", length(players), "\n")
      cat("Extension Level:", input$extension, "%\n")
      cat("Membership Function:", type_label(m$type))
      if (m$type == "trapezoidal") cat(" (rho =", m$rho, ")")
      if (m$type == "gaussian") cat(" (kappa =", m$kappa, ")")
      cat("\nParameters:", paste(param_names(m$type), collapse = ", "), "\n\n")

      cat("FUZZY SHAPLEY VALUES\n")
      cat("--------------------\n")
      for (p in players) {
        cat("T(", p, ") = ", params_text(shapley[[p]], m$type), "\n", sep = "")
      }

      cat("\nCRITICAL α-LEVELS\n")
      cat("-----------------\n")
      for (p in players) {
        alpha_info <- alphas[[p]]
        if (alpha_info$valid) {
          cat("Player", p, ": α* =", round(alpha_info$alpha, 4), "\n")
        } else {
          cat("Player", p, ": α* = N/A (no α-level guarantees an absolute gain)\n")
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
