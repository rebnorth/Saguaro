library(shiny)
library(ggplot2)
library(dplyr)
library(scales)
library(tidyr)
library(rsconnect)
# ============================
# 1. MODEL PARAMETERS & FUNCTIONS (Updated with Ecological Impact)
# ============================
# --- Saguaro Mortality Parameters ---
POP_N <- 5000
class_probs <- c(Juvenile = 0.35, Subadult = 0.40, Adult = 0.25)
class_counts <- round(POP_N * class_probs)

# Mortality curve parameters
MAX_MORTALITY <- 0.95 # asymptotic cap
K <- 0.08 # growth rate (adjust for steepness)

# Size-class sensitivity multipliers
sens <- c(Juvenile = 1.00, Subadult = 0.65, Adult = 0.45)

# Time multipliers
time_mult <- c(week = 0.80, month3 = 1.20, month6 = 1.50)

# --- Ecological Impact Parameters ---
DEPENDENCY_N <- 2000
dependency_probs <- c(`Highly Dependent` = 0.15, `Moderately Dependent` = 0.50, `Low Dependence` = 0.35)
dependency_counts <- round(DEPENDENCY_N * dependency_probs)

# Ecological sensitivity multipliers
impact_sens <- c(`Highly Dependent` = 1.00, `Moderately Dependent` = 0.65, `Low Dependence` = 0.45)

# Mortality function (limitless projection)
mortality_fun <- function(H) {
  MAX_MORTALITY * (1 - exp(-K * H))
}

# Compute mortality probabilities for given H (Saguaro)
mortality_probs <- function(H) {
  base <- mortality_fun(H)
  expand.grid(
    size_class = names(class_counts),
    horizon = names(time_mult),
    stringsAsFactors = FALSE
  ) |>
    mutate(
      p = pmin(base * sens[size_class] * time_mult[horizon], MAX_MORTALITY)
    )
}

expected_deaths <- function(H) {
  probs <- mortality_probs(H)
  probs |>
    mutate(
      class_n = class_counts[size_class],
      deaths = round(class_n * p)
    )
}

simulate_deaths <- function(H, seed = 42) {
  set.seed(seed)
  probs <- mortality_probs(H)
  probs |>
    rowwise() |>
    mutate(
      class_n = class_counts[size_class],
      deaths = rbinom(1, size = class_n, prob = p)
    ) |>
    ungroup()
}

# Compute ecological impact probabilities for given H
ecological_impact_probs <- function(H) {
  base <- mortality_fun(H)
  expand.grid(
    dependency_class = names(dependency_counts),
    horizon = names(time_mult),
    stringsAsFactors = FALSE
  ) |>
    mutate(
      p = pmin(base * impact_sens[dependency_class] * time_mult[horizon], MAX_MORTALITY)
    )
}

# Compute expected number of affected individuals
expected_ecological_impact <- function(H) {
  probs <- ecological_impact_probs(H)
  probs |>
    mutate(
      class_n = dependency_counts[dependency_class],
      affected = round(class_n * p)
    )
}

# ============================
# 2. USER INTERFACE (UI) - INPUTS ON THE RIGHT
# ============================
ui <- navbarPage(
  "Keystone Species Impact Simulator",
  
  # ---- Tab 1: Simulator ----
  tabPanel("Simulator",
           sidebarLayout(position = "right",
                         
                         # LEFT SIDE (Main Panel - Outputs)
                         mainPanel(
                           # Saguaro Mortality Section
                           h3("Saguaro Mortality Projections"),
                           uiOutput("cumulativeBox"),
                           fluidRow(
                             column(4, plotOutput("plot_week", height = 280)),
                             column(4, plotOutput("plot_month3", height = 280)),
                             column(4, plotOutput("plot_month6", height = 280))
                           ),
                           
                           tags$hr(),
                           
                           # Ecological Impact Section
                           h3("Cascading Ecological Impact Projections"),
                           uiOutput("cumulativeImpactBox"),
                           plotOutput("curvePlot", height = 300),
                           tags$br()
                         ),
                         
                         # RIGHT SIDE (Sidebar Panel - Inputs)
                         sidebarPanel(
                           sliderInput("hot_nights", "Consecutive hot nights:", min = 1, max = 100, value = 16),
                           checkboxInput("stochastic", "Use a Real-World Event (Simulated)", FALSE),
                           downloadButton("download_csv", "Download results"),
                           tags$hr(),
                           helpText(paste("Base Impact Curve: P(H) = ", MAX_MORTALITY, " × (1 - exp(-", K, " × H))", sep = ""))
                         )
           ) # Closes sidebarLayout
  ),
  # ---- Tab 2: About the Model ----
  tabPanel("About the Model",
           fluidPage(
             h2("Saguaro as a Keystone Species"),
             
             # Row for Image on Left, Text on Right
             fluidRow(
               column(6, # Column for the image and caption
                      tags$figure(
                        tags$img(
                          src = "saguarowithowlnest.jpg",
                          width = "75%",
                          style = "border-radius: 8px;"
                        ),
                        tags$figcaption(
                          tags$b("Photographer: Becky North, 04/2023, Phoenix, AZ"),
                          tags$br(),
                          "Caption: Mature Saguaro cactus with owl nesting in the arms."
                        )
                      )
               ),
               column(6, # Column for the text
                      h4("Keystone Species"),
                      p("Keystone species are instrumental to ecosystem health and biodiversity. The disappearance of a keystone species can cause a cascading effect, leading to ecosystem degradation and, ultimately, full ecosystem collapse (National Geographic Society, 2023)."),
                      p("The Saguaro cactus is a keystone species, with more than 100 taxonomic groups in the Sonoran Desert reliant on its existence. This species utilizes the highly efficient Crassulacea Acid Metabolism (CAM) photosynthesis pathway. Used by succulent species, this process involves CO2 uptake at night, which is then stored for use by the plant during daylight hours (Forseth, 2010)."),
                      h4("How climate change impacts nightly lows and its impact on the Sonoran Desert ecosystem"),
                      p("Hotter summer days are part of our new normal with the global rise in average temperatures. However, higher nighttime temperatures have already had an impact in the Sonoran Desert of the Southwest."),
                      p("In 2023, Phoenix, AZ experienced a record-breaking number (16) of consecutive nights that did not drop below 90° F, effectively starving Saguaros by preventing CAM photosynthesis (Davidson, 2023). This caused many immature Saguaros to die relatively quickly, and it spurred the onset of a slow death for numerous mature individuals that would take months to realize completely."),
                      p("This model is meant to illustrate the potential consequences of high nightly lows for the Sonoran Desert's iconic Saguaro Cactus, as well as to indicate the ramifications of its loss for ecologically dependent species.")
               )
             ),
             
             tags$hr(), # Separator line
             
             h3("Model Assumptions"),
             tags$ul(
               tags$li("Saguaro mortality increases with consecutive hot nights following a saturating curve."),
               tags$li("Saguaro juveniles are most vulnerable; adults are more resilient but still affected."),
               tags$li("Time horizons (1 week, 3 months, 6 months) represent cumulative CAM starvation risk."),
               tags$li("Ecological impact increases with consecutive hot nights following a saturating curve."),
               tags$li("Species with high dependence (e.g., Saguaros as primary food source) are most vulnerable.")
             ),
             h3("Interpreting the Graphs"),
             p("Each bar chart shows expected Saguaro deaths by size class for the selected number of hot nights. The cumulative total at 6 months illustrates long-term impact."),
             p("The Base Ecological Impact Curves shows the expected or simulated affected individuals categorized by their Saguaro dependence level. The cumulative total at 6 months illustrates possible long-term, cascading ecological failure."),
             h3("Important Notes"),
             tags$ul(
               tags$li("This is a fictionalized model for educational purposes."),
               tags$li("Parameters can be adjusted to explore different scenarios."),
               tags$li("Real-world outcomes depend on many factors: soil moisture, microclimate, and plant health.")
             ),
             h3("References"),
             tags$ul(
               tags$li(
                 "Davidson, O. (2023, October 23). ",
                 tags$em("The slow death of a desert giant."),
                 " Yale Climate Connections. ",
                 tags$a(
                   href = "https://yaleclimateconnections.org/2023/10/the-slow-death-of-a-desert-giant/",
                   "View Article"
                 )
               ),
               tags$li(
                 "Forseth, I. (2010). ",
                 tags$em("The Ecology of Photosynthetic Pathways."),
                 " Www.nature.com. ",
                 tags$a(
                   href = "https://www.nature.com/scitable/knowledge/library/the-ecology-of-photosynthetic-pathways-15785165/",
                   "Retrieved from Nature Website"
                 )
               ),
               tags$li(
                 "National Geographic Society. (2023, May 9). ",
                 tags$em("Keystone species."),
                 " National Geographic. ",
                 tags$a(
                   href = "https://education.nationalgeographic.org/resource/keystone-species/",
                   "View Article"
                 )
               ),
               tags$li(
                 "Southwest Biological Science Center. (2023, July 28). ",
                 tags$em("The iconic giant saguaro cactus in the Sonoran Desert."),
                 tags$a(
                   href = "https://www.usgs.gov/centers/southwest-biological-science-center/science/iconic-giant-saguaro-cactus-sonoran-desert",
                   "Retrieved from USGS Website"
                 )
               )
             )
           )
  ),
  # ---- Tab 3: Model Calculations ----
  tabPanel("Model Calculations",
           fluidPage(
             h2("Understanding the Calculations"),
             p("The model uses an equation derived from a Gompertz curve (or similar growth/decay models) to determine the probability of impact, which is then scaled based on the organism's sensitivity and the time horizon. The simulation involves three main steps, each resulting in a final count (deaths or affected individuals)."),
             
             tags$hr(),
             
             h3("1. Core Impact Probability (The Base Curve)"),
             p("The model assumes that the likelihood of negative impact (mortality for saguaros, or negative ecological outcome for dependent species) **saturates** as the number of consecutive hot nights (H) increases."),
             
             p("The base probability of impact, $P(H)$, is calculated using the ", tags$code("mortality_fun(H)"), ":"),
             
             tags$div(
               withMathJax(
                 tags$p(
                   "$$P(H) = \\text{MAX\\_MORTALITY} \\times \\left(1 - e^{-K \\times H}\\right)$$"
                 )
               )
             ),
             
             tags$ul(
               tags$li(tags$b("H (Input):"), " The number of Consecutive hot nights (your slider input)."),
               tags$li(tags$b("MAX_MORTALITY (0.95):"), " The maximum asymptotic probability of impact (cap)."),
               tags$li(tags$b("K (0.08):"), " The growth rate or steepness factor, which determines how quickly the probability rises.")
             ),
             
             tags$hr(),
             
             h3("2. Final Probability Calculation"),
             p("This step takes the base probability, $P(H)$, and applies two scaling factors (Sensitivity and Time Horizon) to find the final probability of impact, $P_{\\text{final}}$. The result is capped at ", tags$code("MAX_MORTALITY"), " (0.95)."),
             
             tags$div(
               withMathJax(
                 tags$p(
                   "$$P_{\\text{final}} = \\min \\left( P(H) \\times \\text{Sensitivity} \\times \\text{Time Multiplier}, \\text{MAX\\_MORTALITY} \\right)$$"
                 )
               )
             ),
             
             tags$hr(),
             
             h3("3. Calculating Expected Counts"),
             p("The final step determines the expected number of outcomes (deaths or affected individuals) by multiplying the final probability, $P_{\\text{final}}$, by the starting population count for that specific class, and rounding the result."),
             
             tags$div(
               withMathJax(
                 tags$p(
                   "$$\\text{Expected Count} = \\text{Round}\\left( P_{\\text{final}} \\times \\mathbf{\\text{Initial Population Count}} \\right)$$"
                 )
               )
             ),
             
             tags$p(tags$em("Note: When the 'Use a Real-World Event' checkbox is selected, the model replaces this final step with a binomial random simulation (rbinom) to generate stochastic (random) counts instead of expected (deterministic) counts."))
           )
  ) 
) 
# ============================
# 3. SERVER LOGIC 
# ============================
server <- function(input, output, session) {
  CLASS_LEVELS <- c("Juvenile", "Subadult", "Adult")
  DEPENDENCY_LEVELS <- c("Highly Dependent", "Moderately Dependent", "Low Dependence")
  
  # Reactive object for Saguaro death data (Expected or Stochastic)
  death_data <- reactive({
    H <- input$hot_nights
    
    data <- if (input$stochastic) simulate_deaths(H) else expected_deaths(H)
    
    # Clean up and prepare for plotting
    data |>
      mutate(size_class = factor(size_class, levels = CLASS_LEVELS))
  })
  
  # Reactive object for Ecological Impact data (Always Expected for simplicity)
  impact_data <- reactive({
    H <- input$hot_nights
    # Ecological impact is assumed to be deterministic for this version
    data <- expected_ecological_impact(H)
    
    # Clean up and prepare for plotting
    data |>
      mutate(dependency_class = factor(dependency_class, levels = DEPENDENCY_LEVELS))
  })
  
  # --------------------
  # Saguaro Cumulative Total Display Box
  # --------------------
  output$cumulativeBox <- renderUI({
    total_deaths <- death_data() |>
      filter(horizon == "month6") |>
      pull(deaths) |>
      sum()
    
    p_died <- total_deaths / POP_N * 100
    
    # Conditional formatting for high mortality
    color <- if (p_died >= 20) "red" else if (p_died >= 10) "orange" else "green"
    
    div(
      h4(
        paste("Total Saguaro Deaths (6-month):", format(total_deaths, big.mark = ",")),
        style = paste("color:", color)
      ),
      p(paste0(round(p_died, 2), "% of Saguaro Population (N=", format(POP_N, big.mark = ","), ")")),
      style = "padding: 10px; border: 1px solid #ccc; border-radius: 5px; margin-bottom: 20px; background-color: #f9f9f9;"
    )
  })
  
  # --------------------
  # Ecological Impact Cumulative Total Display Box
  # --------------------
  output$cumulativeImpactBox <- renderUI({
    total_affected <- impact_data() |>
      filter(horizon == "month6") |>
      pull(affected) |>
      sum()
    
    p_affected <- total_affected / DEPENDENCY_N * 100
    
    # Conditional formatting for high impact
    color <- if (p_affected >= 50) "red" else if (p_affected >= 30) "orange" else "green"
    
    div(
      h4(
        paste("Total Dependent Individuals Affected (6-month):", format(total_affected, big.mark = ",")),
        style = paste("color:", color)
      ),
      p(paste0(round(p_affected, 2), "% of Dependent Population (N=", format(DEPENDENCY_N, big.mark = ","), ")")),
      style = "padding: 10px; border: 1px solid #ccc; border-radius: 5px; margin-bottom: 20px; background-color: #f9f9f9;"
    )
  })
  
  # --------------------
  # Plot Rendering Functions (Saguaro)
  # --------------------
  
  # Base plotting function for Saguaro deaths
  plot_horizon <- function(data, h_filter, title) { 
    data |> 
      filter(horizon == h_filter) |> 
      ggplot(aes(x = size_class, y = deaths, fill = size_class)) + 
      geom_bar(stat = "identity") + 
      scale_y_continuous(labels = scales::comma) + 
      coord_cartesian(ylim = c(0, 1800)) + 
      labs( 
        title = title, 
        x = "Size Class", 
        y = "Deaths", 
        fill = "Class" 
      ) + 
      theme_minimal() + 
      theme(legend.position = "none", plot.title = element_text(size = 12, face = "bold")) 
  }
  
  output$plot_week <- renderPlot({
    plot_horizon(death_data(), "week", "1 Week Projection")
  })
  
  output$plot_month3 <- renderPlot({
    plot_horizon(death_data(), "month3", "3 Month Projection")
  })
  
  output$plot_month6 <- renderPlot({
    plot_horizon(death_data(), "month6", "6 Month Projection")
  })
  
  
  # --------------------
  # Base Impact Curves Plot (global impact_sens)
  # --------------------
  output$curvePlot <- renderPlot({
    
    # 1. Define H values for the continuous curve
    H_values <- 1:100
    base_p <- mortality_fun(H_values)
    
    # 2. Calculate the final probability for ALL three classes
    curve_data <- expand.grid(H = H_values, stringsAsFactors = FALSE) |>
      mutate(base_p = mortality_fun(H)) |>
      # Calculate P_final for each class using the globally defined impact_sens
      mutate(
        `Highly Dependent` = pmin(base_p * impact_sens["Highly Dependent"], MAX_MORTALITY),
        `Moderately Dependent` = pmin(base_p * impact_sens["Moderately Dependent"], MAX_MORTALITY),
        `Low Dependence` = pmin(base_p * impact_sens["Low Dependence"], MAX_MORTALITY)
      ) |>
      # Convert from wide to long format for ggplot
      tidyr::pivot_longer(
        cols = all_of(DEPENDENCY_LEVELS),
        names_to = "Dependency_Class",
        values_to = "Impact_Probability"
      ) |>
      mutate(Dependency_Class = factor(Dependency_Class, levels = DEPENDENCY_LEVELS))
    
    # 3. Data for the current H selection (to highlight a point)
    current_H <- input$hot_nights
    current_base_p <- curve_data |>
      filter(H == current_H, Dependency_Class == "Highly Dependent")
    
    # 4. Generate the plot
    ggplot(curve_data, aes(x = H, y = Impact_Probability, color = Dependency_Class)) +
      geom_line(linewidth = 1.2) +
      
      # Highlight the user's current input on the most sensitive curve
      geom_point(data = current_base_p, color = "red", size = 4) +
      geom_text(data = current_base_p,
                aes(label = paste0("H=", current_H, "\nBase P=", round(Impact_Probability, 2))),
                vjust = -1, hjust = -0.05, color = "red", size = 4) +
      scale_y_continuous(labels = percent) +
      scale_color_brewer(palette = "Set1") + # Use a distinct color palette
      labs(
        title = "Base Impact Curve by Dependency Class",
        x = "Consecutive Hot Nights (H)",
        y = "Base Impact Probability P(H)",
        color = "Dependency Class"
      ) +
      theme_minimal() +
      theme(plot.title = element_text(size = 14, face = "bold"))
  })
  # --------------------
  # Download Handler
  # --------------------
  output$download_csv <- downloadHandler(
    filename = function() {
      paste("saguaro-impact-results-H", input$hot_nights, "-", Sys.Date(), ".csv", sep="")
    },
    content = function(file) {
      # Combine Saguaro and Ecological Impact data
      saguaro_data <- death_data() |>
        select(size_class, horizon, deaths, p, class_n) |>
        rename(
          Population_Type = size_class,
          Population_N = class_n,
          Mortality_Prob = p,
          Outcome_Count = deaths
        )
      
      ecological_data <- impact_data() |>
        select(dependency_class, horizon, affected, p, class_n) |>
        rename(
          Population_Type = dependency_class,
          Population_N = class_n,
          Mortality_Prob = p,
          Outcome_Count = affected
        )
      
      # Combine and add context columns
      data_to_save <- bind_rows(
        mutate(saguaro_data, Population_Group = "Saguaro Mortality"),
        mutate(ecological_data, Population_Group = "Ecological Impact")
      ) |>
        mutate(
          hot_nights = input$hot_nights,
          stochastic_run = input$stochastic
        ) |>
        select(hot_nights, stochastic_run, Population_Group, Population_Type, Population_N, horizon, Mortality_Prob, Outcome_Count)
      
      write.csv(data_to_save, file, row.names = FALSE)
    }
  )
}

# ============================
# 4. RUN THE APP
# ============================
shinyApp(ui = ui, server = server)
