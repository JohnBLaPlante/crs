library(shiny)
library(bslib)
library(tidyverse)
library(scales)
library(bsicons)




# ── Simulated data ─────────────────────────────────────────────────────────────

set.seed(6142)

divisions <- c(
  "American Law",
  "Domestic Social Policy",
  "Foreign Affairs, Defense & Trade",
  "Government & Finance",
  "Resources, Science & Industry"
)

product_types <- c("Policy Report", "Legal Memo", "Comparative Analysis", "Testimony Support")

years <- 2015:2024

crs_data <- expand_grid(
  year         = years,
  division     = divisions,
  product_type = product_types
) |>
  mutate(
    base_volume = case_when(
      division == "Domestic Social Policy"           ~ 280,
      division == "Foreign Affairs, Defense & Trade" ~ 240,
      division == "Government & Finance"             ~ 220,
      division == "American Law"                     ~ 180,
      TRUE                                           ~ 160
    ),
    volume = round(
      base_volume *
        (1 + 0.03 * (year - 2015)) *
        runif(n(), 0.75, 1.25)
    )
  )

bills <- tibble(
  bill_id    = paste0("H.R. ", sample(1000:9999, 80)),
  division   = sample(divisions, 80, replace = TRUE),
  sections   = rpois(80, lambda = 12),
  agencies   = rpois(80, lambda = 4),
  cross_div  = rbinom(80, size = 1, prob = 0.35),
  complexity = round(
    0.4 * rpois(80, 12) + 0.4 * rpois(80, 4) * 3 + 0.2 * rbinom(80, 1, 0.35) * 10 +
      rnorm(80, 0, 2),
    1
  )
) |>
  mutate(complexity = pmax(complexity, 1))

# ── UI ─────────────────────────────────────────────────────────────────────────

ui <- page_navbar(
  title = "CRS Research Analytics",
  theme = bs_theme(
    version   = 5,
    bootswatch = "flatly",
    primary   = "#2C6E8A"
  ),
  fillable = TRUE,

  # ── Tab 1: Overview ──
  nav_panel(
    title = "Overview",
    icon  = bs_icon("house"),
    layout_column_wrap(
      width  = 1 / 4,
      fill   = FALSE,
      value_box(
        title = "Research Divisions",
        value = "5",
        showcase = bs_icon("diagram-3"),
        theme = "primary"
      ),
      value_box(
        title = "Product Types",
        value = "4",
        showcase = bs_icon("file-earmark-text"),
        theme = "info"
      ),
      value_box(
        title = "Years of Data",
        value = "10",
        showcase = bs_icon("calendar-range"),
        theme = "success"
      ),
      value_box(
        title = "Simulated Bills",
        value = "80",
        showcase = bs_icon("clipboard2-data"),
        theme = "warning"
      )
    ),
    card(
      card_header("About This Dashboard"),
      card_body(
        p(
          "The Congressional Research Service (CRS) provides nonpartisan policy analysis,",
          "legal research, and expert support across all stages of the legislative process.",
          "This dashboard illustrates how Posit Workbench enables CRS analysts to explore,",
          "visualize, and share research findings interactively."
        ),
        p(
          strong("All data is simulated for demonstration purposes."),
          "The patterns shown here are representative of the types of analyses CRS produces."
        ),
        tags$ul(
          tags$li(strong("Report Volume:"), " Track research output by division and product type over time."),
          tags$li(strong("Complexity Analysis:"), " Explore legislative complexity across CRS divisions."),
          tags$li(strong("Division Explorer:"), " Drill into division-level trends and product mix.")
        )
      )
    )
  ),

  # ── Tab 2: Report Volume ──
  nav_panel(
    title = "Report Volume",
    icon  = bs_icon("bar-chart"),
    page_sidebar(
      sidebar = sidebar(
        title = "Filters",
        checkboxGroupInput(
          "vol_divisions",
          "Research Divisions",
          choices  = divisions,
          selected = divisions
        ),
        checkboxGroupInput(
          "vol_products",
          "Product Types",
          choices  = product_types,
          selected = product_types
        ),
        hr(),
        sliderInput(
          "vol_years",
          "Year Range",
          min   = 2015,
          max   = 2024,
          value = c(2015, 2024),
          sep   = ""
        )
      ),
      layout_column_wrap(
        width = 1 / 2,
        card(
          full_screen = TRUE,
          card_header("Annual Output by Division"),
          plotOutput("vol_line_plot", height = "350px")
        ),
        card(
          full_screen = TRUE,
          card_header("Product Mix by Division"),
          plotOutput("vol_bar_plot", height = "350px")
        )
      ),
      card(
        full_screen = TRUE,
        card_header("Year-over-Year Summary Table"),
        tableOutput("vol_summary_table")
      )
    )
  ),

  # ── Tab 3: Complexity Analysis ──
  nav_panel(
    title = "Complexity Analysis",
    icon  = bs_icon("graph-up"),
    page_sidebar(
      sidebar = sidebar(
        title = "Filters",
        checkboxGroupInput(
          "cx_divisions",
          "Research Divisions",
          choices  = divisions,
          selected = divisions
        ),
        hr(),
        sliderInput(
          "cx_range",
          "Complexity Score Range",
          min   = 0,
          max   = 30,
          value = c(0, 30),
          step  = 1
        ),
        hr(),
        input_switch(
          "cx_cross_div",
          label = "Cross-divisional bills only",
          value = FALSE
        )
      ),
      layout_column_wrap(
        width = 1 / 2,
        card(
          full_screen = TRUE,
          card_header("Complexity Distribution by Division"),
          plotOutput("cx_box_plot", height = "380px")
        ),
        card(
          full_screen = TRUE,
          card_header("Sections Affected vs. Agencies Involved"),
          plotOutput("cx_scatter_plot", height = "380px")
        )
      )
    )
  ),

  # ── Tab 4: Division Explorer ──
  nav_panel(
    title = "Division Explorer",
    icon  = bs_icon("search"),
    page_sidebar(
      sidebar = sidebar(
        title = "Select Division",
        selectInput(
          "div_select",
          "Research Division",
          choices  = divisions,
          selected = divisions[2]
        )
      ),
      layout_column_wrap(
        width  = 1 / 3,
        fill   = FALSE,
        uiOutput("div_kpi_total"),
        uiOutput("div_kpi_top_product"),
        uiOutput("div_kpi_complexity")
      ),
      layout_column_wrap(
        width = 1 / 2,
        card(
          full_screen = TRUE,
          card_header("Annual Volume Trend"),
          plotOutput("div_trend_plot", height = "300px")
        ),
        card(
          full_screen = TRUE,
          card_header("Product Type Breakdown"),
          plotOutput("div_product_plot", height = "300px")
        )
      )
    )
  ),

  nav_spacer(),
  nav_item(
    tags$span(
      class = "text-muted small",
      "Posit Workbench Demo | CRS"
    )
  )
)

# ── Server ─────────────────────────────────────────────────────────────────────

server <- function(input, output, session) {

  thematic::thematic_shiny()

  # ── Reactive data ──────────────────────────────────────────────────────────

  vol_filtered <- reactive({
    crs_data |>
      filter(
        division     %in% input$vol_divisions,
        product_type %in% input$vol_products,
        between(year, input$vol_years[1], input$vol_years[2])
      )
  })

  cx_filtered <- reactive({
    d <- bills |>
      filter(
        division   %in% input$cx_divisions,
        between(complexity, input$cx_range[1], input$cx_range[2])
      )
    if (input$cx_cross_div) d <- filter(d, cross_div == 1)
    d
  })

  div_bills <- reactive({
    bills |> filter(division == input$div_select)
  })

  div_vol <- reactive({
    crs_data |> filter(division == input$div_select)
  })

  # ── Report Volume plots ────────────────────────────────────────────────────

  output$vol_line_plot <- renderPlot({
    vol_filtered() |>
      summarise(total = sum(volume), .by = c(year, division)) |>
      ggplot(aes(x = year, y = total, color = division)) +
      geom_line(linewidth = 1.1) +
      geom_point(size = 2.5) +
      scale_x_continuous(breaks = years) +
      scale_y_continuous(labels = comma) +
      scale_color_brewer(palette = "Set2") +
      labs(x = "Fiscal Year", y = "Reports", color = NULL) +
      guides(color = guide_legend(nrow = 2)) +
      theme_minimal(base_size = 14) +
      theme(legend.position = "bottom", legend.text = element_text(size = 10),
            axis.text = element_text(size = 12))
  })

  output$vol_bar_plot <- renderPlot({
    vol_filtered() |>
      summarise(avg = mean(volume), .by = c(division, product_type)) |>
      ggplot(aes(x = avg, y = fct_reorder(division, avg, sum), fill = product_type)) +
      geom_col(position = "stack") +
      scale_fill_brewer(palette = "Pastel1") +
      scale_x_continuous(labels = comma) +
      labs(x = "Average Annual Volume", y = NULL, fill = NULL) +
      guides(color = guide_legend(nrow = 2)) +
      theme_minimal(base_size = 14) +
      theme(legend.position = "bottom", legend.justification = "center",
            legend.text = element_text(size = 10), axis.text = element_text(size = 12))
  })

  output$vol_summary_table <- renderTable({
    vol_filtered() |>
      summarise(total = sum(volume), .by = c(year, division)) |>
      pivot_wider(names_from = division, values_from = total, values_fill = 0) |>
      arrange(year) |>
      rename(`Fiscal Year` = year)
  }, striped = TRUE, hover = TRUE, bordered = TRUE)

  # ── Complexity plots ───────────────────────────────────────────────────────

  output$cx_box_plot <- renderPlot({
    cx_filtered() |>
      ggplot(aes(x = complexity, y = fct_reorder(division, complexity, median))) +
      geom_boxplot(fill = "#2C6E8A", alpha = 0.6, outlier.shape = 21) +
      labs(x = "Complexity Index", y = NULL) +
      theme_minimal(base_size = 14)
  })

  output$cx_scatter_plot <- renderPlot({
    cx_filtered() |>
      ggplot(aes(x = sections, y = agencies, color = complexity, size = complexity)) +
      geom_point(alpha = 0.7) +
      scale_color_viridis_c(option = "plasma") +
      scale_size_continuous(range = c(2, 8)) +
      labs(
        x     = "Code Sections Affected",
        y     = "Agencies Involved",
        color = "Complexity",
        size  = "Complexity"
      ) +
      theme_minimal(base_size = 14)
  })

  # ── Division Explorer KPIs ─────────────────────────────────────────────────

  output$div_kpi_total <- renderUI({
    total <- div_vol() |> summarise(t = sum(volume)) |> pull(t)
    value_box(
      title    = "Total Reports (10-yr)",
      value    = comma(total),
      showcase = bs_icon("file-earmark-bar-graph"),
      theme    = "primary"
    )
  })

  output$div_kpi_top_product <- renderUI({
    top <- div_vol() |>
      summarise(total = sum(volume), .by = product_type) |>
      slice_max(total, n = 1) |>
      pull(product_type)
    value_box(
      title    = "Top Product Type",
      value    = top,
      showcase = bs_icon("trophy"),
      theme    = "success"
    )
  })

  output$div_kpi_complexity <- renderUI({
    med_cx <- div_bills() |>
      summarise(m = round(median(complexity), 1)) |>
      pull(m)
    value_box(
      title    = "Median Complexity",
      value    = med_cx,
      showcase = bs_icon("graph-up-arrow"),
      theme    = "warning"
    )
  })

  output$div_trend_plot <- renderPlot({
    div_vol() |>
      summarise(total = sum(volume), .by = year) |>
      ggplot(aes(x = year, y = total)) +
      geom_area(fill = "#2C6E8A", alpha = 0.25) +
      geom_line(color = "#2C6E8A", linewidth = 1.2) +
      geom_point(color = "#2C6E8A", size = 3) +
      scale_x_continuous(breaks = years) +
      scale_y_continuous(labels = comma) +
      labs(x = "Fiscal Year", y = "Reports") +
      theme_minimal(base_size = 14)
  })

  output$div_product_plot <- renderPlot({
    div_vol() |>
      summarise(avg = mean(volume), .by = product_type) |>
      ggplot(aes(x = avg, y = fct_reorder(product_type, avg))) +
      geom_col(fill = "#2C6E8A", alpha = 0.8) +
      scale_x_continuous(labels = comma) +
      labs(x = "Average Annual Volume", y = NULL) +
      theme_minimal(base_size = 14)
  })
}

shinyApp(ui, server)
