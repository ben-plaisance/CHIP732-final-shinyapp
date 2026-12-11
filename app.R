# GLP-1 Obesity Trials and FDA Products — CHIP 732 final project (benplais)
# Reads glp1_app.db (built by make_app_db.R from the project's SQLite database).
# Deploy: upload app.R and glp1_app.db to one Posit Cloud project, then Publish.

library(shiny)
library(bslib)
library(DBI)
library(RSQLite)
library(dplyr)
library(ggplot2)
library(DT)

# ---- Data: SQL does the joins and the one-row-per-intervention collapse ----
con <- dbConnect(SQLite(), "glp1_app.db")

studies <- dbGetQuery(con, "
  SELECT nctNumber, studyTitle, studyStatus, phases, enrollment, studyType,
         funderType, CAST(substr(startDate, 1, 4) AS INTEGER) AS startYear
  FROM Study")

interventions <- dbGetQuery(con, "
  SELECT i.interventionId, i.nctNumber, i.interventionType, i.interventionName,
         i.canonicalIngredient,
         CASE WHEN MAX(CASE WHEN d.fdaProductMatch = 'Yes' THEN 1 ELSE 0 END) = 1
              THEN 'Matched' ELSE 'Unmatched' END AS matchStatus,
         COUNT(DISTINCT d.productId) AS fdaProducts
  FROM Intervention i
  LEFT JOIN DrugMatch d ON d.interventionId = i.interventionId
  GROUP BY i.interventionId")

products <- dbGetQuery(con, "
  SELECT DISTINCT d.canonicalIngredient, p.drugName, p.activeIngredient,
         p.form, p.strength, p.applNo, a.applType, a.sponsorName
  FROM DrugMatch d
  JOIN Product p ON p.productId = d.productId
  JOIN Application a ON a.applNo = p.applNo
  WHERE d.fdaProductMatch = 'Yes'
  ORDER BY d.canonicalIngredient, p.drugName, p.applNo")
dbDisconnect(con)

ivAll <- interventions |> inner_join(studies, by = "nctNumber")

ingredientLevels <- c("SEMAGLUTIDE", "LIRAGLUTIDE", "TIRZEPATIDE", "EXENATIDE", "DULAGLUTIDE")
toTitle <- function(x) tools::toTitleCase(tolower(x))
matchColors <- c(Matched = "#4B9CD3", Unmatched = "#13294B")
yearMin <- min(studies$startYear, na.rm = TRUE)
yearMax <- max(studies$startYear, na.rm = TRUE)
# ClinicalTrials.gov uses "NA" for "phase not applicable" (e.g., observational studies).
recodeLevel <- function(x) {
  x <- ifelse(is.na(x), "Not reported", ifelse(x == "NA", "Not applicable", x))
  gsub("_", " ", x)
}
phaseOrder <- c("EARLY PHASE1", "PHASE1", "PHASE1|PHASE2", "PHASE2", "PHASE2|PHASE3",
                "PHASE3", "PHASE4", "Not applicable", "Not reported")
baseTheme <- theme_minimal(base_size = 15) +
  theme(plot.title = element_text(face = "bold"), panel.grid.minor = element_blank())

# ---- UI ----
ui <- page_sidebar(
  title = "GLP-1 Obesity Trials and FDA-Regulated Products",
  theme = bs_theme(version = 5, primary = "#13294B"),
  sidebar = sidebar(
    width = 300,
    sliderInput("years", "Study start year", min = yearMin, max = yearMax,
                value = c(yearMin, 2026), step = 1, sep = ""),
    helpText("2026 is a partial year. 2027 contains only future scheduled starts,",
             "so it is excluded by default."),
    checkboxGroupInput("studyType", "Study type",
                       choices = c("Interventional" = "INTERVENTIONAL",
                                   "Observational" = "OBSERVATIONAL"),
                       selected = c("INTERVENTIONAL", "OBSERVATIONAL")),
    selectInput("ivType", "Intervention type", multiple = TRUE,
                choices = sort(unique(interventions$interventionType)),
                selected = sort(unique(interventions$interventionType))),
    hr(),
    helpText("Matched = the intervention names semaglutide, liraglutide, tirzepatide,",
             "exenatide or dulaglutide, and that ingredient appears in a Drugs@FDA product.",
             "A match does not mean FDA approval for obesity.")
  ),
  navset_card_tab(
    id = "tabs",
    nav_panel(
      "RQ1: Trends over time",
      radioButtons("trendBy", "Show", inline = TRUE,
                   choices = c("All studies" = "all", "Studies by ingredient tested" = "ingredient")),
      plotOutput("trendPlot", height = "430px", fill = FALSE),
      textOutput("trendNote")
    ),
    nav_panel(
      "RQ2: FDA product matches",
      layout_columns(
        col_widths = c(5, 7),
        plotOutput("matchPlot", height = "380px", fill = FALSE),
        plotOutput("ingredientPlot", height = "380px", fill = FALSE)
      ),
      selectInput("productIngredient", "List FDA products for", width = "300px",
                  choices = setNames(ingredientLevels, toTitle(ingredientLevels))),
      DTOutput("productTable")
    ),
    nav_panel(
      "RQ3: Trial characteristics",
      radioButtons("characteristic", "Compare matched and unmatched interventions by",
                   inline = TRUE,
                   choices = c("Enrollment" = "enrollment", "Phase" = "phases",
                               "Study status" = "studyStatus")),
      plotOutput("charPlot", height = "430px", fill = FALSE),
      tableOutput("charTable")
    ),
    nav_panel(
      "Data",
      p("Interventions joined to their study record (filters on the left apply)."),
      DTOutput("dataTable")
    )
  )
)

# ---- Server: inputs -> filtered data -> outputs ----
server <- function(input, output, session) {

  filteredIv <- reactive({
    req(input$studyType, input$ivType)
    ivAll |>
      filter(!is.na(startYear),
             startYear >= input$years[1], startYear <= input$years[2],
             studyType %in% input$studyType,
             interventionType %in% input$ivType)
  })

  filteredStudies <- reactive({
    req(input$studyType)
    studies |>
      filter(!is.na(startYear),
             startYear >= input$years[1], startYear <= input$years[2],
             studyType %in% input$studyType)
  })

  # RQ1
  output$trendPlot <- renderPlot({
    allYears <- data.frame(startYear = seq(input$years[1], input$years[2]))
    if (input$trendBy == "all") {
      d <- filteredStudies() |> count(startYear, name = "studies")
      d <- allYears |> left_join(d, by = "startYear") |> mutate(studies = coalesce(studies, 0L))
      ggplot(d, aes(startYear, studies)) +
        geom_line(color = "#13294B", linewidth = 1.2) +
        geom_point(color = "#4B9CD3", size = 2.8) +
        labs(title = "GLP-1-related obesity studies by start year",
             x = "Study start year", y = "Distinct studies") + baseTheme
    } else {
      d <- filteredIv() |> filter(!is.na(canonicalIngredient)) |>
        distinct(nctNumber, startYear, canonicalIngredient) |>
        count(startYear, canonicalIngredient, name = "studies")
      grid <- expand.grid(startYear = allYears$startYear,
                          canonicalIngredient = ingredientLevels, stringsAsFactors = FALSE)
      d <- grid |> left_join(d, by = c("startYear", "canonicalIngredient")) |>
        mutate(studies = coalesce(studies, 0L),
               canonicalIngredient = factor(toTitle(canonicalIngredient), toTitle(ingredientLevels)))
      ggplot(d, aes(startYear, studies, color = canonicalIngredient)) +
        geom_line(linewidth = 1.1) + geom_point(size = 2) +
        scale_color_manual(values = c("#13294B", "#4B9CD3", "#C8102E", "#E69F00", "#7A7A7A")) +
        labs(title = "Studies testing each GLP-1 ingredient, by start year",
             x = "Study start year", y = "Distinct studies", color = NULL) +
        baseTheme + theme(legend.position = "top")
    }
  })

  output$trendNote <- renderText({
    n <- nrow(filteredStudies())
    sprintf("%d distinct studies started between %d and %d with the current filters.",
            n, input$years[1], input$years[2])
  })

  # RQ2
  output$matchPlot <- renderPlot({
    d <- filteredIv() |> count(matchStatus) |> mutate(pct = 100 * n / sum(n))
    ggplot(d, aes(matchStatus, n, fill = matchStatus)) +
      geom_col(width = 0.6) +
      geom_text(aes(label = sprintf("%d (%.1f%%)", n, pct)), vjust = -0.5, size = 5) +
      scale_fill_manual(values = matchColors) +
      scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
      labs(title = "Interventions by match status", x = NULL, y = "Distinct interventions") +
      baseTheme + theme(legend.position = "none")
  })

  output$ingredientPlot <- renderPlot({
    d <- filteredIv() |> filter(matchStatus == "Matched") |>
      group_by(canonicalIngredient) |>
      summarise(interventions = n(), products = max(fdaProducts), .groups = "drop") |>
      mutate(canonicalIngredient = reorder(toTitle(canonicalIngredient), interventions))
    ggplot(d, aes(interventions, canonicalIngredient)) +
      geom_col(fill = "#4B9CD3", width = 0.65) +
      geom_text(aes(label = sprintf("%d  (%d FDA products)", interventions, products)),
                hjust = -0.08, size = 4.5) +
      scale_x_continuous(expand = expansion(mult = c(0, 0.45))) +
      labs(title = "Matched interventions by ingredient", x = "Distinct interventions", y = NULL) +
      baseTheme
  })

  output$productTable <- renderDT({
    products |> filter(canonicalIngredient == input$productIngredient) |>
      select(`Drug name` = drugName, `Active ingredient` = activeIngredient, Form = form,
             Strength = strength, `Appl. no.` = applNo, Type = applType, Sponsor = sponsorName)
  }, options = list(pageLength = 5, dom = "tip"), rownames = FALSE)

  # RQ3
  output$charPlot <- renderPlot({
    d <- filteredIv()
    if (input$characteristic == "enrollment") {
      ggplot(filter(d, !is.na(enrollment)), aes(matchStatus, enrollment, fill = matchStatus)) +
        geom_boxplot(outlier.alpha = 0.35, width = 0.55) +
        scale_y_continuous(trans = scales::pseudo_log_trans(base = 10),
                           breaks = c(0, 10, 100, 1000, 10000, 100000, 1000000),
                           labels = scales::comma) +
        scale_fill_manual(values = matchColors) +
        labs(title = "Study enrollment by intervention match status",
             subtitle = "Log scale. A study's enrollment repeats for each of its interventions.",
             x = NULL, y = "Enrollment (participants)") +
        baseTheme + theme(legend.position = "none")
    } else {
      col <- input$characteristic
      d <- d |> mutate(level = recodeLevel(.data[[col]])) |>
        count(matchStatus, level) |> group_by(matchStatus) |>
        mutate(pct = 100 * n / sum(n)) |> ungroup()
      if (col == "phases") d$level <- factor(d$level, levels = intersect(phaseOrder, unique(d$level)))
      ggplot(d, aes(pct, matchStatus, fill = level)) +
        geom_col(width = 0.6, color = "white") +
        scale_fill_brewer(palette = "Paired", direction = 1) +
        guides(fill = guide_legend(reverse = FALSE)) +
        labs(title = paste("Share of interventions by",
                           if (col == "phases") "trial phase" else "study status"),
             x = "Percent of interventions", y = NULL, fill = NULL) +
        baseTheme + theme(legend.position = "right")
    }
  })

  output$charTable <- renderTable({
    d <- filteredIv()
    if (input$characteristic == "enrollment") {
      d |> filter(!is.na(enrollment)) |> group_by(`Match status` = matchStatus) |>
        summarise(Interventions = n(), Median = median(enrollment),
                  Q1 = quantile(enrollment, 0.25), Q3 = quantile(enrollment, 0.75),
                  Mean = round(mean(enrollment)), .groups = "drop")
    } else {
      col <- input$characteristic
      d |> mutate(level = recodeLevel(.data[[col]])) |>
        count(matchStatus, level) |> group_by(matchStatus) |>
        mutate(pct = sprintf("%.1f%%", 100 * n / sum(n))) |> ungroup() |>
        arrange(matchStatus, desc(n)) |>
        rename(`Match status` = matchStatus, Category = level, Interventions = n, Percent = pct)
    }
  }, digits = 0)

  output$dataTable <- renderDT({
    filteredIv() |>
      select(nctNumber, startYear, studyStatus, phases, enrollment, interventionType,
             interventionName, canonicalIngredient, matchStatus)
  }, options = list(pageLength = 10, scrollX = TRUE), rownames = FALSE)
}

shinyApp(ui, server)
