# Pitch Location Explorer — Shiny App
# -----------------------------------------------------------------------------
# Interactive heatmap generator that evaluates a hypothetical pitch by location
# against a slimmed cache of college pitches with similar physical
# characteristics. Built for the DS2 final project (Spring 2026).
#
# Research question: For a pitch with given physical characteristics (pitch
# type, velocity, induced vertical break, horizontal break, release height),
# where on the plate is it most effective -- lowest expected run value -- and
# how does that map shift with pitcher handedness, batter side, and count?
#
# Data flow:
#   inputs -> filter_refs() -> find_comps() -> compute_run_values()
#          -> apply_stuff_plus()  =>  scored_comps()
#   scored_comps() feeds both the heatmap and the comps table/summary.
# -----------------------------------------------------------------------------

library(shiny)
library(shinythemes)
library(dplyr)
library(DT)
library(ggplot2)
library(scales)

source("helpers.R")


# -----------------------------------------------------------------------------
# UI tabs
# -----------------------------------------------------------------------------

about_tab <- tabPanel(
  "About / Methods",
  fluidRow(
    column(
      8, offset = 2,
      div(
        style = "background-color: white; padding: 25px; border-radius: 5px;
                 box-shadow: 0 2px 4px rgba(0,0,0,0.1); margin-top: 15px;",

        h3("Pitch Location Explorer"),

        h4("Research question"),
        p(tags$em(
          "For a pitch with given physical characteristics (pitch type, velocity, induced vertical break,
           horizontal break, release height), where on the plate is it most effective -- i.e., produces the
           lowest expected run value -- and how does that location map shift with pitcher handedness,
           batter side, and count?"
        )),

        h4("How to use the app"),
        tags$ol(
          tags$li("Head to the ", tags$strong("Generate Pitch"), " tab."),
          tags$li("Enter the pitch's physical characteristics (type, velocity, IVB, HB, release height)
                   and the matchup context (pitcher hand, batter side, count)."),
          tags$li("Click ", tags$strong("Generate Plot"), " to produce a heatmap of expected run value
                   across the plate. Blue areas are favorable for the pitcher; red areas are unfavorable."),
          tags$li("Visit the ", tags$strong("Reference Comps"), " tab to see the underlying pool of
                   nearest-neighbor pitches that powered the heatmap, plus quick summary stats.")
        ),

        h4("Takeaways"),
        tags$ul(
          tags$li("Plate location effectiveness is far from uniform: even within the rulebook strike zone
                   the expected run value varies by tenths of a run per pitch."),
          tags$li("Swapping batter handedness mirrors the favorable region across the plate -- worth
                   internalizing for in-game pitch selection."),
          tags$li("Two-strike counts shrink the safe zone: with the threat of a chase, edges and just-off
                   pitches become more valuable than they look in an 'all counts' view."),
          tags$li("Higher-velocity fastballs expand the favorable region beyond what KNN matching alone
                   produces -- captured here through a velocity-based Stuff+ adjustment.")
        ),

        h4("Data"),
        tags$ul(
          tags$li(tags$strong("Source: "), "ball-tracking pitch data (TrackMan / Yakkertech) from tracked
                   college baseball games, aggregated across recent seasons."),
          tags$li(tags$strong("Case (row): "), "one pitch."),
          tags$li(tags$strong("Key variables: "), "PitcherThrows, BatterSide, RelSpeed (mph),
                   RelHeight (ft), HorzBreak (in), InducedVertBreak (in), PlateLocSide (ft),
                   PlateLocHeight (ft), PitchCall, PlayResult, Balls, Strikes."),
          tags$li(tags$strong("Scope of inference: "), "the bundled reference data describes pitches
                   thrown in tracked college games. Conclusions generalize most cleanly to similar
                   college-level matchups. Pro/MLB pitches differ in bat speed, stadium, and matchup
                   selection; HS pitches differ in velocity and command. The 'comp' nature of the KNN
                   lookup also means that exotic combinations (e.g., a 75 mph fastball, or a slider with
                   12 inches of induced vertical break) will pull in the nearest physically-comparable
                   pitches, not literal matches.")
        ),

        h4("Methods"),
        tags$ul(
          tags$li(tags$strong("Filtering. "), "The reference frame is filtered by pitcher hand, batter side,
                   and a count bucket (0-0, hitter's counts, pitcher's counts, two-strike, or all counts)."),
          tags$li(tags$strong("Comp selection. "), "An expanding box filter on the four physical-
                   characteristic axes (velocity, IVB, HB, release height) is applied until at least 5,000
                   reference pitches remain, then the 10,000 nearest neighbors to the input pitch are
                   pulled via Euclidean KNN (", tags$code("RANN::nn2"), ")."),
          tags$li(tags$strong("Run-value scoring. "), "Each comp pitch is scored with college linear weights:
                   strike-swinging = -0.164, called strike = -0.048, foul = -0.054, ball = 0.079, HBP = 0.40,
                   1B = 0.581, 2B = 0.965, 3B = 1.312, HR = 1.692, out = -0.391. Pitches outside a slightly
                   expanded strike zone are pinned to 0.60 (essentially a thrown-away pitch)."),
          tags$li(tags$strong("Stuff+ adjustment. "), "A transparent velocity-only Stuff+ estimator
                   (clamped to 60-140) doubles the worst X% of run values when Stuff+ > 100 and removes the
                   best X% when Stuff+ < 100. It is intentionally simple."),
          tags$li(tags$strong("Smoothing. "), "Run value is LOESS-smoothed across plate location
                   (span = 0.5) and clipped to [-0.06, 0.06], yielding the contour map.")
        ),

        h4("Reproducibility"),
        p("The raw pitch caches (~191 MB) are not shipped with the repo. The script ",
          tags$code("data-prep.R"), " documents how the slimmed ", tags$code("data/*.rds"),
          " files included in the deployed app were produced from those caches: column selection,
            NA filtering, and (if needed) row downsampling."),

        hr(),
        p(tags$em("Will Parkinson | DS2 Final Project | Villanova University | Spring 2026"),
          style = "color: #888; font-size: 12px;")
      )
    )
  )
)

generate_tab <- tabPanel(
  "Generate Pitch",
  sidebarLayout(
    sidebarPanel(
      width = 3,
      h4("Pitch Characteristics"),
      textInput("pitcher_name", "Pitcher Name", value = "Pitcher"),
      selectInput("pitch_type", "Pitch Type",
                  choices = c("Fastball/Sinker", "Breaking Ball", "Changeup/Splitter")),
      numericInput("velocity",   "Velocity (mph)",              value = 92,  min = 60, max = 105, step = 0.5),
      numericInput("vert_break", "Induced Vertical Break (in)", value = 14,  min = -20, max = 25, step = 0.5),
      numericInput("horz_break", "Horizontal Break (in)",       value = 10,  min = -25, max = 25, step = 0.5),
      numericInput("rel_height", "Release Height (ft)",         value = 5.8, min = 4, max = 7,    step = 0.1),
      hr(),
      h4("Matchup"),
      radioButtons("pitcher_hand", "Pitcher Throws",
                   choices = c("Right", "Left"), selected = "Right", inline = TRUE),
      radioButtons("batter_side", "Batter Side",
                   choices = c("Right", "Left"), selected = "Right", inline = TRUE),
      selectInput("count_type", "Count",
                  choices = c("All Counts", "0-0", "Hitter's Counts",
                              "Pitcher's Counts", "Two-Strike"),
                  selected = "All Counts"),
      hr(),
      actionButton("generate", "Generate Plot",
                   class = "btn-primary",
                   style = "width: 100%; margin-bottom: 10px; font-weight: bold;"),
      downloadButton("downloadPDF", "Download PDF",
                     style = "width: 100%; background-color: #28a745; color: white; border: none;")
    ),
    mainPanel(
      width = 9,
      div(
        style = "background-color: white; padding: 20px; border-radius: 5px;
                 box-shadow: 0 2px 4px rgba(0,0,0,0.1);",
        plotOutput("pitchPlot", height = "600px")
      ),
      br(),
      div(
        style = "background-color: white; padding: 15px; border-radius: 5px;
                 box-shadow: 0 2px 4px rgba(0,0,0,0.1);",
        h5("How to Read This Plot", style = "margin-top: 0;"),
        tags$ul(
          tags$li(tags$strong("Blue areas"),  " = favorable for the pitcher (lower expected run value)"),
          tags$li(tags$strong("Red areas"),   " = unfavorable for the pitcher (higher expected run value)"),
          tags$li(tags$strong("White areas"), " = neutral"),
          tags$li("The ", tags$strong("black rectangle"), " marks the strike zone."),
          tags$li("View is from the ", tags$strong("catcher's perspective"), ".")
        )
      )
    )
  )
)

comps_tab <- tabPanel(
  "Reference Comps",
  fluidRow(
    column(
      12,
      div(
        style = "background-color: white; padding: 20px; border-radius: 5px;
                 box-shadow: 0 2px 4px rgba(0,0,0,0.1); margin-bottom: 15px;",
        h4("Comp pool feeding the current heatmap"),
        p("These are the nearest-neighbor college pitches matched to the pitch you specified on the ",
          tags$em("Generate Pitch"), " tab, after applying the handedness and count filters.",
          " Hit ", tags$strong("Generate Plot"), " over there to refresh both views together."),
        tableOutput("compsSummary")
      ),
      div(
        style = "background-color: white; padding: 20px; border-radius: 5px;
                 box-shadow: 0 2px 4px rgba(0,0,0,0.1);",
        h4("Comp pitches"),
        DTOutput("compsTable")
      )
    )
  )
)


# -----------------------------------------------------------------------------
# UI
# -----------------------------------------------------------------------------

ui <- tagList(
  tags$head(
    tags$style(HTML("
      body { background-color: #f5f7fa; }
      h2, h3, h4, h5 { color: #2c3e50; }
    "))
  ),
  navbarPage(
    title = "Pitch Location Explorer",
    theme = shinytheme("flatly"),
    windowTitle = "Pitch Location Explorer | DS2 Final",
    selected = "About / Methods",
    about_tab,
    generate_tab,
    comps_tab
  )
)


# -----------------------------------------------------------------------------
# Server
# -----------------------------------------------------------------------------

server <- function(input, output, session) {

  # Load references once at startup. ------------------------------------------
  refs <- reactiveVal(NULL)
  observe({
    if (is.null(refs())) {
      tryCatch(
        refs(load_refs("data")),
        error = function(e) {
          showNotification(paste("Error loading data:", e$message),
                           type = "error", duration = NULL)
        }
      )
    }
  })

  # Snapshot inputs and build the scored comp set on Generate click. ----------
  # Everything downstream (plot, table, summary, PDF) reads from this single
  # frozen state object, so changing any input afterward does NOT update the
  # outputs until the user clicks Generate again.
  pitch_state <- eventReactive(input$generate, {
    req(refs())

    picked <- pick_ref(refs(), input$pitch_type)
    filtered <- filter_refs(picked$ref, input$pitcher_hand,
                            input$batter_side, input$count_type)
    comps <- find_comps(
      filtered,
      velocity   = input$velocity,
      vert_break = input$vert_break,
      horz_break = input$horz_break,
      rel_height = input$rel_height
    )

    meta <- list(
      pitcher_name = input$pitcher_name,
      pitch_type   = input$pitch_type,
      display_name = picked$display,
      velocity     = input$velocity,
      vert_break   = input$vert_break,
      horz_break   = input$horz_break,
      rel_height   = input$rel_height,
      pitcher_hand = input$pitcher_hand,
      batter_side  = input$batter_side,
      count_type   = input$count_type
    )

    if (is.null(comps)) return(list(scored = NULL, meta = meta))

    stuff_plus <- estimate_stuff_plus(input$pitch_type, input$velocity)
    scored <- comps |>
      compute_run_values() |>
      apply_stuff_plus(stuff_plus)

    list(scored = scored, meta = meta)
  })

  # Heatmap. ------------------------------------------------------------------
  currentPlot <- reactive({
    state <- pitch_state()
    if (is.null(state$scored) || nrow(state$scored) == 0) return(NULL)
    m <- state$meta
    build_pitch_plot(
      state$scored,
      pitcher_name = m$pitcher_name,
      display_name = m$display_name,
      velocity     = m$velocity,
      vert_break   = m$vert_break,
      horz_break   = m$horz_break,
      rel_height   = m$rel_height,
      batter_side  = m$batter_side,
      count_type   = m$count_type
    )
  })

  output$pitchPlot <- renderPlot({
    p <- currentPlot()
    validate(need(!is.null(p),
                  "Set the inputs on the left and click Generate Plot."))
    p
  }, res = 96)

  # Comps tab: summary table + DT. --------------------------------------------
  output$compsSummary <- renderTable({
    state <- pitch_state()
    validate(need(!is.null(state$scored) && nrow(state$scored) > 0,
                  "Generate a plot first to populate the comp pool."))
    summarize_comps(state$scored)
  }, striped = TRUE, bordered = TRUE, width = "100%")

  output$compsTable <- renderDT({
    state <- pitch_state()
    validate(need(!is.null(state$scored) && nrow(state$scored) > 0,
                  "Generate a plot first to populate the comp pool."))
    state$scored |>
      mutate(
        across(c(RelSpeed, RelHeight, HorzBreak, InducedVertBreak,
                 PlateLocSide, PlateLocHeight, RV),
               \(x) round(x, 2))
      )
  },
  options = list(pageLength = 15, scrollX = TRUE),
  rownames = FALSE)

  # PDF download. -------------------------------------------------------------
  output$downloadPDF <- downloadHandler(
    filename = function() {
      m <- pitch_state()$meta
      paste0("PitchPlot_",
             gsub(" ", "_", m$pitcher_name), "_",
             gsub("/", "-", m$pitch_type), "_vs",
             substr(m$batter_side, 1, 1), "HH_",
             format(Sys.time(), "%Y%m%d_%H%M%S"), ".pdf")
    },
    content = function(file) {
      p <- currentPlot()
      req(p)
      ggsave(file, plot = p, width = 8, height = 10, device = "pdf")
    }
  )
}


shinyApp(ui = ui, server = server)
