suppressPackageStartupMessages({
  library(shiny)
  library(bslib)
  library(bsicons)
  library(dplyr)
  library(tidyr)
  library(stringr)
  library(plotly)
  library(DT)
  library(scales)
})

source("R/utils.R")
source("R/modules/mod_overview.R")
source("R/modules/mod_hrg_explorer.R")
source("R/modules/mod_trust_lens.R")

PROC <- "data/processed"

ncc_tariff  <- readRDS(file.path(PROC, "ncc_tariff_joined.rds"))
trusts_df   <- readRDS(file.path(PROC, "trusts.rds"))
setting_sum <- readRDS(file.path(PROC, "setting_summary.rds"))

ui <- page_navbar(
  title = tags$span(
    tags$img(src = "https://www.england.nhs.uk/wp-content/themes/nhsengland/static/img/og-image.png",
             height = "30px", style = "margin-right:10px; vertical-align:middle; display:none"),
    tags$strong("NHS Cost vs Tariff Explorer", class = "brand-title"),
    tags$span(" | 2024/25 NCC \u2194 2026/27 NHSPS",
              class = "brand-subtitle",
              style = "font-size:0.8rem; font-weight:normal; opacity:0.8; margin-left:8px;")
  ),
  theme = bs_theme(
    version   = 5,
    primary   = "#005EB8",
    secondary = "#41B6E6",
    success   = "#009639",
    danger    = "#DA291C",
    base_font = font_google("Source Sans Pro"),
    heading_font = font_google("Source Sans Pro", wght = "700")
  ),
  header = tags$head(
    tags$meta(name = "viewport",
              content = "width=device-width, initial-scale=1, shrink-to-fit=no"),
    tags$link(rel = "stylesheet", href = "custom.css")
  ),
  navbar_options = navbar_options(bg = NHS_BLUE, inverse = TRUE),

  nav_panel("Overview",
    icon = bsicons::bs_icon("bar-chart-line"),
    div(class = "container-fluid py-3",
      overviewUI("overview")
    )
  ),

  nav_panel("HRG Explorer",
    icon = bsicons::bs_icon("search"),
    div(class = "container-fluid py-3",
      hrgExplorerUI("hrg_explorer")
    )
  ),

  nav_panel("Trust Lens",
    icon = bsicons::bs_icon("building"),
    div(class = "container-fluid py-3",
      trustLensUI("trust_lens")
    )
  ),

  nav_panel("About",
    icon = bsicons::bs_icon("info-circle"),
    div(class = "container py-4",
      div(class = "row",
        div(class = "col-md-8",
          h2("About this tool", class = "section-heading"),

          h5("Purpose"),
          p("This tool compares the 2024/25 National Cost Collection (NCC) unit costs with the
            2026/27 NHS Payment Scheme (NHSPS) tariff prices. The two-year gap between datasets
            illustrates whether national pricing has kept pace with the costs actually incurred by
            NHS providers."),

          h5("Data sources"),
          tags$ul(
            tags$li(tags$strong("2024/25 NCC — National Schedule:"),
              " Published November 2025 by NHS England. Contains national average unit costs by
              HRG and care setting, derived from provider submissions to the National Cost Collection.",
              tags$a(" Source", href = "https://www.england.nhs.uk/publication/2024-25-national-cost-collection-data-publication/", target = "_blank")),
            tags$li(tags$strong("2026/27 NHS Payment Scheme — Annex A:"),
              " Published March 2026 by NHS England. Contains unit prices (tariff) for each HRG,
              plus Market Forces Factor values by trust.",
              tags$a(" Source", href = "https://www.england.nhs.uk/publication/2026-27-nhs-payment-scheme/", target = "_blank"))
          ),

          h5("Key analytical notes"),
          tags$ul(
            tags$li(tags$strong("Two-year gap:"), " Costs are from 2024/25; tariff prices are 2026/27.
              The gap includes pay and non-pay inflation, efficiency factor deductions, and any policy changes.
              It does not represent trust-specific profit/loss."),
            tags$li(tags$strong("Elective tariff:"), " DC and EL both use the 'Combined day case / ordinary elective spell' price from NHSPS Annex A.
              Long-stay elective spells earning per-diem excess payments are not modelled."),
            tags$li(tags$strong("NEL tariff:"), " Both NEL Long Stay and Short Stay use the full 'Non-elective spell' price as the benchmark.
              The Reduced Short Stay Emergency Adjustment (RSSEA) is applied where available for NES rows."),
            tags$li(tags$strong("Suppression:"), " NCC cells with fewer than 5 submissions are suppressed ('*') and excluded from all calculations."),
            tags$li(tags$strong("Trust Lens:"), " The Trust Lens uses national average NCC costs — not the individual trust's own submitted costs.
              It adjusts the national tariff price by the trust's MFF to show the effective income for that trust.
              For trust-specific cost benchmarking, the NCC organisation-level files should be used.")
          ),

          h5("MFF (Market Forces Factor)"),
          p("The MFF adjusts national tariff prices upward for trusts in higher-cost areas (e.g. London)
            and applies lower adjustments in lower-cost areas. A trust with MFF = 1.14 earns 14% above
            the national tariff price for each spell. MFF values are sourced from NHSPS Annex A, Sheet 11.")
        ),
        div(class = "col-md-4",
          card(
            card_header("Version information"),
            div(class = "p-3",
              tags$table(class = "table table-sm",
                tags$tr(tags$th("Dataset"), tags$th("Period")),
                tags$tr(tags$td("NCC cost data"), tags$td("2024/25")),
                tags$tr(tags$td("Tariff (NHSPS)"), tags$td("2026/27")),
                tags$tr(tags$td("MFF values"), tags$td("2026/27")),
                tags$tr(tags$td("HRG version"), tags$td("HRG4+")),
                tags$tr(tags$td("App built"), tags$td(format(Sys.Date(), "%B %Y")))
              )
            )
          ),
          card(
            card_header("Disclaimer"),
            div(class = "p-3",
              tags$small(
                "This tool is for analytical and illustrative purposes. It uses publicly available
                national data and should not be used for trust-level financial planning without
                supplementing with trust-specific cost and activity data. All data \u00a9 NHS England."
              )
            )
          )
        )
      )
    )
  ),

  nav_spacer(),
  nav_item(
    tags$span(class = "navbar-data-note",
              style = "color: rgba(255,255,255,0.6); font-size: 0.8rem;",
      "Data: NHS England | Costs: 2024/25 | Tariff: 2026/27")
  )
)

server <- function(input, output, session) {

  data_r       <- reactive(ncc_tariff)
  trusts_r     <- reactive(trusts_df)
  setting_r    <- reactive(setting_sum)

  overviewServer("overview",    data = data_r, setting_summary = setting_r)
  hrgExplorerServer("hrg_explorer", data = data_r)
  trustLensServer("trust_lens", data = data_r, trusts = trusts_r)
}

shinyApp(ui, server)
