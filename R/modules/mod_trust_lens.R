trustLensUI <- function(id) {
  ns <- NS(id)
  tagList(
    h2("Trust Lens", class = "section-heading"),
    p("Select an NHS trust to see how its Market Forces Factor (MFF) adjusts the 2026/27 tariff, and compare that adjusted income against the national average cost benchmark.",
      class = "lead text-muted mb-4"),

    layout_columns(
      col_widths = c(4, 8),
      card(
        card_header("Select Trust"),
        div(style = "padding: 16px;",
          selectizeInput(ns("sel_trust"), NULL,
            choices  = NULL,
            options  = list(placeholder = "Search trust name or code...")
          ),
          hr(),
          uiOutput(ns("mff_badge")),
          hr(),
          selectInput(ns("sel_setting2"), "Care Setting",
            choices  = c("All", care_setting_order),
            selected = "All"
          ),
          sliderInput(ns("top_n"), "Show top N HRGs by activity",
            min = 5, max = 30, value = 15, step = 5
          )
        )
      ),
      card(
        card_header("Adjusted Tariff vs National Cost — Top HRGs by Activity"),
        plotlyOutput(ns("bar_trust"), height = "420px"),
        card_footer(
          tags$small(
            "Trust tariff = national price \u00d7 MFF. Cost = 2024/25 national average unit cost (NCC). ",
            "A positive gap (red) means average national cost exceeds this trust's adjusted income.",
            class = "footnote"
          )
        )
      )
    ),

    layout_columns(
      col_widths = c(4, 4, 4),
      uiOutput(ns("kpi_mff_val")),
      uiOutput(ns("kpi_total_gap")),
      uiOutput(ns("kpi_n_hrgs"))
    ),

    card(
      card_header("HRG Detail — Trust Adjusted View"),
      DTOutput(ns("tbl_trust")),
      card_footer(
        tags$small("Trust tariff = national price \u00d7 MFF. Sorted by activity volume.", class = "footnote")
      )
    )
  )
}

trustLensServer <- function(id, data, trusts) {
  moduleServer(id, function(input, output, session) {

    observe({
      choices <- trusts() |>
        mutate(label = paste0(trust_name, " (", trust_code, ")")) |>
        arrange(trust_name)
      updateSelectizeInput(session, "sel_trust",
        choices  = setNames(choices$trust_code, choices$label),
        selected = "",
        server   = TRUE
      )
    })

    selected_trust <- reactive({
      req(input$sel_trust)
      trusts() |> filter(trust_code == input$sel_trust)
    })

    output$mff_badge <- renderUI({
      t <- selected_trust()
      if (nrow(t) == 0) return(NULL)
      mff_val <- t$mff[1]
      colour  <- if (mff_val > 1.05) NHS_RED else if (mff_val < 1.02) NHS_GREY else NHS_BLUE
      div(
        class = "kpi-strip",
        style = paste0("border-left-color:", colour),
        tags$strong(t$trust_name[1]),
        br(),
        span("MFF: ", tags$strong(style = paste0("color:", colour), round(mff_val, 4))),
        span(style = "margin-left:8px; font-size:0.8rem; color:#768692;",
          if (mff_val >= 1.05) "\u25b2 High-cost area" else if (mff_val <= 1.02) "\u25bc Lower-cost area" else "")
      )
    })

    trust_data <- reactive({
      req(input$sel_trust, nrow(selected_trust()) > 0)
      mff <- selected_trust()$mff[1]
      d <- data() |>
        filter(!is.na(unit_cost), !is.na(national_price))

      if (input$sel_setting2 != "All") {
        d <- d |> filter(care_setting == input$sel_setting2)
      }

      d |>
        mutate(
          trust_tariff    = national_price * mff,
          trust_gap       = unit_cost - trust_tariff,
          trust_gap_pct   = trust_gap / trust_tariff,
          trust_exposure  = trust_gap * activity_vol
        )
    })

    top_hrgs <- reactive({
      trust_data() |>
        filter(!is.na(activity_vol)) |>
        arrange(desc(activity_vol)) |>
        slice_head(n = input$top_n)
    })

    output$bar_trust <- renderPlotly({
      df <- top_hrgs() |>
        mutate(
          lbl = paste0(hrg_code, "\n", str_trunc(hrg_desc, 30)),
          lbl = reorder(lbl, activity_vol)
        )

      plot_ly(df, y = ~lbl, type = "bar", orientation = "h",
              name = "2024/25 NCC Cost",
              x = ~unit_cost,
              marker = list(color = NHS_BLUE),
              hovertemplate = "<b>%{y}</b><br>Cost: \u00a3%{x:,.0f}<extra></extra>") |>
        add_bars(x = ~trust_tariff, name = "Trust-adjusted Tariff",
                 marker = list(color = NHS_TEAL),
                 hovertemplate = "<b>%{y}</b><br>Trust tariff: \u00a3%{x:,.0f}<extra></extra>") |>
        layout(
          barmode = "overlay",
          xaxis = list(title = "£ per spell", tickformat = ",.0f"),
          yaxis = list(title = "", tickfont = list(size = 11)),
          legend = list(orientation = "h", x = 0, y = -0.15),
          plot_bgcolor  = "#ffffff",
          paper_bgcolor = "#ffffff",
          margin = list(l = 250, t = 10)
        ) |>
        config(displayModeBar = FALSE)
    })

    output$kpi_mff_val <- renderUI({
      t <- selected_trust()
      if (nrow(t) == 0) return(value_box("MFF", "—", theme = value_box_theme(bg = NHS_GREY, fg = "#fff")))
      value_box("Market Forces Factor", round(t$mff[1], 4),
        theme = value_box_theme(bg = NHS_BLUE, fg = "#fff"),
        showcase = bsicons::bs_icon("geo-alt")
      )
    })

    output$kpi_total_gap <- renderUI({
      td <- trust_data()
      if (nrow(td) == 0) return(value_box("Total Exposure", "—", theme = value_box_theme(bg = NHS_GREY, fg = "#fff")))
      total_exp <- sum(td$trust_exposure, na.rm = TRUE)
      col <- if (total_exp > 0) "#DA291C" else "#009639"
      value_box(
        title = "Total Exposure (national cost vs trust tariff)",
        value = fmt_gbp(total_exp),
        theme = value_box_theme(bg = col, fg = "#fff"),
        showcase = bsicons::bs_icon(if (total_exp > 0) "arrow-up" else "arrow-down")
      )
    })

    output$kpi_n_hrgs <- renderUI({
      td <- trust_data()
      value_box("HRGs in view", fmt_count(nrow(td)),
        theme = value_box_theme(bg = NHS_GREY, fg = "#fff"),
        showcase = bsicons::bs_icon("grid")
      )
    })

    output$tbl_trust <- renderDT({
      df <- trust_data() |>
        arrange(desc(activity_vol)) |>
        transmute(
          `HRG`           = hrg_code,
          `Description`   = hrg_desc,
          `Setting`       = care_setting,
          `Activity`      = fmt_count(activity_vol),
          `NCC Cost`      = fmt_gbp(unit_cost),
          `Natl Tariff`   = fmt_gbp(national_price),
          `Trust Tariff`  = fmt_gbp(trust_tariff),
          `Trust Gap (£)` = fmt_gbp(trust_gap),
          `Trust Gap %`   = fmt_pct(trust_gap_pct),
          `Trust Exposure` = fmt_gbp(trust_exposure)
        )

      datatable(df, rownames = FALSE,
        options = list(
          pageLength = 15, scrollX = TRUE, dom = "lftip",
          columnDefs = list(list(className = "dt-right", targets = 3:9))
        )
      ) |>
        formatStyle("Trust Gap (£)",
          color = styleInterval(0, c(NHS_GREEN, NHS_RED)),
          fontWeight = "bold"
        )
    }, server = TRUE)
  })
}
