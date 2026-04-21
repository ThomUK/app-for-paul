overviewUI <- function(id) {
  ns <- NS(id)
  tagList(
    h2("National Cost vs Tariff: Summary", class = "section-heading"),
    p(
      "Comparing 2024/25 National Cost Collection (NCC) unit costs with 2026/27 NHS Payment Scheme tariff prices.",
      "A positive gap means national average costs exceed the tariff — the NHS is, on average, spending more per spell than it receives.",
      class = "lead text-muted mb-4"
    ),

    layout_columns(
      fill = FALSE,
      col_widths = c(3, 3, 3, 3),
      value_box(
        title = "Total Activity (spells)",
        value = textOutput(ns("kpi_activity"), inline = TRUE),
        theme = value_box_theme(bg = "#005EB8", fg = "#ffffff"),
        showcase = bsicons::bs_icon("person-lines-fill")
      ),
      value_box(
        title = "Avg National Unit Cost",
        value = textOutput(ns("kpi_cost"), inline = TRUE),
        theme = value_box_theme(bg = "#003087", fg = "#ffffff"),
        showcase = bsicons::bs_icon("currency-pound")
      ),
      value_box(
        title = "Avg National Tariff",
        value = textOutput(ns("kpi_tariff"), inline = TRUE),
        theme = value_box_theme(bg = "#41B6E6", fg = "#ffffff"),
        showcase = bsicons::bs_icon("tag")
      ),
      value_box(
        title = "Avg Cost-Tariff Gap",
        value = textOutput(ns("kpi_gap"), inline = TRUE),
        theme = value_box_theme(bg = "#DA291C", fg = "#ffffff"),
        showcase = bsicons::bs_icon("arrow-up-right")
      )
    ),

    layout_columns(
      col_widths = c(6, 6),
      card(
        card_header("Cost vs Tariff by Care Setting"),
        plotlyOutput(ns("plot_setting"), height = "340px"),
        card_footer(
          tags$small("Weighted averages by national activity volume. Tariff = 2026/27 NHSPS; Cost = 2024/25 NCC.", class = "footnote")
        )
      ),
      card(
        card_header("Financial Exposure by Care Setting"),
        plotlyOutput(ns("plot_exposure"), height = "340px"),
        card_footer(
          tags$small("Exposure = cost-tariff gap \u00d7 activity volume. Negative = tariff exceeds cost.", class = "footnote")
        )
      )
    ),

    card(
      card_header("Top 20 HRGs by Absolute Financial Exposure"),
      DTOutput(ns("tbl_top20")),
      card_footer(
        tags$small("Filtered to rows where both cost and tariff are available. Suppressed NCC values (< 5 submissions) excluded.", class = "footnote")
      )
    )
  )
}

overviewServer <- function(id, data, setting_summary) {
  moduleServer(id, function(input, output, session) {

    d <- reactive({
      data() |> filter(!is.na(unit_cost), !is.na(national_price))
    })

    ss <- reactive({ setting_summary() })

    output$kpi_activity <- renderText({
      fmt_count(sum(d()$activity_vol, na.rm = TRUE))
    })

    output$kpi_cost <- renderText({
      fmt_gbp(weighted.mean(d()$unit_cost, d()$activity_vol, na.rm = TRUE))
    })

    output$kpi_tariff <- renderText({
      fmt_gbp(weighted.mean(d()$national_price, d()$activity_vol, na.rm = TRUE))
    })

    output$kpi_gap <- renderText({
      g <- weighted.mean(d()$cost_tariff_gap, d()$activity_vol, na.rm = TRUE)
      paste0(fmt_gbp(g), " (", fmt_pct(g / weighted.mean(d()$national_price, d()$activity_vol, na.rm = TRUE)), ")")
    })

    output$plot_setting <- renderPlotly({
      df <- ss() |>
        select(care_setting, avg_unit_cost, avg_tariff) |>
        pivot_longer(c(avg_unit_cost, avg_tariff), names_to = "metric", values_to = "value") |>
        mutate(
          label = ifelse(metric == "avg_unit_cost", "2024/25 NCC Cost", "2026/27 Tariff"),
          care_setting = factor(care_setting, levels = care_setting_order)
        )

      plot_ly(df, x = ~care_setting, y = ~value, color = ~label, type = "bar",
              colors = c("2024/25 NCC Cost" = NHS_BLUE, "2026/27 Tariff" = NHS_TEAL),
              text = ~fmt_gbp(value), textposition = "outside",
              hovertemplate = "%{x}<br>%{fullData.name}: %{y:,.0f}<extra></extra>") |>
        layout(
          barmode = "group",
          xaxis   = list(title = "", tickangle = -20),
          yaxis   = list(title = "Weighted average \u00a3 per spell", tickformat = ",.0f"),
          legend  = list(orientation = "h", x = 0, y = -0.25),
          plot_bgcolor  = "#ffffff",
          paper_bgcolor = "#ffffff",
          margin = list(t = 20, b = 80)
        ) |>
        config(displayModeBar = FALSE)
    })

    output$plot_exposure <- renderPlotly({
      df <- ss() |>
        mutate(
          care_setting = factor(care_setting, levels = care_setting_order),
          fill_col = ifelse(total_exposure >= 0, NHS_RED, NHS_GREEN),
          label = fmt_gbp(total_exposure, digits = 0)
        )

      plot_ly(df, x = ~care_setting, y = ~total_exposure, type = "bar",
              marker = list(color = df$fill_col),
              text = ~paste0(ifelse(total_exposure >= 0, "+", ""), fmt_gbp(total_exposure)),
              textposition = "outside",
              hovertemplate = "%{x}<br>Exposure: \u00a3%{y:,.0f}<extra></extra>") |>
        layout(
          xaxis = list(title = "", tickangle = -20),
          yaxis = list(title = "Total exposure (\u00a3)", tickformat = ",.0f"),
          plot_bgcolor  = "#ffffff",
          paper_bgcolor = "#ffffff",
          margin = list(t = 20, b = 80),
          shapes = list(list(type = "line", x0 = -0.5, x1 = 3.5, y0 = 0, y1 = 0,
                             line = list(color = "black", width = 1)))
        ) |>
        config(displayModeBar = FALSE)
    })

    output$tbl_top20 <- renderDT({
      df <- d() |>
        mutate(abs_exposure = abs(financial_exposure)) |>
        arrange(desc(abs_exposure)) |>
        slice_head(n = 20) |>
        transmute(
          `HRG Code`      = hrg_code,
          `Description`   = hrg_desc,
          `Care Setting`  = care_setting,
          `Activity`      = fmt_count(activity_vol),
          `Unit Cost`     = fmt_gbp(unit_cost),
          `Tariff`        = fmt_gbp(national_price),
          `Gap (£)`       = fmt_gbp(cost_tariff_gap),
          `Gap %`         = fmt_pct(gap_pct),
          `Exposure`      = fmt_gbp(financial_exposure)
        )

      datatable(df, rownames = FALSE, options = list(
        pageLength = 20, dom = "t", scrollX = TRUE,
        columnDefs = list(list(className = "dt-right", targets = 3:8))
      )) |>
        formatStyle("Gap (£)",
          color = styleInterval(0, c(NHS_GREEN, NHS_RED)),
          fontWeight = "bold"
        )
    }, server = FALSE)
  })
}
