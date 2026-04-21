hrgExplorerUI <- function(id) {
  ns <- NS(id)
  tagList(
    h2("HRG Explorer", class = "section-heading"),
    p("Explore cost vs tariff for individual Healthcare Resource Groups. Filter by care setting or HRG chapter, then click any point for detail.",
      class = "lead text-muted mb-4"),

    layout_sidebar(
      sidebar = sidebar(
        width = 260,
        div(class = "filter-panel",
          h6("Filters", style = "font-weight:700; color:#005EB8; margin-bottom:12px;"),
          selectInput(ns("sel_setting"), "Care Setting",
            choices = c("All", care_setting_order),
            selected = "All"
          ),
          selectInput(ns("sel_chapter"), "HRG Chapter",
            choices = c("All chapters" = ""),
            selected = ""
          ),
          textInput(ns("txt_search"), "Search HRG code / description",
            placeholder = "e.g. AA22 or Cerebrovascular"
          ),
          hr(),
          downloadButton(ns("btn_download"), "Download filtered data", class = "btn-sm btn-outline-primary w-100")
        )
      ),

      layout_columns(
        col_widths = 12,
        card(
          card_header("Cost vs Tariff Scatter — each point is one HRG"),
          plotlyOutput(ns("scatter"), height = "420px"),
          card_footer(
            tags$small(
              "Colour: red = cost exceeds tariff (loss); green = tariff exceeds cost (surplus). Size \u221d activity volume. Dashed line = parity.",
              class = "footnote"
            )
          )
        )
      ),

      card(
        card_header(
          div(class = "d-flex justify-content-between align-items-center",
            span("HRG Detail Table"),
            textOutput(ns("row_count"), inline = TRUE)
          )
        ),
        DTOutput(ns("tbl_hrg")),
        card_footer(
          tags$small("Sorted by absolute financial exposure (largest first).", class = "footnote")
        )
      )
    )
  )
}

hrgExplorerServer <- function(id, data) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Populate chapter choices from data
    observe({
      chapters <- data() |>
        filter(!is.na(hrg_code)) |>
        mutate(ch = hrg_chapter(hrg_code)) |>
        distinct(ch) |>
        arrange(ch) |>
        pull(ch)
      updateSelectInput(session, "sel_chapter",
        choices = c("All chapters" = "", chapters),
        selected = ""
      )
    })

    filtered <- reactive({
      d <- data() |> filter(!is.na(unit_cost), !is.na(national_price))

      if (input$sel_setting != "All") {
        d <- d |> filter(care_setting == input$sel_setting)
      }
      if (nchar(input$sel_chapter) > 0) {
        d <- d |> filter(hrg_chapter(hrg_code) == input$sel_chapter)
      }
      if (nchar(trimws(input$txt_search)) > 0) {
        q <- trimws(input$txt_search)
        d <- d |> filter(
          str_detect(toupper(hrg_code), toupper(q)) |
          str_detect(toupper(hrg_desc), toupper(q))
        )
      }
      d
    })

    output$row_count <- renderText({
      paste0(fmt_count(nrow(filtered())), " HRGs shown")
    })

    output$scatter <- renderPlotly({
      df <- filtered() |>
        mutate(
          colour    = ifelse(cost_tariff_gap > 0, NHS_RED, NHS_GREEN),
          size_norm = pmin(pmax(sqrt(coalesce(activity_vol, 1)) / 8, 4), 20),
          hover_txt = paste0(
            "<b>", hrg_code, "</b><br>",
            hrg_desc, "<br>",
            "Care setting: ", care_setting, "<br>",
            "Cost: ", fmt_gbp(unit_cost), "<br>",
            "Tariff: ", fmt_gbp(national_price), "<br>",
            "Gap: ", fmt_gbp(cost_tariff_gap),
            " (", fmt_pct(gap_pct), ")<br>",
            "Activity: ", fmt_count(activity_vol)
          )
        )

      max_val <- max(c(df$unit_cost, df$national_price), na.rm = TRUE) * 1.05
      min_val <- 0

      plot_ly(df,
        x = ~national_price, y = ~unit_cost,
        type = "scatter", mode = "markers",
        marker = list(
          color = df$colour,
          size  = df$size_norm,
          opacity = 0.65,
          line = list(color = "white", width = 0.5)
        ),
        text = ~hover_txt, hoverinfo = "text",
        customdata = ~hrg_code
      ) |>
        add_lines(
          x = c(min_val, max_val), y = c(min_val, max_val),
          line = list(color = "grey", dash = "dash", width = 1),
          hoverinfo = "none", inherit = FALSE, showlegend = FALSE
        ) |>
        layout(
          xaxis = list(title = "2026/27 Tariff (£)", tickformat = ",.0f",
                       range = c(min_val, max_val)),
          yaxis = list(title = "2024/25 NCC Unit Cost (£)", tickformat = ",.0f",
                       range = c(min_val, max_val)),
          plot_bgcolor  = "#ffffff",
          paper_bgcolor = "#ffffff",
          showlegend = FALSE,
          margin = list(t = 10)
        ) |>
        config(displayModeBar = TRUE, modeBarButtonsToRemove = c("lasso2d", "select2d"))
    })

    output$tbl_hrg <- renderDT({
      df <- filtered() |>
        arrange(desc(abs(financial_exposure))) |>
        transmute(
          `HRG`          = hrg_code,
          `Description`  = hrg_desc,
          `Setting`      = care_setting,
          `Activity`     = fmt_count(activity_vol),
          `Unit Cost`    = fmt_gbp(unit_cost),
          `Tariff`       = fmt_gbp(national_price),
          `Gap (£)`      = fmt_gbp(cost_tariff_gap),
          `Gap (%)`      = fmt_pct(gap_pct),
          `Exposure`     = fmt_gbp(financial_exposure)
        )

      datatable(df, rownames = FALSE,
        options = list(
          pageLength = 15, scrollX = TRUE,
          dom = "lftip",
          columnDefs = list(list(className = "dt-right", targets = 3:8))
        )
      ) |>
        formatStyle("Gap (£)",
          color = styleInterval(0, c(NHS_GREEN, NHS_RED)),
          fontWeight = "bold"
        ) |>
        formatStyle("Gap (%)",
          color = styleInterval(0, c(NHS_GREEN, NHS_RED))
        )
    }, server = TRUE)

    output$btn_download <- downloadHandler(
      filename = function() paste0("hrg_cost_tariff_", Sys.Date(), ".csv"),
      content = function(file) {
        write.csv(filtered() |>
          select(hrg_code, hrg_desc, care_setting, activity_vol,
                 unit_cost, national_price, cost_tariff_gap, gap_pct, financial_exposure),
          file, row.names = FALSE
        )
      }
    )
  })
}
