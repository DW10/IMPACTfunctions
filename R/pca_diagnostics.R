#' PCA Diagnostics Dashboard
#'
#' Launch an interactive Shiny dashboard for checking how
#' \code{proccess_pca_data()} reconstructed PCA and NCA use for each admission.
#'
#' @param diagnotic_return The list returned by \code{proccess_pca_data()} with
#'   \code{diagnostics = TRUE}: the processed flowsheet rows, the hourly
#'   results and the NCA rows. A two-element list from an earlier version
#'   also works, without the NCA concentrations.
#'
#' @return Invisibly returns NULL. Launches an interactive Shiny application for
#'   browsing diagnostic plots by admission CSN.
#'
#' @details
#' Find an admission by typing all or part of its \code{admission_csn} in the
#' search box, or step through admissions with the Previous/Next buttons (or
#' the left and right arrow keys).
#'
#' For the selected admission the dashboard shows:
#' \itemize{
#'   \item \strong{Opioids given}: one row per drug and delivery (PCA or NCA)
#'     with the route, syringe concentration, fitted PCA bolus size, first and
#'     last hour, total and peak hourly dose in mg, and the parenteral oral
#'     morphine equivalent (OME).
#'   \item \strong{PCA flowsheets}: one row per flowsheet type with the number of
#'     readings, the documentation type guessed (cumulative or incremental) and
#'     the number of resets flagged.
#'   \item \strong{Charted flowsheet values}: the raw charted values in their own
#'     units, the corrected cumulative curve, and the readings flagged as resets.
#'   \item \strong{Cumulative dose}: each flowsheet converted to mg against the
#'     best estimate returned by \code{proccess_pca_data()}.
#'   \item \strong{Hourly dose}: the hourly mg returned, by drug and delivery.
#' }
#'
#' Requires interactive mode. Will exit with an error if run non-interactively
#' or if input is not a properly formatted list.
#'
#' @examples
#' \dontrun{
#' results <- proccess_pca_data(data, diagnostics = TRUE)
#' pca_diagnostics(results)
#' }
#'
#' @export
#' @import shiny ggplot2 dplyr patchwork
#' @importFrom rlang .data
pca_diagnostics <- function(diagnotic_return) {

  if (!interactive()) {
    cli::cli_alert_danger("Not running interactive mode, unable to start diagnostic dashboard.")
    return(invisible())
  } else if (typeof(diagnotic_return) != "list"){
    cli::cli_alert_danger("You have not supplied a list, unable to start diagnostic dashboard.
                          Ensure that you use {.arg diagnostics = TRUE} in the {.fn proccess_pca_data} function and pass the output directly to this function.")
    return(invisible())
  }

  diag <- pca_diag_prepare(diagnotic_return)

  if (length(diag$csn_list) == 0) {
    cli::cli_alert_danger("There are no admissions in the diagnostic output.")
    return(invisible())
  }

  runApp(pca_diag_app(diag))

  return(invisible())
}

# The Shiny app behind pca_diagnostics(), built from pca_diag_prepare() output.
pca_diag_app <- function(diag) {
  csn_list <- diag$csn_list

  # Left/right arrow keys press Prev/Next, unless the user is typing in a box.
  arrow_keys <- tags$script(HTML("
    document.addEventListener('keydown', function(e) {
      var tag = (e.target.tagName || '').toLowerCase();
      if (tag === 'input' || tag === 'textarea') return;
      if (e.key === 'ArrowLeft')  document.getElementById('dec').click();
      if (e.key === 'ArrowRight') document.getElementById('inc').click();
    });"))

  ui <- fluidPage(
    arrow_keys,
    tags$style(HTML("
      .pca-nav .btn { width: 100%; }
      .pca-tbl table { font-size: 13px; width: 100%; }
      .pca-pos { color: #555; margin-top: 6px; }")),
    titlePanel("PCA Diagnostics"),
    sidebarLayout(
      sidebarPanel(
        width = 4,
        selectizeInput(
          "csn", "Find admission (type all or part of the admission_csn)",
          choices = NULL,
          options = list(placeholder = "Search admission_csn...", maxOptions = 50)
        ),
        fluidRow(
          class = "pca-nav",
          column(6, actionButton("dec", "← Previous")),
          column(6, actionButton("inc", "Next →"))
        ),
        div(class = "pca-pos", textOutput("csn_label")),
        hr(),
        h4("Opioids given"),
        div(class = "pca-tbl", tableOutput("drug_table")),
        h4("PCA flowsheets"),
        div(class = "pca-tbl", tableOutput("flowsheet_table")),
        hr(),
        actionButton("exit", "Exit", class = "btn-danger")
      ),
      mainPanel(
        width = 8,
        plotOutput("plots", height = "900px")
      )
    )
  )

  server <- function(input, output, session) {

    i <- reactiveVal(1)

    updateSelectizeInput(session, "csn", choices = csn_list,
                         selected = csn_list[1], server = TRUE)

    # Searching for a CSN snaps to it.
    observeEvent(input$csn, {
      pos <- match(input$csn, csn_list)
      if (!is.na(pos)) i(pos)
    })

    observeEvent(input$inc, i(min(i() + 1, length(csn_list))))
    observeEvent(input$dec, i(max(i() - 1, 1)))
    observeEvent(input$exit, stopApp())

    # Keep the search box showing the admission on screen.
    observeEvent(i(), {
      if (!identical(input$csn, csn_list[i()])) {
        updateSelectizeInput(session, "csn", choices = csn_list,
                             selected = csn_list[i()], server = TRUE)
      }
    })

    current <- reactive(pca_diag_subset(diag, csn_list[i()]))

    output$csn_label <- renderText({
      paste0("Admission ", i(), " of ", length(csn_list), ": ", csn_list[i()])
    })

    output$drug_table <- renderTable(
      pca_diag_drug_summary(current()),
      striped = TRUE, na = "–"
    )

    output$flowsheet_table <- renderTable(
      pca_diag_flowsheet_summary(current()),
      striped = TRUE, na = "–"
    )

    output$plots <- renderPlot(pca_diag_plot(current(), csn_list[i()]))
  }

  shinyApp(ui, server)
}


# Internal helpers for pca_diagnostics() --------------------------------------

# CSNs as text, without scientific notation for large numeric CSNs.
pca_diag_csn_chr <- function(x) {
  if (is.numeric(x)) format(x, scientific = FALSE, trim = TRUE) else as.character(x)
}

# Unpack the diagnostics list and add a text CSN key to each table. The CSN
# list covers the results too, so admissions with NCA rows only are included.
pca_diag_prepare <- function(diagnotic_return) {
  flowsheet <- diagnotic_return[[1]]
  results <- diagnotic_return[[2]]
  nca <- if (length(diagnotic_return) >= 3) diagnotic_return[[3]] else NULL

  add_key <- function(df) {
    if (is.null(df) || !"admission_csn" %in% names(df)) return(NULL)
    df$csn_key <- pca_diag_csn_chr(df$admission_csn)
    df
  }

  flowsheet <- add_key(flowsheet)
  results <- add_key(results)
  nca <- add_key(nca)

  list(
    flowsheet = flowsheet,
    results = results,
    nca = nca,
    csn_list = unique(c(results$csn_key, flowsheet$csn_key, nca$csn_key))
  )
}

# The rows of each table for one admission.
pca_diag_subset <- function(diag, csn) {
  pick <- function(df) if (is.null(df)) NULL else df[df$csn_key == csn, , drop = FALSE]
  list(flowsheet = pick(diag$flowsheet), results = pick(diag$results), nca = pick(diag$nca))
}

# Readable labels for flowsheet types, giving the unit they are plotted in.
# volume_given is converted to mg before the diagnostics are returned.
pca_diag_type_label <- function(type) {
  pca_diag_relabel(type, c(doses_given = "Doses given (count)",
                           mg_given = "mg given (mg)",
                           volume_given = "Volume given (as mg)"))
}

# Replace values found in the names of `labels`; keep the rest.
pca_diag_relabel <- function(x, labels) {
  out <- unname(labels[x])
  ifelse(is.na(out), x, out)
}

# Dose in mg, with mcg alongside when below 1 mg (eg fentanyl).
pca_diag_format_mg <- function(x) {
  out <- ifelse(
    !is.na(x) & x > 0 & x < 1,
    paste0(signif(x, 3), " mg (", signif(x * 1000, 3), " mcg)"),
    paste0(round(x, 2), " mg")
  )
  out[is.na(x)] <- NA_character_
  out
}

pca_diag_collapse <- function(x) {
  x <- unique(x[!is.na(x) & x != ""])
  if (length(x) == 0) NA_character_ else paste(x, collapse = ", ")
}

# One row per drug and delivery: route, concentration, fitted bolus, timing,
# totals and OME.
pca_diag_drug_summary <- function(current) {
  res <- current$results
  if (is.null(res) || nrow(res) == 0) {
    return(data.frame(Note = "No PCA or NCA doses returned for this admission."))
  }

  totals <- res %>%
    group_by(simple_generic_name, delivery) %>%
    summarise(
      start = min(recorded_date, na.rm = TRUE),
      end = max(recorded_date, na.rm = TRUE),
      total_mg = sum(binned_value, na.rm = TRUE),
      peak_mg = max(binned_value, na.rm = TRUE),
      equivelence = first(equivelence),
      total_ome = sum(binned_value_ome, na.rm = TRUE),
      .groups = "drop"
    )

  # Route and concentration from the dictionary columns of the source rows.
  sources <- bind_rows(
    if (!is.null(current$flowsheet)) mutate(current$flowsheet, delivery = "PCA"),
    if (!is.null(current$nca)) mutate(current$nca, delivery = "NCA")
  )
  if (nrow(sources) > 0) {
    for (col in c("administration_route", "concentration", "mg_per_dose")) {
      if (!col %in% names(sources)) sources[[col]] <- NA
    }
    details <- sources %>%
      filter(!is.na(simple_generic_name)) %>%
      group_by(simple_generic_name, delivery) %>%
      summarise(
        route = pca_diag_collapse(administration_route),
        concentration = coalesce(pca_diag_collapse(concentration), "not in dictionary"),
        bolus = if (all(is.na(mg_per_dose))) NA_real_ else first(stats::na.omit(mg_per_dose)),
        .groups = "drop"
      )
    totals <- left_join(totals, details, by = c("simple_generic_name", "delivery"))
  } else {
    totals <- mutate(totals, route = NA_character_, concentration = NA_character_,
                     bolus = NA_real_)
  }

  hours <- as.numeric(difftime(totals$end, totals$start, units = "hours"))

  data.frame(
    Drug = totals$simple_generic_name,
    Delivery = totals$delivery,
    Route = totals$route,
    Concentration = totals$concentration,
    `PCA bolus` = ifelse(totals$delivery == "PCA" & is.na(totals$bolus), "not fitted",
                         pca_diag_format_mg(totals$bolus)),
    From = format(totals$start, "%d %b %H:%M"),
    To = format(totals$end, "%d %b %H:%M"),
    Hours = round(hours, 1),
    `Total` = pca_diag_format_mg(totals$total_mg),
    `Peak hourly` = pca_diag_format_mg(totals$peak_mg),
    `OME factor` = totals$equivelence,
    `Total OME` = pca_diag_format_mg(totals$total_ome),
    check.names = FALSE
  )
}

# One row per PCA flowsheet type: readings, documentation type and resets.
pca_diag_flowsheet_summary <- function(current) {
  fl <- current$flowsheet
  if (is.null(fl) || nrow(fl) == 0 || !"reset" %in% names(fl)) {
    return(data.frame(Note = "No PCA flowsheet rows (NCA only)."))
  }

  fl %>%
    filter(!is.na(flowsheet_type)) %>%
    group_by(flowsheet_type) %>%
    summarise(
      rows = pca_diag_collapse(format(flowsheet_row_epic_id, scientific = FALSE, trim = TRUE)),
      readings = sum(!is.na(value)),
      doc_type = pca_diag_collapse(flowsheet_doc_type),
      resets = sum(reset %in% TRUE),
      recovered = sum(reset_true %in% FALSE),
      zeros = sum(reset_to_zero %in% TRUE),
      .groups = "drop"
    ) %>%
    transmute(
      Flowsheet = pca_diag_type_label(flowsheet_type),
      `Epic row` = rows,
      Readings = readings,
      Documentation = doc_type,
      `Resets flagged` = resets,
      `Drop recovered` = recovered,
      `Zero readings` = zeros
    ) %>%
    as.data.frame(check.names = FALSE)
}

# Stacked plots for one admission: charted values, cumulative mg, hourly mg.
pca_diag_plot <- function(current, csn) {
  fl <- current$flowsheet
  res <- current$results
  has_fl <- !is.null(fl) && nrow(fl) > 0 && "cumulative_value" %in% names(fl)
  has_res <- !is.null(res) && nrow(res) > 0

  if (!has_fl && !has_res) {
    return(ggplot() + annotate("text", x = 0, y = 0, size = 6,
                               label = paste("No data for admission", csn)) +
             theme_void())
  }

  dates <- if (has_fl && has_res) c(fl$recorded_date, res$recorded_date)
           else if (has_fl) fl$recorded_date
           else res$recorded_date
  x_limits <- range(dates, na.rm = TRUE) + c(-1, 1) * 3600

  base_theme <- list(
    scale_x_datetime(limits = x_limits, date_labels = "%d %b\n%H:%M"),
    theme_minimal(base_size = 13),
    theme(legend.position = "right", plot.title = element_text(face = "bold"),
          strip.text.y = element_text(angle = 0, hjust = 0))
  )

  panels <- list()

  if (has_fl) {
    fl <- fl %>% filter(!is.na(flowsheet_type))

    doc_types <- fl %>%
      filter(!is.na(flowsheet_doc_type)) %>%
      distinct(flowsheet_type, flowsheet_doc_type) %>%
      group_by(flowsheet_type) %>%
      summarise(doc = paste(flowsheet_doc_type, collapse = "/"), .groups = "drop")

    fl <- fl %>%
      left_join(doc_types, by = "flowsheet_type") %>%
      mutate(
        panel = paste0(pca_diag_type_label(flowsheet_type), "\n", coalesce(doc, "")),
        # Show the doses curve as a count, matching the charted values.
        charted_cumulative = if_else(flowsheet_type == "doses_given",
                                     cumulative_value / mg_per_dose, cumulative_value),
        # Label for the mg panel, where every curve is in mg.
        series = pca_diag_relabel(flowsheet_type, c(
          doses_given = "Doses \u00d7 bolus",
          mg_given = "mg given",
          volume_given = "Volume \u00d7 concentration"
        ))
      )

    charted <- fl %>% filter(!is.na(value))

    flags <- bind_rows(
      charted %>% filter(reset %in% TRUE) %>% mutate(flag = "Reset flagged"),
      charted %>% filter(reset_true %in% FALSE) %>% mutate(flag = "Drop recovered (not a reset)"),
      charted %>% filter(reset_to_zero %in% TRUE) %>% mutate(flag = "Zero reading")
    )
    flag_levels <- c("Reset flagged", "Drop recovered (not a reset)", "Zero reading")
    flags$flag <- factor(flags$flag, levels = flag_levels)

    panels$charted <- ggplot(charted, aes(x = recorded_date)) +
      geom_line(aes(y = value, colour = "Charted value"), na.rm = TRUE) +
      geom_point(aes(y = value, colour = "Charted value"), shape = 4, na.rm = TRUE) +
      geom_line(data = fl, aes(y = charted_cumulative, colour = "Corrected cumulative"),
                linewidth = 0.9, na.rm = TRUE) +
      geom_point(data = flags, aes(y = value, shape = flag, fill = flag),
                 size = 3, stroke = 1, na.rm = TRUE,
                 show.legend = c(shape = TRUE, fill = TRUE, colour = FALSE)) +
      facet_grid(panel ~ ., scales = "free_y") +
      scale_colour_manual(NULL, values = c("Charted value" = "grey55",
                                           "Corrected cumulative" = "black")) +
      scale_shape_manual("Flags", values = c(21, 3, 21), limits = flag_levels, drop = FALSE) +
      scale_fill_manual("Flags", values = c("orange", "purple", "red"), limits = flag_levels,
                        drop = FALSE) +
      labs(title = "Charted flowsheet values", x = NULL, y = "Charted value") +
      base_theme

    fl_mg <- fl %>% filter(!is.na(cumulative_value))
  } else {
    fl_mg <- NULL
  }

  # Best estimate drawn wide and pale underneath, so the flowsheet curves it
  # was built from stay visible on top of it.
  cumulative <- ggplot(mapping = aes(x = recorded_date)) +
    labs(title = "Cumulative dose", x = NULL, y = "mg")
  if (has_res) {
    res <- res %>%
      mutate(estimate = paste0(simple_generic_name, " (", delivery, ")"))
    cumulative <- cumulative + labs(linetype = "Best estimate") +
      geom_line(data = res, aes(y = cumulative_sum, linetype = estimate),
                colour = "grey20", alpha = 0.35, linewidth = 2.5, na.rm = TRUE)
  }
  if (!is.null(fl_mg) && nrow(fl_mg) > 0) {
    cumulative <- cumulative + labs(colour = "Flowsheet (mg)") +
      geom_line(data = fl_mg, aes(y = cumulative_value, colour = series,
                                  group = interaction(series, simple_generic_name)),
                linewidth = 0.8, na.rm = TRUE)
  }
  panels$cumulative <- cumulative + base_theme

  if (has_res) {
    panels$hourly <- ggplot(res, aes(x = recorded_date, y = binned_value, fill = estimate)) +
      geom_col(width = 3600 * 0.9, na.rm = TRUE) +
      labs(title = "Hourly dose returned", x = NULL, y = "mg per hour", fill = NULL) +
      base_theme
  }

  heights <- c(charted = 2, cumulative = 1.5, hourly = 1)[names(panels)]
  patchwork::wrap_plots(panels, ncol = 1, heights = heights)
}
