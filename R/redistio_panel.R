#' Create a custom sidebar panel
#'
#' Defines a panel for the right sidebar of [draw()]. Supply `render` for a
#' simple summary of the current plan, or `ui` and `server` for a full Shiny
#' module. The panel is updated after each plan edit. Any expensive setup should
#' be placed outside `render` and `server` so it is only run on setup.
#'
#' @param title panel title, used as the tab label
#' @param render a function of the current plan that returns a data frame or
#'   Shiny tags. Data frames are shown as a compact table.
#' @param ui a function of `id` that returns Shiny UI
#' @param server a function of `id` and `ctx` that calls
#'   [shiny::moduleServer()]. See Details for the contents of `ctx`.
#' @param position where to place the panel. `'tab'` adds a tab beside
#'   Population and Precinct, computed only while visible. `'pinned'` places
#'   the panel above the tabs, always visible.
#'
#' @details
#' `ctx` is a list with:
#' * `plan`: reactive integer vector of district assignments, `NA` if
#'   unassigned
#' * `shp`: the `sf` object being drawn
#' * `ndists`: number of districts
#' * `pop_col`: name of the population column
#' * `tgt_pop`: target district population
#' * `pop_bounds`: minimum and maximum allowed district population
#' * `palette`: reactive character vector of district colors
#' * `hovered`: reactive row of the precinct under the cursor, or `NULL`
#' * `selected_district`: reactive district being painted, `NA` for the
#'   eraser, or `NULL`
#' * `map`: a function that returns a [mapgl::maplibre_proxy()] for the map
#'
#' @return a `redistio_panel` object for the `sidebar_panels` argument of
#'   [draw()]
#' @export
#'
#' @examples
#' # summary table of the plan, always visible
#' redistio_panel(
#'   'Unassigned',
#'   render = \(plan) data.frame(Precincts = sum(is.na(plan))),
#'   position = 'pinned'
#' )
#'
redistio_panel <- function(
  title,
  render = NULL,
  ui = NULL,
  server = NULL,
  position = c('tab', 'pinned')
) {
  position <- match.arg(position)

  if (!rlang::is_string(title)) {
    stop('`title` must be a single string.')
  }

  if (is.null(render)) {
    if (!is.function(ui) || !is.function(server)) {
      stop('Supply either `render` or both `ui` and `server` as functions.')
    }
  } else {
    if (!is.null(ui) || !is.null(server)) {
      stop('Supply either `render` or both `ui` and `server`, not both.')
    }
    if (!is.function(render)) {
      stop('`render` must be a function.')
    }
    ui <- function(id) {
      shiny::uiOutput(shiny::NS(id, 'panel'))
    }
    server <- function(id, ctx) {
      shiny::moduleServer(id, function(input, output, session) {
        output$panel <- shiny::renderUI({
          format_panel_table(render(ctx$plan()))
        })
      })
    }
  }

  structure(
    list(title = title, ui = ui, server = server, position = position),
    class = 'redistio_panel'
  )
}

prep_sidebar_panels <- function(sidebar_panels) {
  if (inherits(sidebar_panels, 'redistio_panel')) {
    sidebar_panels <- list(sidebar_panels)
  }

  is_panels <- is.list(sidebar_panels) &&
    all(vapply(sidebar_panels, inherits, logical(1), what = 'redistio_panel'))
  if (!is.null(sidebar_panels) && !is_panels) {
    stop('`sidebar_panels` must be a list of `redistio_panel()` objects.')
  }

  sidebar_panels |>
    unname() |>
    purrr::imap(function(panel, i) {
      panel$id <- paste0('sidebar_panel_', i)
      panel
    })
}

build_sidebar_panel_ui <- function(sidebar_panels, position) {
  sidebar_panels <- purrr::keep(sidebar_panels, \(p) p$position == position)

  if (position == 'pinned') {
    lapply(sidebar_panels, function(panel) {
      shiny::div(
        style = 'padding: 4px 8px; border-bottom: 1px solid #ccc;',
        shiny::tags$strong(style = 'font-size: 0.85em;', panel$title),
        panel$ui(panel$id)
      )
    })
  } else {
    lapply(sidebar_panels, function(panel) {
      bslib::nav_panel(
        title = panel$title,
        shiny::div(
          style = 'max-height: calc(100vh - 200px); overflow-y: auto;',
          panel$ui(panel$id)
        )
      )
    })
  }
}

format_panel_table <- function(x) {
  if (!is.data.frame(x)) {
    return(x)
  }

  td_style <- 'padding: 2px 4px; font-size: 0.85em;'
  td_r_style <- 'padding: 2px 4px; text-align: right; font-size: 0.85em; font-variant-numeric: tabular-nums;'
  styles <- ifelse(vapply(x, is.numeric, logical(1)), td_r_style, td_style)

  # prettyNum formats each value separately, so counts stay whole numbers
  cells <- lapply(x, function(col) {
    out <- prettyNum(col, big.mark = ',')
    out[is.na(col)] <- ''
    out
  })

  header <- shiny::tags$tr(
    purrr::map2(names(x), styles, function(nm, style) {
      shiny::tags$th(
        style = paste0(style, ' border-bottom: 2px solid #ccc;'),
        nm
      )
    })
  )

  rows <- lapply(seq_len(nrow(x)), function(i) {
    shiny::tags$tr(
      purrr::map2(cells, styles, \(col, style) {
        shiny::tags$td(style = style, col[i])
      })
    )
  })

  shiny::tags$table(
    style = 'width: 100%; border-collapse: collapse;',
    shiny::tags$thead(header),
    shiny::tags$tbody(rows)
  )
}
