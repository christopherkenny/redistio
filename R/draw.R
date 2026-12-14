#' Interactive Plan Drawing
#'
#' @param shp an `sf` tibble that you want to draw with
#' @param init_plan Plan to initialize with.
#' @param ndists Number of districts to draw if `init_plan` is not supplied.
#' @param layers Named list of `sf` objects to overlay. Also takes column names in `shp` to group by.
#' @param palette Color palette to fill shapes with. Default is `Polychrome 36` or,
#' if installed, `crayons::crayons$no_48`.
#' @param pop_tol the population tolerance.
#' @param pop_col Name of column in `shp` that contains population data.
#' @param adj_col Name of column in `shp` that contains adjacency information.
#' @param split_cols Names of column in `shp` that contain administrative units
#' @param elect_cols Names of column in `shp` that contain election data
#' @param demog_cols Names of column in `shp` that contain demographic data
#' @param plans a `redist_plans` object plans for browsing and comparison
#' @param plans_fn a function to add a reference plan to `plans` and compute summary statistics.
#'   Should follow the signature of `add_plan_stats()`.
#' @param hover_fn Function to generate tables for mouse hovering. Default is `hover_precinct()`.
#' @param sidebar_panels A list of custom panels for the right sidebar of the
#'   drawing view, each created with [redistio_panel()].
#' @param opts list of options. Default is `redistio_options()`
#'
#' @return Shiny app
#' @export
#'
#' @examples
#' if (interactive()) {
#'   draw(dc, dc$ward)
#'   draw(dc, dc$ward, layers = list(neighborhoods = 'adv_nbr'))
#' }
#'
draw <- function(
  shp,
  init_plan,
  ndists,
  palette = NULL,
  layers = NULL,
  pop_tol = 0.05,
  pop_col = 'pop',
  adj_col = 'adj',
  split_cols = guess_admins,
  elect_cols = guess_elections,
  demog_cols = guesstimate_demographics,
  plans = NULL,
  plans_fn = NULL,
  hover_fn = hover_precinct,
  sidebar_panels = NULL,
  opts = redistio_options()
) {
  # defaults ----
  def_opts <- redistio_options()
  poss_panels <- c(
    'draw',
    'demographics',
    'integrity',
    'elections',
    'algorithms',
    'plans',
    'comparisons'
  )

  # run basic inputs ----
  if (missing(shp)) {
    stop('`shp` missing, but required.')
  }

  if (!pop_col %in% names(shp)) {
    stop('`shp` must have a `pop` column.')
  }

  if (missing(init_plan)) {
    if (missing(ndists)) {
      stop('One of `init_plan` or `ndists` must be supplied.')
    } else {
      init_plan <- rep(NA_integer_, nrow(shp))
    }
  } else {
    if (missing(ndists)) {
      ndists <- length(unique(init_plan))
    }
  }

  if (is.character(init_plan)) {
    # TODO: think through allowing non 1, 2, ..., ndists inits
    init_plan <- as.integer(init_plan)
  }

  shp$redistio_id <- as.character(seq_len(length.out = nrow(shp)))

  if (!adj_col %in% names(shp)) {
    adj <- geomander::adjacency(shp)
  } else {
    adj <- shp[[adj_col]]
  }

  if (rlang::is_closure(split_cols)) {
    split_cols <- split_cols(shp)
  }

  if (rlang::is_closure(elect_cols)) {
    elect_cols <- elect_cols(shp)
  }
  for (i in seq_along(elect_cols)) {
    nom <- names(elect_cols)[i]
    shp <- shp |>
      dplyr::mutate(
        {{ nom }} := !!rlang::sym(elect_cols[[i]]$dem) /
          (!!rlang::sym(elect_cols[[i]]$dem) +
            !!rlang::sym(elect_cols[[i]]$rep))
      )
  }
  if (rlang::is_closure(demog_cols)) {
    demog_cols_eval <- demog_cols(shp)
    demog_cols <- names(demog_cols_eval)
    demog_cols <- c(intersect(names(shp), c('pop', 'vap', 'cvap')), demog_cols)
    demog_cols <- unique(demog_cols)
  }
  if (is.data.frame(demog_cols_eval)) {
    shp <- shp |>
      dplyr::left_join(
        y = demog_cols_eval |>
          dplyr::mutate(
            redistio_id = as.character(dplyr::row_number())
          ),
        by = 'redistio_id'
      )
  }

  # process shp components ----
  shp_proc <- prep_shp(shp, crs = opts$crs %||% def_opts$crs)
  shp_in <- shp_proc$all_cols
  shp <- shp_proc$no_list_cols

  # handle palettes ----
  palette <- prep_palette(palette, ndists)

  # prep layer colors ----
  layer_colors <- NULL
  if (!is.null(layers)) {
    layer_colors <- opts$layer_color %||% def_opts$layer_color
    if (length(layer_colors) == 1L) {
      layer_colors <- rep(layer_colors, length(layers))[seq_along(layers)]
    }
  }

  shp$fmt_pop <- scales::label_comma()(shp[[pop_col]])
  tot_pop <- sum(shp[[pop_col]])

  # prep hover ----
  shp_tb <- shp |>
    sf::st_drop_geometry() |>
    tibble::as_tibble()
  # sf::st_drop_geometry()
  # Using sf::st_drop_geometry causes a
  # Error in glue(str, .envir = .envir, .transformer = transformer, .cli = TRUE,  :
  # Expecting '}'
  # when used on a redist_map twice in a row

  hov <- hover_fn(
    shp_tb,
    pop = dplyr::starts_with('pop'),
    vap = dplyr::starts_with('vap')
  )

  # prep layers -----
  layers <- prep_layers(layers, shp)

  sidebar_panels <- prep_sidebar_panels(sidebar_panels)

  # other prep ----

  tgt_pop <- sum(shp[[pop_col]]) / ndists
  min_pop <- ceiling(tgt_pop * (1 - pop_tol))
  max_pop <- floor(tgt_pop * (1 + pop_tol))
  tgt_pop <- as.integer(round(tgt_pop))
  pretty_bounds <- paste0(
    'Population must be in [',
    scales::label_comma()(min_pop),
    ', ',
    scales::label_comma()(max_pop),
    '].'
  )

  use_algorithms <- inherits(shp_in, 'redist_map') &&
    opts$use_algorithms %||% def_opts$use_algorithms &&
    rlang::is_installed('redist')

  use_planscore <- inherits(shp_in, 'redist_map') &&
    opts$use_planscore %||% def_opts$use_planscore &&
    rlang::is_installed('planscorer') &&
    planscorer::ps_has_key()

  use_plans <- !is.null(plans) &&
    opts$use_plans %||% def_opts$use_plans &&
    rlang::is_installed('redist')

  use_comparisons <- !is.null(plans) &&
    !is.null(plans_fn) &&
    opts$use_comparisons %||% def_opts$use_comparisons &&
    rlang::is_installed('redist')

  if (!is.null(plans_fn) && is.null(plans)) {
    warning('`plans_fn` provided without `plans`. Ignoring `plans_fn`.')
  }

  # User Interface ----
  if (!is.null(opts$select_color)) {
    selection_html <- shiny::tags$style(
      shiny::HTML(
        paste0(
          'table.dataTable tr.active td, table.dataTable tr.active ',
          '{box-shadow: inset 0 0 0 9999px ',
          opts$select_color %||% def_opts$select_color,
          '!important;}'
        )
      )
    )
  } else {
    selection_html <- NULL
  }

  leaf_tiles <- opts$map_tiles %||% def_opts$map_tiles

  shiny::addResourcePath('assets', system.file('assets', package = 'redistio'))
  ui <- bslib::page_navbar(
    title = 'redistio',
    theme = bslib::bs_theme(
      preset = (opts$theme %||% def_opts$theme),
    ),
    id = 'navbar',
    header = shiny::tags$head(
      shiny::tags$link(
        rel = 'shortcut icon',
        href = 'https://raw.githubusercontent.com/christopherkenny/redistio/main/man/figures/logo.png'
      ),
      shiny::tags$link(
        rel = 'stylesheet',
        type = 'text/css',
        href = 'assets/styles.css'
      ),
      shiny::tags$script(src = 'assets/redistio-map.js'),
      shiny::tags$script(shiny::HTML(
        "
        Shiny.addCustomMessageHandler('trigger_map_screenshot', function(message) {
          var btn = document.querySelector('button.maplibregl-ctrl-screenshot, button.mapboxgl-ctrl-screenshot');
          if (btn) btn.click();
        });
      "
      ))
    ),

    # draw panel ----
    bslib::nav_panel(
      title = 'draw',
      class = 'p-0',
      selection_html,
      bslib::page_fillable(
        class = 'p-0',
        bslib::layout_sidebar(
          border = FALSE,
          border_radius = FALSE,
          fillable = TRUE,
          class = 'p-0',
          sidebar = bslib::sidebar(
            # color selector
            width = 300,
            id = 'map-left-sidebar',
            bslib::accordion(
              bslib::accordion_panel(
                'Edit districts',
                DT::DTOutput(outputId = 'district'),
                icon = shiny::icon('paintbrush'),
                style = 'padding: 0 !important'
              ),
              bslib::accordion_panel(
                'Fill',
                shiny::h5('Select fill columns'),
                shiny::selectInput(
                  inputId = 'fill_input',
                  label = 'Precinct fill type',
                  choices = c('District', 'Demographics', 'Elections'),
                  selected = 'District'
                ),
                shiny::selectizeInput(
                  inputId = 'fill_column',
                  label = 'Precinct fill column',
                  choices = 'District',
                  selected = NULL,
                  multiple = FALSE
                ),
                shiny::sliderInput(
                  inputId = 'fill_opacity',
                  label = 'Fill opacity',
                  min = 0,
                  max = 1,
                  step = 0.05,
                  value = 0.9
                ),
                shiny::numericInput(
                  inputId = 'precinct_border',
                  label = 'Precinct border weight',
                  min = 0,
                  max = 100,
                  value = 0.5
                ),
                colourpicker::colourInput(
                  inputId = 'precinct_linecolor',
                  label = 'Precinct border color',
                  value = opts$border_color %||% def_opts$border_color
                ),
                icon = shiny::icon('palette'),
                style = 'min-height: 30vh'
              )
            )
          ),
          bslib::layout_sidebar(
            border = FALSE,
            class = 'p-0',
            bslib::card(
              # interactive mapper
              id = 'map-card',
              full_screen = TRUE,
              mapgl::maplibreOutput(
                outputId = 'map',
                height = opts$leaflet_height %||% def_opts$leaflet_height,
              )
            ),
            sidebar = bslib::sidebar(
              # details area
              position = 'right',
              id = 'map-right-sidebar',
              width = 300,
              build_sidebar_panel_ui(sidebar_panels, 'pinned'),
              rlang::inject(bslib::navset_bar(
                id = 'tabRight',
                bslib::nav_panel(
                  title = 'Population',
                  shiny::div(
                    style = 'max-height: calc(100vh - 200px); overflow-y: auto;',
                    shiny::uiOutput('tab_pop')
                  )
                ),
                bslib::nav_panel(
                  title = 'Precinct',
                  shiny::div(
                    style = 'max-height: calc(100vh - 200px); overflow-y: auto;',
                    shiny::uiOutput('hover_panel')
                  )
                ),
                !!!build_sidebar_panel_ui(sidebar_panels, 'tab'),
                bslib::nav_menu(
                  title = 'More',
                  bslib::nav_panel(
                    'Export',
                    shiny::h5('Download assignment file'),
                    shiny::textInput(
                      'save_path',
                      label = 'Path to save assignment file',
                      value = opts$save_assignment_path %||%
                        def_opts$save_assignment_path
                    ),
                    shiny::selectizeInput(
                      'download_id',
                      'Select identifier column:',
                      choices = NULL,
                      selected = 'redistio_id',
                      multiple = FALSE
                    ),
                    shiny::downloadButton('save_plan', label = 'Export plan'),
                    shiny::h5('Download shapefile'),
                    shiny::textInput(
                      'save_shp_path',
                      label = 'Path to save shapefile',
                      value = opts$save_shape_path %||% def_opts$save_shape_path
                    ),
                    shiny::downloadButton(
                      'save_shp',
                      label = 'Export shapefile'
                    ),
                    shiny::h5('Screenshot map'),
                    shiny::actionButton(
                      'screenshot_map',
                      label = 'Capture screenshot',
                      icon = shiny::icon('camera')
                    )
                  ),
                  bslib::nav_panel(
                    'District colors',
                    lapply(seq_len(ndists), function(i) {
                      colourpicker::colourInput(
                        inputId = paste0('color_', i),
                        label = paste0('District ', i, ' color'),
                        value = palette[[i]] %||% palette[[i]]
                      )
                    }),
                    style = 'overflow-y: scroll; max-height: 70vh'
                  ),
                  bslib::nav_panel(
                    'Tools',
                    discontiguousUI('discontiguous'),
                    unassignedUI('unassigned')
                  ),
                  bslib::nav_panel(
                    'Color from file',
                    color_from_fileUI('colorFromFile')
                  ),
                  bslib::nav_panel(
                    'Color from column',
                    color_from_columnUI('colorFromColumn')
                  ),
                  ,
                  align = 'right'
                ),
                selected = 'Precinct'
              ))
            )
          ) # end layout_sidebar
        ), # end layout_sidebar

        gap = 0,
        padding = 0
      ), # end page_fillable
    ),
    demographicsUI('demographics'),
    integrityUI('integrity'),
    electionsUI('elections'),
    if (use_plans) {
      plansUI('plans', opts, def_opts)
    } else {
      NULL
    },
    if (use_comparisons) {
      comparisonsUI('comparisons')
    } else {
      NULL
    },
    if (use_algorithms) {
      algorithmsUI('algorithms', opts, def_opts, ndists, shp)
    } else {
      NULL
    },
    # planscore panel ----
    if (use_planscore) {
      bslib::nav_panel(
        title = 'PlanScore',
        bslib::page_fillable(
          planscoreUI('planscore')
        )
      )
    } else {
      NULL
    },
    bslib::nav_spacer(),
    bslib::nav_item(
      shiny::actionButton(
        inputId = 'undo',
        label = 'Undo last change',
        icon = shiny::icon('rotate-left'),
        class = 'btn-primary'
      ),
    )
  )

  # Server ----
  server <- function(input, output, session) {
    # panel controls ----
    req_panels <- opts$panels %||% def_opts$panels
    if (!use_algorithms) {
      poss_panels <- setdiff(poss_panels, 'algorithms')
      req_panels <- setdiff(req_panels, 'algorithms')
    }
    if (!use_plans) {
      poss_panels <- setdiff(poss_panels, 'plans')
      req_panels <- setdiff(req_panels, 'plans')
    }
    if (!use_comparisons) {
      poss_panels <- setdiff(poss_panels, 'comparisons')
      req_panels <- setdiff(req_panels, 'comparisons')
    }
    if (!all(req_panels %in% poss_panels)) {
      stop('Invalid panel selection')
    }
    hide_panels <- setdiff(poss_panels, c(req_panels, 'draw'))
    for (panel in hide_panels) {
      shiny::hideTab(inputId = 'navbar', target = panel)
    }

    # reactives ----
    alg_pal <- scales::col_factor(palette = 'viridis', domain = NULL)
    redistio_curr_plan <- shiny::reactiveValues(pl = init_plan)
    redistio_alg_plan <- shiny::reactiveValues(pl = NULL, plans = NULL)
    clicked <- shiny::reactiveValues(clickedMarker = NULL)
    palette_reactive <- shiny::reactiveVal(palette)
    initial_locks <- as.character(
      opts$locked_districts %||% def_opts$locked_districts %||% integer(0)
    )
    locks_reactive <- shiny::reactiveVal(initial_locks)

    tab_pop_static <- dplyr::tibble(
      District = paste0(
        "<p class='distr-sel' style='background-color:",
        palette[c(NA_integer_, seq_len(ndists))],
        ";'> ",
        c(as.character(shiny::icon('eraser')), seq_len(ndists)),
        ' </p>'
      ),
      Lock = generate_lock_icons(ndists, initial_locks),
      Population = distr_pop(
        shp[[pop_col]],
        total = tot_pop,
        plan = init_plan,
        ndists = ndists
      ),
      Deviation = as.integer(
        distr_pop(
          shp[[pop_col]],
          total = tot_pop,
          plan = init_plan,
          ndists = ndists
        ) -
          c(0L, rep(tgt_pop, ndists))
      )
    )
    val <- shiny::reactiveVal(tab_pop_static)
    map_sub <- shiny::reactiveVal(shp)
    map_sub_in <- shiny::reactiveVal(shp_in)

    alg_plans_static <- tibble::tibble(
      draw = factor(),
      dev = double()
    )

    alg_plans <- shiny::reactiveVal(alg_plans_static)

    pal <- shiny::reactiveVal(
      as.character(palette)
    )

    hover_header_data <- shiny::reactiveVal(list(
      district = NULL,
      precinct = NULL
    ))

    # undo ----
    undo_l <- shiny::reactiveVal(undo_log(l = undo_init(10L), pl = init_plan))

    # draw panel ----

    output$map <- mapgl::renderMaplibre({
      base_map <- mapgl::maplibre(
        bounds = shp,
        style = leaf_tiles
      ) |>
        mapgl::add_source(
          id = 'redistio',
          data = create_mapgl_source(
            shp,
            cols = c(demog_cols, names(elect_cols)),
            districts = init_plan
          )
        ) |>
        mapgl::add_fill_layer(
          source = 'redistio',
          id = 'precinct_fill',
          fill_color = district_palette(palette),
          fill_opacity = 0.9,
          fill_outline_color = '#00000000'
        ) |>
        mapgl::add_line_layer(
          id = 'precinct_border',
          source = 'redistio',
          line_color = opts$border_color %||% def_opts$border_color,
          line_width = 0.5
        ) |>
        mapgl::set_projection(opts$projection %||% def_opts$projection)

      if (!is.null(layers)) {
        for (i in seq_along(layers)) {
          base_map <- base_map |>
            mapgl::add_line_layer(
              source = layers[[i]],
              id = names(layers)[i],
              line_width = opts$layer_weight %||% def_opts$layer_weight,
              line_color = layer_colors[i]
            )
        }
        base_map <- base_map |>
          mapgl::add_layers_control(
            layers = names(layers),
            collapsible = TRUE
          )
      }

      base_map |>
        mapgl::add_screenshot_control(
          position = 'bottom-left',
          filename = 'redistio-plan'
        )
    })

    if (!is.null(hover_fn)) {
      enable_map_hover(
        session,
        id = 'map',
        layer_id = 'precinct_fill',
        delay = opts$debounce %||% def_opts$debounce
      )
    }

    shiny::observeEvent(input$map_feature_click, {
      clicked$map_feature_click <- input$map_feature_click
    })

    shiny::observeEvent(
      eventExpr = clicked$map_feature_click,
      handlerExpr = {
        click <- clicked$map_feature_click
        clicked$map_feature_click <- NULL
        if (is.null(click)) {
          return(NULL)
        }

        if (!identical(click$layer, 'precinct_fill')) {
          return(NULL)
        }

        if (is.null(input$district_rows_selected)) {
          return(NULL)
        }

        click_id <- get_mapgl_feature_id(click)

        if (as.integer(click_id) > nrow(shp)) {
          return(NULL)
        }

        idx <- which(shp$redistio_id == click_id)
        new_dist <- ifelse(
          input$district_rows_selected == 1,
          NA_integer_,
          input$district_rows_selected - 1L
        )
        locked_dists <- as.integer(locks_reactive())
        if (
          isTRUE(redistio_curr_plan$pl[idx] %in% locked_dists) ||
            isTRUE(new_dist %in% locked_dists)
        ) {
          return(NULL)
        }

        redistio_curr_plan$pl[idx] <- new_dist

        undo_l(undo_log(undo_l(), redistio_curr_plan$pl))

        new_tb_pop <- val()
        new_tb_pop$Population <- distr_pop(
          shp[[pop_col]],
          total = tot_pop,
          plan = redistio_curr_plan$pl,
          ndists = ndists
        )
        new_tb_pop$Deviation <- as.integer(
          new_tb_pop$Population - c(0L, rep(tgt_pop, ndists))
        )
        val(new_tb_pop)

        feature_id <- click$id %||% (as.integer(click_id) - 1L)
        mapgl::maplibre_proxy('map') |>
          set_district_state(new_dist, feature_ids = feature_id)

        hover_header <- hover_header_data()
        if (identical(hover_header$precinct, as.integer(click_id))) {
          hover_header_data(list(
            district = new_dist,
            precinct = as.integer(click_id)
          ))
        }
      }
    )

    shiny::observeEvent(
      list(input$fill_opacity, input$precinct_border, input$precinct_linecolor),
      {
        mapgl::maplibre_proxy('map') |>
          update_shape_style(
            input$fill_column,
            pal(),
            input$fill_opacity,
            input$precinct_border,
            input$precinct_linecolor
          )
      }
    )

    # district stats ----
    output$district <- DT::renderDT(
      {
        shiny::isolate(val()) |>
          DT::datatable(
            options = list(
              dom = 't',
              ordering = FALSE,
              scrollY = 'calc(100vh - 220px)',
              scrollCollapse = TRUE,
              pageLength = ndists + 1L
            ),
            style = 'bootstrap',
            rownames = FALSE,
            escape = FALSE,
            selection = list(target = 'row', mode = 'single', selected = 2),
            colnames = c('District', '', 'Pop.', 'Dev.')
          ) |>
          DT::formatRound(columns = c('Population', 'Deviation'), digits = 0)
      },
      server = TRUE
    )

    dt_proxy <- DT::dataTableProxy('district')

    shiny::observe({
      DT::replaceData(
        proxy = dt_proxy,
        val(),
        rownames = FALSE,
        resetPaging = FALSE,
        clearSelection = 'none'
      )
    })

    shiny::observeEvent(input$lock_click, {
      district <- as.character(input$lock_click$district)
      current_locks <- locks_reactive()
      if (district %in% current_locks) {
        locks_reactive(setdiff(current_locks, district))
      } else {
        locks_reactive(c(current_locks, district))
      }
      new_tb <- val()
      new_tb$Lock <- generate_lock_icons(ndists, locks_reactive())
      val(new_tb)
    })

    shiny::outputOptions(output, 'district', suspendWhenHidden = FALSE)

    output$tab_pop <- shiny::renderUI({
      tab_data <- val()
      fmt <- scales::label_comma(accuracy = 1)

      td_style <- 'padding: 2px 4px; font-size: 0.85em;'
      td_r_style <- 'padding: 2px 4px; text-align: right; font-size: 0.85em; font-variant-numeric: tabular-nums;'

      header <- shiny::tags$tr(
        shiny::tags$th(
          style = paste0(td_style, ' border-bottom: 2px solid #ccc;'),
          ''
        ),
        shiny::tags$th(
          style = paste0(td_r_style, ' border-bottom: 2px solid #ccc;'),
          'Pop.'
        ),
        shiny::tags$th(
          style = paste0(td_r_style, ' border-bottom: 2px solid #ccc;'),
          'Dev.'
        )
      )

      rows <- lapply(seq_len(nrow(tab_data)), function(i) {
        dist <- trimws(stringr::str_extract(tab_data$District[i], ' \\d+ '))
        pop <- tab_data$Population[i]
        dev <- tab_data$Deviation[i]
        is_district <- !is.na(dist) && !is.na(nchar(dist)) && nchar(dist) > 0
        out_of_bounds <- isTRUE(is_district && (pop < min_pop || pop > max_pop))
        row_class <- if (out_of_bounds) 'redistio-oob' else NULL

        shiny::tags$tr(
          class = row_class,
          shiny::tags$td(
            style = td_style,
            if (!isTRUE(nchar(dist) > 0)) '' else dist
          ),
          shiny::tags$td(style = td_r_style, fmt(pop)),
          shiny::tags$td(style = td_r_style, fmt(dev))
        )
      })

      shiny::tagList(
        shiny::tags$style(shiny::HTML(
          '.redistio-oob td { background-color: rgba(255, 0, 0, 0.3) !important; }'
        )),
        shiny::tags$table(
          style = 'width: 100%; border-collapse: collapse;',
          shiny::tags$thead(header),
          shiny::tags$tbody(do.call(shiny::tagList, rows))
        ),
        shiny::tags$div(
          style = 'padding: 4px; font-size: 0.8em; color: #666;',
          pretty_bounds
        )
      )
    })

    # undo logic ----
    shiny::observeEvent(input$undo, {
      # don't do anything if there's nothing to do
      if (undo_l()$undo_index <= 1L) {
        return(NULL)
      }

      undo_l(undo_once(undo_l()))

      last_pl <- undo_l()$undo[[undo_l()$undo_index]]
      changed <- which(
        last_pl != redistio_curr_plan$pl |
          xor(is.na(last_pl), is.na(redistio_curr_plan$pl))
      )
      redistio_curr_plan$pl <- last_pl

      mapgl::maplibre_proxy('map') |>
        set_district_state(last_pl[changed], feature_ids = changed - 1L) |>
        update_shape_style(
          input$fill_column,
          pal(),
          input$fill_opacity,
          input$precinct_border,
          input$precinct_linecolor
        )

      new_tb_pop <- val()
      new_tb_pop$Population <- distr_pop(
        shp[[pop_col]],
        total = tot_pop,
        plan = redistio_curr_plan$pl,
        ndists = ndists
      )
      new_tb_pop$Deviation <- as.integer(
        new_tb_pop$Population - c(0L, rep(tgt_pop, ndists))
      )
      val(new_tb_pop)
    })

    # precinct stats ----
    output$hover_panel <- shiny::renderUI({
      hd <- hover_header_data()
      if (is.null(hd$precinct)) {
        return(shiny::tags$div(
          style = 'padding: 8px;',
          shiny::tags$em('Hover over a precinct')
        ))
      }

      col_name <- paste0('V', hd$precinct)
      if (!col_name %in% names(hov)) {
        return(NULL)
      }

      hover_data <- hov[c('group', 'rowname', col_name)]
      names(hover_data)[3] <- 'value'
      groups <- unique(hover_data$group)
      fmt <- scales::label_comma(accuracy = 1)

      table_rows <- lapply(groups, function(g) {
        gd <- hover_data[hover_data$group == g, ]
        c(
          list(shiny::tags$tr(
            shiny::tags$td(
              colspan = '2',
              style = 'font-weight: 600; padding: 3px 2px 1px; border-bottom: 1px solid #ccc; font-size: 0.72em; color: #555;',
              g
            )
          )),
          lapply(seq_len(nrow(gd)), function(i) {
            shiny::tags$tr(
              shiny::tags$td(
                style = 'padding: 1px 2px; font-size: 0.75em;',
                gd$rowname[i]
              ),
              shiny::tags$td(
                style = 'padding: 1px 2px; text-align: right; font-size: 0.75em; font-variant-numeric: tabular-nums;',
                fmt(gd$value[i])
              )
            )
          })
        )
      })

      shiny::tagList(
        shiny::tags$div(
          style = 'padding: 2px 0; margin-bottom: 2px; font-size: 0.8em;',
          shiny::tags$strong(paste0(
            'District: ',
            redistio_curr_plan$pl[hd$precinct]
          )),
          ' ',
          shiny::tags$span(
            style = 'color: #666;',
            paste0('(Precinct ', hd$precinct, ')')
          )
        ),
        shiny::tags$table(
          style = 'width: 100%; border-collapse: collapse;',
          do.call(shiny::tagList, unlist(table_rows, recursive = FALSE))
        )
      )
    })

    shiny::observeEvent(input$map_feature_hover, {
      hover_event <- input$map_feature_hover
      if (!is.null(hover_event)) {
        if (input$tabRight == 'Precinct') {
          id <- as.integer(get_mapgl_feature_id(hover_event))
          col_name <- paste0('V', id)
          if (col_name %in% names(hov)) {
            hover_header_data(list(
              district = redistio_curr_plan$pl[id],
              precinct = id
            ))
          }
        }
      }
    })

    # downloader ----
    shiny::updateSelectizeInput(
      session,
      'download_id',
      choices = names(shp),
      selected = 'redistio_id',
      server = TRUE
    )

    output$save_plan <- shiny::downloadHandler(
      filename = function() {
        input$save_path
      },
      content = function(file) {
        df <- tibble::tibble(
          !!input$download_id := shp[[input$download_id]],
          District = redistio_curr_plan$pl
        )

        utils::write.csv(
          x = df,
          file = file,
          row.names = FALSE
        )
      }
    )
    shiny::outputOptions(output, 'save_plan', suspendWhenHidden = FALSE)

    output$save_shp <- shiny::downloadHandler(
      filename = function() {
        input$save_shp_path
      },
      content = function(file) {
        shp |>
          tibble::as_tibble() |>
          sf::st_as_sf() |>
          dplyr::mutate(
            District = redistio_curr_plan$pl
          ) |>
          dplyr::group_by(.data$District) |>
          dplyr::summarise() |>
          sf::st_write(file)
      }
    )

    shiny::observeEvent(input$screenshot_map, {
      session$sendCustomMessage('trigger_map_screenshot', list())
    })

    # fill mini panel ----
    shiny::observeEvent(input$fill_input, {
      if (input$fill_input == 'District') {
        shiny::updateSelectizeInput(
          session,
          'fill_column',
          choices = c('District'),
          selected = NULL,
          server = FALSE
        )
        pal(as.character(palette_reactive()))
      } else if (input$fill_input == 'Elections') {
        shiny::updateSelectizeInput(
          session,
          'fill_column',
          choices = names(elect_cols),
          selected = names(elect_cols)[1],
          server = FALSE
        )
      } else {
        shiny::updateSelectizeInput(
          session,
          'fill_column',
          choices = demog_cols,
          selected = demog_cols[1],
          server = FALSE
        )
        # have to update pal depending on fill column, no new pal
      }
    })

    shiny::observeEvent(
      input$fill_column,
      {
        if (input$fill_input == 'Demographics') {
          if (input$fill_column %in% c('pop', 'vap', 'cvap')) {
            pal(
              mapgl::interpolate_palette(
                data = shp,
                column = input$fill_column,
                method = 'equal',
                n = length(as.character(
                  opts$palette_pop %||% def_opts$palette_pop
                )),
                colors = as.character(
                  opts$palette_pop %||% def_opts$palette_pop
                ),
                na_color = opts$na_color %||% def_opts$na_color
              )
            )
          } else {
            pal(
              percent_palette(
                column = input$fill_column,
                palette = as.character(
                  opts$palette_pct %||% def_opts$palette_pct
                ),
                na_color = opts$na_color %||% def_opts$na_color
              )
            )
          }
        } else if (input$fill_input == 'Elections') {
          pal(
            percent_palette(
              column = input$fill_column,
              palette = as.character(
                opts$palette_party %||% def_opts$palette_party
              ),
              na_color = opts$na_color %||% def_opts$na_color
            )
          )
        }
        mapgl::maplibre_proxy('map') |>
          update_shape_style(
            input$fill_column,
            pal(),
            input$fill_opacity,
            input$precinct_border,
            input$precinct_linecolor
          )
      },
      ignoreInit = FALSE
    )

    # district color mini panel ----
    shiny::observeEvent(
      eventExpr = lapply(seq_len(ndists), function(i) {
        input[[paste0('color_', i)]]
      }),
      handlerExpr = {
        # update palette
        palette_reactive(
          vapply(
            seq_len(ndists),
            function(i) {
              input[[paste0('color_', i)]]
            },
            FUN.VALUE = character(1)
          )
        )
        pal(palette_reactive())

        # update selection table
        new_color_tbl <- val()
        new_color_tbl$District <- paste0(
          "<p class='distr-sel' style='background-color:",
          palette_reactive()[c(NA_integer_, seq_len(ndists))],
          ";'> ",
          c(as.character(shiny::icon('eraser')), seq_len(ndists)),
          ' </p>'
        )
        new_color_tbl$Lock <- generate_lock_icons(ndists, locks_reactive())
        val(new_color_tbl)

        if (input$fill_input == 'District') {
          mapgl::maplibre_proxy('map') |>
            update_shape_style(
              input$fill_column,
              pal(),
              input$fill_opacity,
              input$precinct_border,
              input$precinct_linecolor
            )
        }
      }
    )

    # tools mini panel ----
    discontiguousServer(
      'discontiguous',
      redistio_curr_plan,
      adj,
      shp,
      shiny::reactive(mapgl::maplibre_proxy('map'))
    )

    unassignedServer(
      'unassigned',
      redistio_curr_plan,
      shp,
      shiny::reactive(mapgl::maplibre_proxy('map'))
    )

    color_from_fileServer(
      'colorFromFile',
      redistio_curr_plan,
      shp,
      shiny::reactive(mapgl::maplibre_proxy('map')),
      input$fill_column,
      input$fill_opacity,
      input$precinct_border,
      input$precinct_linecolor,
      pal,
      undo_l,
      undo_log,
      val,
      tot_pop,
      ndists,
      tgt_pop
    )

    color_from_columnServer(
      'colorFromColumn',
      redistio_curr_plan,
      shp,
      shiny::reactive(mapgl::maplibre_proxy('map')),
      input$fill_column,
      input$fill_opacity,
      input$precinct_border,
      input$precinct_linecolor,
      pal,
      undo_l,
      undo_log,
      val,
      tot_pop,
      ndists,
      tgt_pop
    )

    # custom sidebar panels ----
    # read-only views so custom panels cannot bypass the undo log
    panel_ctx <- list(
      plan = shiny::reactive(redistio_curr_plan$pl),
      shp = shp,
      ndists = ndists,
      pop_col = pop_col,
      tgt_pop = tgt_pop,
      pop_bounds = as.integer(c(min_pop, max_pop)),
      palette = shiny::reactive(palette_reactive()),
      hovered = shiny::reactive({
        if (is.null(input$map_feature_hover)) {
          return(NULL)
        }
        as.integer(get_mapgl_feature_id(input$map_feature_hover))
      }),
      # row 1 of the district table is the eraser
      selected_district = shiny::reactive({
        row <- input$district_rows_selected
        if (is.null(row)) {
          return(NULL)
        }
        c(NA_integer_, seq_len(ndists))[row]
      }),
      # bind to the app session; a module session would namespace the id
      map = \() mapgl::maplibre_proxy('map', session = session)
    )
    for (panel in sidebar_panels) {
      panel$server(panel$id, panel_ctx)
    }

    # planscore nav panel ----
    planscoreServer(
      'planscore',
      redistio_curr_plan,
      shp
    )

    demographicsServer('demographics', shp, redistio_curr_plan)
    integrityServer('integrity', shp, redistio_curr_plan, adj, split_cols)
    electionsServer('elections', shp_tb, redistio_curr_plan)

    if (use_algorithms) {
      algorithmsServer(
        'algorithms',
        session,
        shp,
        shp_in,
        redistio_curr_plan,
        ndists,
        palette_reactive,
        input$fill_opacity,
        input$precinct_border,
        input$precinct_linecolor,
        input$fill_column,
        leaf_tiles,
        layers,
        layer_colors,
        opts,
        def_opts,
        val,
        tot_pop,
        tgt_pop,
        pop_col,
        undo_l
      )
    }

    # plans and comparisons ----
    if (use_plans || use_comparisons) {
      plans_reactive <- shiny::reactiveVal(plans)
    }

    if (use_plans) {
      plansServer(
        'plans',
        session,
        plans_reactive,
        shp,
        shp_in,
        redistio_curr_plan,
        ndists,
        palette_reactive,
        input$fill_opacity,
        input$precinct_border,
        input$precinct_linecolor,
        leaf_tiles,
        layers,
        layer_colors,
        opts,
        def_opts,
        val,
        tot_pop,
        tgt_pop,
        pop_col,
        undo_l
      )
    }

    if (use_comparisons) {
      comparisonsServer(
        'comparisons',
        session,
        plans_reactive,
        plans_fn,
        shp_in,
        redistio_curr_plan,
        ndists,
        opts,
        def_opts
      )
    }
  }

  # run app ----
  shiny::shinyApp(ui = ui, server = server)
}
