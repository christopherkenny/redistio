distr_pop <- function(pop, total, plan, ndists) {
  district <- match(plan, seq_len(ndists))
  assigned <- which(!is.na(district))
  pops <- numeric(ndists)
  if (length(assigned) > 0L) {
    totals <- rowsum(
      as.double(pop[assigned]),
      district[assigned],
      reorder = FALSE
    )
    pops[as.integer(rownames(totals))] <- totals[, 1L]
  }
  c(total - sum(pops), pops)
}

generate_lock_icons <- function(ndists, locked_districts) {
  c(
    '',
    vapply(
      seq_len(ndists),
      function(i) {
        locked <- as.character(i) %in% locked_districts
        icon_char <- if (locked) '\U0001F512' else '\U0001F513'
        paste0(
          "<span class='lock-toggle' data-district='",
          i,
          "' onmousedown='event.stopPropagation()'",
          " onclick='Shiny.setInputValue(\"lock_click\", {district: ",
          i,
          ", time: Date.now()})'>",
          icon_char,
          '</span>'
        )
      },
      character(1)
    )
  )
}

# Keep only geometry and required properties for mapgl rendering.
create_mapgl_source <- function(
  shp,
  id_col = 'redistio_id',
  cols = NULL,
  districts = NULL
) {
  cols <- unique(c(id_col, cols))
  cols <- intersect(cols, names(shp))

  source <- shp[, cols]
  if (!is.null(districts)) {
    if (length(districts) != nrow(source)) {
      rlang::abort('`districts` must have one value per map feature.')
    }
    source$redistio_district <- as.integer(districts)
  }

  source
}

get_mapgl_feature_id <- function(feature, id_col = 'redistio_id') {
  props <- feature$properties
  if (!is.null(props) && !is.null(props[[id_col]])) {
    return(as.character(props[[id_col]]))
  }

  as.character(feature$id)
}
