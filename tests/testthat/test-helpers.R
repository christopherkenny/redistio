test_that('distr_pop computes district populations', {
  pop <- c(100, 200, 300, 400)
  plan <- c(1, 1, 2, 2)
  total <- sum(pop)

  result <- distr_pop(pop, total, plan, ndists = 2)
  expect_equal(result, c(0, 300, 700))
})

test_that('distr_pop handles unassigned precincts', {
  pop <- c(100, 200, 300, 400)
  plan <- c(1, NA, 2, 2)
  total <- sum(pop)

  result <- distr_pop(pop, total, plan, ndists = 3)
  expect_equal(result, c(200, 100, 700, 0))
  expect_equal(distr_pop(pop, total, rep(NA_integer_, 4L), 2L), c(1000, 0, 0))
  expect_equal(distr_pop(numeric(), 0, integer(), 2L), c(0, 0, 0))
})

test_that('distr_pop avoids integer overflow in district totals', {
  pop <- rep(.Machine$integer.max, 2L)
  expect_equal(distr_pop(pop, sum(pop), c(1L, 1L), 1L), c(0, sum(pop)))
})

test_that('generate_lock_icons marks locked districts', {
  result <- generate_lock_icons(ndists = 3, locked_districts = c('1', '3'))
  expect_length(result, 4)
  expect_true(grepl('\U0001F512', result[2])) # district 1 locked
  expect_true(grepl('\U0001F513', result[3])) # district 2 unlocked
  expect_true(grepl('\U0001F512', result[4])) # district 3 locked
})

test_that('create_mapgl_source keeps only geometry and id', {
  shp <- dc
  shp$redistio_id <- seq_len(nrow(shp))
  result <- create_mapgl_source(shp, id_col = 'redistio_id')
  expect_equal(ncol(result), 2)
})

test_that('create_mapgl_source can keep fill columns', {
  shp <- dc
  shp$redistio_id <- seq_len(nrow(shp))
  result <- create_mapgl_source(
    shp,
    id_col = 'redistio_id',
    cols = c('pop', 'vap', 'not_a_column')
  )

  expect_true(all(
    c('redistio_id', 'pop', 'vap', 'geometry') %in% names(result)
  ))
  expect_false('not_a_column' %in% names(result))
})

test_that('create_mapgl_source adds initial district properties', {
  shp <- dc
  shp$redistio_id <- seq_len(nrow(shp))
  result <- create_mapgl_source(shp, districts = shp$ward)

  expect_equal(result$redistio_district, as.integer(shp$ward))
})

test_that('get_mapgl_feature_id prefers source properties', {
  feature <- list(
    id = 0,
    properties = list(redistio_id = '12')
  )

  expect_equal(get_mapgl_feature_id(feature), '12')
})

test_that('get_mapgl_feature_id falls back to feature id', {
  feature <- list(id = 0, properties = list())

  expect_equal(get_mapgl_feature_id(feature), '0')
})
