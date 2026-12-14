# Create a custom sidebar panel

Defines a panel for the right sidebar of
[`draw()`](http://www.christophertkenny.com/redistio/reference/draw.md).
Supply `render` for a simple summary of the current plan, or `ui` and
`server` for a full Shiny module. Panels update whenever the plan
changes, including after undo or imports.

## Usage

``` r
redistio_panel(
  title,
  render = NULL,
  ui = NULL,
  server = NULL,
  position = c("tab", "pinned")
)
```

## Arguments

- title:

  panel title, used as the tab label

- render:

  a function of the current plan that returns a data frame or Shiny
  tags. Data frames are shown as a compact table.

- ui:

  a function of `id` that returns Shiny UI

- server:

  a function of `id` and `ctx` that calls
  [`shiny::moduleServer()`](https://rdrr.io/pkg/shiny/man/moduleServer.html).
  See Details for the contents of `ctx`.

- position:

  where to place the panel. `'tab'` adds a tab beside Population and
  Precinct, computed only while visible. `'pinned'` places the panel
  above the tabs, always visible.

## Value

a `redistio_panel` object for the `sidebar_panels` argument of
[`draw()`](http://www.christophertkenny.com/redistio/reference/draw.md)

## Details

Expensive setup, like building lookup tables, belongs outside `render`
and `server` so it runs once rather than after every edit.

`ctx` is a list with:

- `plan`: reactive integer vector of district assignments, `NA` if
  unassigned

- `shp`: the `sf` object being drawn

- `ndists`: number of districts

- `pop_col`: name of the population column

- `tgt_pop`: target district population

- `pop_bounds`: minimum and maximum allowed district population

- `palette`: reactive character vector of district colors

- `hovered`: reactive row of the precinct under the cursor, or `NULL`

- `selected_district`: reactive district being painted, `NA` for the
  eraser, or `NULL`

- `map`: a function that returns a
  [`mapgl::maplibre_proxy()`](https://walker-data.com/mapgl/reference/maplibre_proxy.html)
  for the map

## Examples

``` r
# summary table of the plan, always visible
redistio_panel(
  'Unassigned',
  render = \(plan) data.frame(Precincts = sum(is.na(plan))),
  position = 'pinned'
)
#> $title
#> [1] "Unassigned"
#> 
#> $ui
#> function (id) 
#> {
#>     shiny::uiOutput(shiny::NS(id, "panel"))
#> }
#> <bytecode: 0x556fd6065148>
#> <environment: 0x556fd6063260>
#> 
#> $server
#> function (id, ctx) 
#> {
#>     shiny::moduleServer(id, function(input, output, session) {
#>         output$panel <- shiny::renderUI({
#>             format_panel_table(render(ctx$plan()))
#>         })
#>     })
#> }
#> <bytecode: 0x556fd6061820>
#> <environment: 0x556fd6063260>
#> 
#> $position
#> [1] "pinned"
#> 
#> attr(,"class")
#> [1] "redistio_panel"
```
