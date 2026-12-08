# Copyright (c) 2026 YOUR NAME. Licensed under CC BY-NC 4.0 (SPDX: CC-BY-NC-4.0)
# https://creativecommons.org/licenses/by-nc/4.0/
# ------------------------------------------------------------------
# Place-name suffixes in Great Britain  (OS Open Names + Shiny)
#
# Setup
#   1. Download "OS Open Names" (CSV) from https://osdatahub.os.uk/data/downloads/open/OpenNames
#   2. Unzip it into a folder called  OS_Open_Names/  next to this file
#      (it contains DATA/*.csv and DOC/OS_Open_Names_Header.csv)
#   3. Put suffixes.txt next to this file
#   4. install.packages(c("shiny","leaflet","data.table","sf","MASS","terra","DT",
#                          "rnaturalearth","rnaturalearthdata"))
#   5. shiny::runApp()
# The first launch builds a cache (places.rds); later launches are fast.
# ------------------------------------------------------------------
library(shiny); library(leaflet); library(data.table)
library(sf); library(MASS); library(terra); library(DT)

DATA_DIR    <- "OS_Open_Names"
CACHE       <- "places.rds"
SUFFIX_FILE <- "suffixes.txt"
XL <- c(0, 700000); YL <- c(0, 1250000)          # British National Grid extent

# ---- 1. Data ------------------------------------------------------
BCACHE <- "boundaries.rds"

# Approximate postcode areas/districts: Voronoi cells around district centroids
# (mean of their postcode-unit points), clipped to the GB coastline.
build_boundaries <- function(pc) {
  gb <- rnaturalearth::ne_countries(scale = "medium", type = "map_units",
          geounit = c("England", "Scotland", "Wales"), returnclass = "sf") |>
    st_transform(27700) |> st_union() |> st_make_valid()
  pts <- st_as_sf(pc[!is.na(x)], coords = c("x", "y"), crs = 27700)
  env <- st_buffer(st_as_sfc(st_bbox(pts)), 1e5)
  v <- st_voronoi(st_union(pts), env) |> st_collection_extract("POLYGON") |> st_sf()
  v <- st_join(v, pts["district"])
  v <- v[!is.na(v$district) & !duplicated(v$district), ]
  v <- suppressWarnings(st_intersection(st_make_valid(v), gb))
  v$area <- sub("[0-9].*", "", v$district)
  a <- aggregate(v["district"], by = list(area = v$area), FUN = function(x) x[1])
  prep <- function(s) st_transform(st_simplify(s, dTolerance = 300), 4326)
  list(gb = prep(st_sf(geometry = gb)), districts = prep(v[, c("district", "area")]),
       areas = prep(a["area"]))
}

build_places <- function() {
  all_csv <- list.files(DATA_DIR, "\\.csv$", recursive = TRUE, full.names = TRUE,
                        ignore.case = TRUE)
  is_hdr  <- grepl("header", basename(all_csv), ignore.case = TRUE)
  files   <- all_csv[!is_hdr & !grepl("/DOC/", all_csv, ignore.case = TRUE)]
  if (length(files) == 0)
    stop("No CSV files found in '", DATA_DIR, "' (working directory: ", getwd(),
         "). Set DATA_DIR to the unzipped OS Open Names folder.")
  # Standard OS Open Names column layout (used if the header file is missing)
  hdr <- c("ID", "NAMES_URI", "NAME1", "NAME1_LANG", "NAME2", "NAME2_LANG", "TYPE",
           "LOCAL_TYPE", "GEOMETRY_X", "GEOMETRY_Y", "MOST_DETAIL_VIEW_RES",
           "LEAST_DETAIL_VIEW_RES", "MBR_XMIN", "MBR_YMIN", "MBR_XMAX", "MBR_YMAX",
           "POSTCODE_DISTRICT", "POSTCODE_DISTRICT_URI", "POPULATED_PLACE",
           "POPULATED_PLACE_URI", "POPULATED_PLACE_TYPE", "DISTRICT_BOROUGH",
           "DISTRICT_BOROUGH_URI", "DISTRICT_BOROUGH_TYPE", "COUNTY_UNITARY",
           "COUNTY_UNITARY_URI", "COUNTY_UNITARY_TYPE", "REGION", "REGION_URI",
           "COUNTRY", "COUNTRY_URI", "RELATED_SPATIAL_OBJECT", "SAME_AS_DBPEDIA",
           "SAME_AS_GEONAMES")
  if (any(is_hdr)) hdr <- names(fread(all_csv[is_hdr][1], nrows = 0))
  message("Reading ", length(files), " files...")
  keep  <- c("ID", "NAME1", "NAME2", "TYPE", "LOCAL_TYPE", "GEOMETRY_X",
             "GEOMETRY_Y", "POSTCODE_DISTRICT", "COUNTRY")
  res <- lapply(files, function(f) {
    x <- fread(f, header = FALSE, col.names = hdr, encoding = "UTF-8",
               colClasses = "character", fill = TRUE, showProgress = FALSE)
    # postcode units -> per-district sums (used to build approximate boundaries)
    pc <- x[TYPE == "other" & LOCAL_TYPE == "Postcode",
            .(sx = sum(as.numeric(GEOMETRY_X)), sy = sum(as.numeric(GEOMETRY_Y)), n = .N),
            by = .(district = sub(" .*", "", NAME1))]
    list(pl = x[TYPE == "populatedPlace", ..keep], pc = pc)
  })
  d  <- rbindlist(lapply(res, `[[`, "pl"))
  pc <- rbindlist(lapply(res, `[[`, "pc"))[
          , .(x = sum(sx) / sum(n), y = sum(sy) / sum(n)), by = district]
  saveRDS(build_boundaries(pc), BCACHE)
  d[, `:=`(GEOMETRY_X = as.numeric(GEOMETRY_X), GEOMETRY_Y = as.numeric(GEOMETRY_Y))]
  d <- unique(d, by = "ID")
  d[, key  := tolower(trimws(NAME1))]
  d[, district := fifelse(POSTCODE_DISTRICT == "", NA_character_, POSTCODE_DISTRICT)]
  d[, area := sub("^([A-Z]+).*", "\\1", district)]
  pts <- st_as_sf(d, coords = c("GEOMETRY_X", "GEOMETRY_Y"), crs = 27700, remove = FALSE)
  ll  <- st_coordinates(st_transform(pts, 4326))
  d[, `:=`(lon = ll[, 1], lat = ll[, 2])]
  saveRDS(d, CACHE)
  d
}
if (!file.exists(CACHE) || !file.exists(BCACHE)) build_places()
places_all <- readRDS(CACHE)
places_all[, key2 := tolower(trimws(fifelse(is.na(NAME2), "", NAME2)))]
bnd <- readRDS(BCACHE)
local_types <- sort(unique(places_all$LOCAL_TYPE))

# ---- 2. Suffix helpers --------------------------------------------
base_suffixes <- trimws(readLines(SUFFIX_FILE, warn = FALSE))
base_suffixes <- base_suffixes[nzchar(base_suffixes)]

# "burg/burgh/borough" -> one group; match at end of full name or of any word
suffix_regex <- function(label, mode, compound = FALSE) {
  v   <- tolower(trimws(strsplit(label, "/")[[1]]))
  alt <- paste0(if (compound) "\\p{L}" else "", "(", paste(v, collapse = "|"), ")")
  if (mode == "end") paste0(alt, "$") else paste0(alt, "(?!\\p{L})")
}
has_suffix <- function(d, label, mode, on = "both", compound = FALSE) {
  rx <- suffix_regex(label, mode, compound)   # d: data.table with key and key2
  h1 <- grepl(rx, d$key,  perl = TRUE)
  h2 <- grepl(rx, d$key2, perl = TRUE)
  switch(on, name1 = h1, name2 = h2, h1 | h2)
}

# ---- 3. Kernel density helpers ------------------------------------
# sd_km = standard deviation of the Gaussian kernel (kde2d expects 4*sd)
kde_grid <- function(x, y, sd_km) {
  if (length(x) < 5) return(NULL)
  h <- 4 * sd_km * 1000
  kde2d(x, y, h = c(h, h), n = c(120, 220), lims = c(XL, YL))$z
}
to_rast <- function(z)
  rast(t(z)[ncol(z):1, ], crs = "EPSG:27700", extent = ext(XL[1], XL[2], YL[1], YL[2]))

add_div <- function(map, z, group, opacity = 0.7) {   # z = log2 ratio in [-3, 3]
  pal <- colorNumeric("RdBu", c(-3, 3), reverse = TRUE, na.color = "transparent")
  addRasterImage(map, to_rast(z), colors = pal, opacity = opacity,
                 project = TRUE, group = group)
}

add_density <- function(map, z, col, group, opacity = 0.75) {
  z[z < 0.03 * max(z)] <- NA
  r   <- to_rast(z)
  pal <- colorNumeric(c(colorRampPalette(c("white", col))(5)[2], col),
                      domain = range(z, na.rm = TRUE), na.color = "transparent")
  addRasterImage(map, r, colors = pal, opacity = opacity, project = TRUE, group = group)
}

# ---- 4. UI --------------------------------------------------------
ui <- fluidPage(
  titlePanel("Place-name suffixes in Great Britain"),
  sidebarLayout(
    sidebarPanel(width = 3,
      selectizeInput("suffix", "Suffix(es)", choices = base_suffixes,
                     selected = "ton", multiple = TRUE),
      textInput("custom", "Add your own (comma-separated, '/' for variants)",
                placeholder = "e.g. stead, by, combe/coombe"),
      radioButtons("mode", "Match",
        c("End of the full name" = "end", "End of any word in the name" = "word")),
      radioButtons("on", "Match on",
        c("Both names" = "both", "NAME1 (primary name)" = "name1",
          "NAME2 (second name, e.g. Welsh/English variant)" = "name2")),
      checkboxInput("compound", "Compounds only (at least one letter before the suffix in the same word)", FALSE),
      checkboxGroupInput("types", "Settlement type", local_types,
        selected = intersect(c("City", "Town", "Village", "Hamlet",
                               "Other Settlement", "Suburb"), local_types)),
      checkboxGroupInput("layers", "Layers",
        c("Points" = "pts", "Density (KDE)" = "kde",
          "Relative density (suffix / all names)" = "rel",
          "Postcode areas shaded by location quotient (first suffix)" = "lq",
          "Compare two suffixes A vs B (log2 ratio of densities)" = "cmp"),
        selected = "pts"),
      conditionalPanel("input.layers && input.layers.indexOf('cmp') > -1",
        selectInput("cmpA", "A (red = more A than B)", choices = NULL),
        selectInput("cmpB", "B (blue = more B than A)", choices = NULL)),
      selectInput("base", "Basemap",
        c("OpenStreetMap" = "OpenStreetMap.Mapnik", "Esri grey" = "Esri.WorldGrayCanvas",
          "Esri topographic" = "Esri.WorldTopoMap", "None (outline only)" = "none")),
      radioButtons("pcb", "Postcode boundaries (approximate)",
        c("None" = "none", "Areas (e.g. DL)" = "areas", "Districts (e.g. DL10)" = "districts"),
        inline = TRUE),
      sliderInput("bw", "Kernel SD (km)", 5, 60, 20, step = 5),
      sliderInput("rad", "Point size", 1, 8, 3, step = 0.5),
      downloadButton("dl", "Download matches (CSV)"),
      helpText("Relative density = KDE of the selected suffix divided by the KDE of all ",
               "selected-type names. Values > 0 (log2) mean the suffix is over-represented ",
               "compared with the general density of settlements.")
    ),
    mainPanel(width = 9, tabsetPanel(
      tabPanel("Map", leafletOutput("map", height = 700)),
      tabPanel("Postcode specificity",
        fluidRow(
          column(4, selectInput("spec_suffix", "Suffix", choices = NULL)),
          column(4, radioButtons("lvl", "Level", c("Postcode area (e.g. DL)" = "area",
                   "Postcode district (e.g. DL10)" = "district"), inline = TRUE)),
          column(4, numericInput("minN", "Min. names in postcode unit", 20, 1))),
        helpText("LQ = share of names with the suffix in the unit / share in all GB. ",
                 "p: one-sided binomial test, Benjamini-Hochberg adjusted."),
        DTOutput("spec")),
      tabPanel("Discover suffixes",
        fluidRow(
          column(4, sliderInput("k", "Ending length (letters)", 2, 7, 4)),
          column(4, numericInput("minCount", "Min. occurrences", 50, 5))),
        helpText("Most frequent word-final letter strings among place names. ",
                 "top_share close to 1 = geographically concentrated candidate."),
        DTOutput("disc"))
    ))
  )
)

# ---- 5. Server ----------------------------------------------------
server <- function(input, output, session) {
  hs <- function(d, s) has_suffix(d, s, input$mode, input$on, input$compound)

  places <- reactive({
    req(input$types)
    places_all[LOCAL_TYPE %in% input$types]
  })

  selected <- reactive({
    cu <- trimws(unlist(strsplit(input$custom, ",")))
    unique(c(input$suffix, cu[nzchar(cu)]))
  })
  observe({
    s <- selected()
    updateSelectInput(session, "spec_suffix", choices = s)
    updateSelectInput(session, "cmpA", choices = s, selected = s[1])
    updateSelectInput(session, "cmpB", choices = s, selected = s[min(2, length(s))])
  })

  cols <- reactive({
    n <- length(selected())
    setNames(hcl.colors(max(n, 3), "Dark 3")[seq_len(n)], selected())
  })

  z_all <- reactive(kde_grid(places()$GEOMETRY_X, places()$GEOMETRY_Y, input$bw))

  output$map <- renderLeaflet({
    req(length(selected()) > 0)
    d <- places(); sel <- selected(); cl <- cols()
    m <- leaflet(options = leafletOptions(preferCanvas = TRUE)) |>
      fitBounds(-8, 49.9, 1.9, 58.8)
    if (input$base != "none") m <- addProviderTiles(m, input$base)
    m <- addPolygons(m, data = bnd$gb, fill = FALSE, color = "#333333", weight = 1.2)
    groups <- character()
    if (input$pcb != "none") {
      m <- addPolygons(m, data = bnd[[input$pcb]], fill = FALSE, color = "#8a5a00",
        weight = 0.8, opacity = 0.7, group = "Postcode boundaries",
        label = if (input$pcb == "areas") ~area else ~district)
      groups <- "Postcode boundaries"
    }
    for (s in sel) {
      hit <- d[hs(d, s)]
      if ("kde" %in% input$layers) {
        z <- kde_grid(hit$GEOMETRY_X, hit$GEOMETRY_Y, input$bw)
        if (!is.null(z)) { g <- paste0("KDE: ", s)
          m <- add_density(m, z, cl[[s]], g); groups <- c(groups, g) }
      }
      if ("rel" %in% input$layers) {
        zs <- kde_grid(hit$GEOMETRY_X, hit$GEOMETRY_Y, input$bw); za <- z_all()
        if (!is.null(zs) && !is.null(za)) {
          rel <- (zs / sum(zs)) / (za / sum(za))
          rel[za < 0.05 * max(za)] <- NA          # mask sparsely settled areas
          l2 <- pmin(log2(rel), 3); l2[l2 < 0] <- NA
          g <- paste0("Relative: ", s)
          m <- add_density(m, l2 + 1e-9, cl[[s]], g); groups <- c(groups, g)
        }
      }
      if ("pts" %in% input$layers && nrow(hit) > 0) {
        m <- addCircleMarkers(m, data = hit, lng = ~lon, lat = ~lat, radius = input$rad,
          stroke = FALSE, fillOpacity = 0.75, color = cl[[s]], group = s,
          popup = ~paste0("<b>", NAME1, "</b>", ifelse(is.na(NAME2) | NAME2 == "", "",
                          paste0(" / ", NAME2)), "<br>", LOCAL_TYPE, "<br>", district))
        groups <- c(groups, s)
      }
    }
    if ("cmp" %in% input$layers && isTruthy(input$cmpA) && isTruthy(input$cmpB) &&
        input$cmpA != input$cmpB && all(c(input$cmpA, input$cmpB) %in% sel)) {
      ha <- d[hs(d, input$cmpA)]; hb <- d[hs(d, input$cmpB)]
      za <- kde_grid(ha$GEOMETRY_X, ha$GEOMETRY_Y, input$bw)
      zb <- kde_grid(hb$GEOMETRY_X, hb$GEOMETRY_Y, input$bw)
      if (!is.null(za) && !is.null(zb)) {
        pa <- za / sum(za); pb <- zb / sum(zb)
        l2 <- pmax(pmin(log2(pa / pb), 3), -3)
        l2[(pa + pb) < 0.05 * max(pa + pb)] <- NA      # mask sparse areas
        g  <- paste0("A/B: ", input$cmpA, " vs ", input$cmpB)
        m  <- add_div(m, l2, g) |>
          addLegend("topleft", pal = colorNumeric("RdBu", c(-3, 3), reverse = TRUE),
                    values = c(-3, 3),
                    title = paste0("log2 (", input$cmpA, " / ", input$cmpB, ")"))
        groups <- c(groups, g)
      }
    }
    if ("lq" %in% input$layers) {
      s1 <- sel[1]; d1 <- d[!is.na(area)]
      d1[, hit := hs(d1, s1)]
      p0 <- mean(d1$hit)
      lq <- d1[, .(N = .N, k = sum(hit)), by = area][N >= 20]
      lq[, LQ := (k / N) / p0][, l2 := pmax(pmin(log2(LQ), 2), -2)]
      a  <- merge(bnd$areas, lq, by = "area")
      pal <- colorNumeric("RdBu", c(-2, 2), reverse = TRUE)
      m <- addPolygons(m, data = a, weight = 0.5, color = "#555555",
             fillColor = ~pal(l2), fillOpacity = 0.55, group = "LQ by postcode area",
             label = ~sprintf("%s: %d of %d names, LQ %.2f", area, k, N, LQ)) |>
        addLegend("bottomleft", pal = pal, values = c(-2, 2),
                  title = paste0("log2 LQ: ", s1))
      groups <- c(groups, "LQ by postcode area")
    }
    m |> addLegend("bottomright", colors = unname(cl),
                   labels = paste0(names(cl), " (", sapply(names(cl), function(s)
                     sum(hs(d, s))), ")"), title = "Suffix") |>
      addLayersControl(overlayGroups = groups, options = layersControlOptions(collapsed = FALSE))
  })

  output$dl <- downloadHandler(
    filename = function() paste0("suffix_matches_", Sys.Date(), ".csv"),
    content  = function(file) {
      d <- places()
      out <- rbindlist(lapply(selected(), function(s)
        d[hs(d, s), .(suffix = s, NAME1, NAME2, LOCAL_TYPE, district, area,
                      easting = GEOMETRY_X, northing = GEOMETRY_Y, lon, lat)]))
      fwrite(out, file, bom = TRUE)
    })

  output$spec <- renderDT({
    req(input$spec_suffix)
    d <- copy(places()); d <- d[!is.na(get(input$lvl))]
    d[, hit := hs(d, input$spec_suffix)]
    p0  <- mean(d$hit)
    tab <- d[, .(N = .N, k = sum(hit)), by = c(unit = input$lvl)][N >= input$minN & k > 0]
    tab[, `:=`(share = round(k / N, 3), LQ = round((k / N) / p0, 2),
               p = pbinom(k - 1, N, p0, lower.tail = FALSE))]
    tab[, p_adj := signif(p.adjust(p, "BH"), 3)][, p := NULL]
    datatable(tab[order(p_adj, -LQ)], rownames = FALSE)
  })

  output$disc <- renderDT({
    d <- places()[!is.na(area)]
    w <- sub(".*[ -]", "", d$key); k <- input$k
    d <- d[nchar(w) > k][, end := substring(w[nchar(w) > k], nchar(w[nchar(w) > k]) - k + 1)]
    tab <- d[, .(n = .N, n_areas = uniqueN(area),
                 top_area = names(which.max(table(area))),
                 top_share = round(max(table(area)) / .N, 2)), by = end][n >= input$minCount]
    datatable(tab[order(-n)], rownames = FALSE)
  })
}

shinyApp(ui, server)
