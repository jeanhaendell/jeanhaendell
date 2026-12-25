# Public administration as a share of municipal value added
# Ceará and Pernambuco, Brazil, 2021
#
# Draws the map shown in the profile README, in a light and a dark version,
# and prints the figures quoted there.
#
# Data   IBGE, Produto Interno Bruto dos Municípios: SIDRA table 5938, variable 528,
#        2021 values as revised on 19 December 2025
#        IBGE, Malha Municipal 2021 (municipal boundaries)
# Output map-light.svg, map-dark.svg, municipal_shares_2021.csv
# Needs  an internet connection and the packages below. Tested with R 4.4.1,
#        sf 1.0-19, ggplot2 4.0.1 (3.5.0 or later), jsonlite 2.0.0, svglite 2.2.1
# Run    Rscript map.R     (from this folder)

library(sf)
library(ggplot2)
library(jsonlite)
library(svglite)

year   <- 2021            # latest year with municipal value added by sector
states <- c("23", "26")   # Ceará, Pernambuco

# Data --------------------------------------------------------------------

api <- "https://servicodados.ibge.gov.br/api/v3"

# Every municipality in Brazil, to compare the two states with the country.
shares_url <- URLencode(sprintf(
  "%s/agregados/5938/periodos/%d/variaveis/528?localidades=N6[all]", api, year
))
series <- fromJSON(shares_url)$resultados[[1]]$series[[1]]

brazil <- data.frame(
  code  = series$localidade$id,
  name  = series$localidade$nome,
  share = as.numeric(series$serie[[as.character(year)]])
)
shares <- brazil[substr(brazil$code, 1, 2) %in% states, ]
stopifnot(nrow(shares) == 369, !anyNA(brazil$share))
write.csv(shares, sprintf("municipal_shares_%d.csv", year),
          row.names = FALSE, fileEncoding = "UTF-8")

boundaries_url <- paste0(
  api, "/malhas/estados/", states,
  "?formato=application/vnd.geo%2Bjson&intrarregiao=municipio&qualidade=minima",
  "&periodo=", year
)
boundaries <- do.call(rbind, lapply(boundaries_url, st_read, quiet = TRUE))

municipalities <- merge(boundaries, shares, by.x = "codarea", by.y = "code")
stopifnot(nrow(municipalities) == nrow(shares))

# Fernando de Noronha (2605459), an oceanic archipelago, is left off the map.
municipalities <- municipalities[municipalities$codarea != "2605459", ]
municipalities <- st_transform(municipalities, 5880)

# One outline per state, so the coast and the border between them stay visible.
state_outlines <- aggregate(
  municipalities["share"], list(state = substr(municipalities$codarea, 1, 2)), mean
)

breaks <- c(0, 20, 30, 40, 50, 100)
labels <- c("under 20%", "20 to 30", "30 to 40", "40 to 50", "50% or more")
municipalities$class <- cut(municipalities$share, breaks, labels, right = FALSE)

capitals <- st_transform(st_as_sf(
  data.frame(
    city = c("Fortaleza", "Recife"),
    lon  = c(-38.527, -34.877),
    lat  = c(-3.732, -8.048)
  ),
  coords = c("lon", "lat"), crs = 4674
), 5880)

# Figures quoted in the README.
cat(sprintf(
  "Median municipality: %.1f%% in Ceará and Pernambuco, %.1f%% in Brazil.\n",
  median(shares$share), median(brazil$share)
))
cat(sprintf(
  "At or above 50%%: %d of %d municipalities. Fortaleza %.1f%%, Recife %.1f%%.\n",
  sum(shares$share >= 50), nrow(shares),
  shares$share[shares$code == "2304400"], shares$share[shares$code == "2611606"]
))

# Map ---------------------------------------------------------------------

themes <- list(
  light = list(
    fill = c("#e3eaf1", "#b7c9da", "#7d9dbb", "#44698f", "#1b3a5c"),
    surface = "#ffffff", ink = "#1f2328", muted = "#59636e"
  ),
  dark = list(
    fill = c("#1c2936", "#2c4560", "#46698f", "#7ba0c4", "#c3d8ea"),
    surface = "#0d1117", ink = "#f0f6fc", muted = "#9198a1"
  )
)

font_stack <- "-apple-system, Segoe UI, Noto Sans, Helvetica, Arial, sans-serif"

draw_map <- function(theme_name) {
  colours <- themes[[theme_name]]
  xy <- st_coordinates(capitals)

  p <- ggplot(municipalities) +
    geom_sf(aes(fill = class), colour = colours$surface, linewidth = 0.22) +
    geom_sf(data = state_outlines, fill = NA, colour = colours$muted, linewidth = 0.25) +
    geom_sf(data = capitals, shape = 21, size = 2.1, stroke = 0.7,
            fill = colours$surface, colour = colours$ink) +
    annotate("text", x = xy[, 1] + 20000, y = xy[, 2] + c(9000, 0),
             label = capitals$city, hjust = 0, size = 3.87, colour = colours$ink) +
    scale_fill_manual(
      values = setNames(colours$fill, labels), drop = FALSE,
      name = sprintf(paste0(
        "Ceará and Pernambuco:\npublic administration,\n",
        "share of municipal\nvalue added, %d"
      ), year)
    ) +
    guides(fill = guide_legend(
      override.aes = list(colour = colours$muted, linewidth = 0.25)
    )) +
    coord_sf(expand = FALSE, clip = "off") +
    theme_void(base_size = 10) +
    theme(
      legend.position        = "inside",
      legend.position.inside = c(0.86, 0.61),
      legend.title           = element_text(colour = colours$ink, size = 11,
                                            lineheight = 1.1, margin = margin(b = 6)),
      legend.text            = element_text(colour = colours$muted, size = 11),
      legend.key.size        = unit(10, "pt"),
      legend.key.spacing.y   = unit(3, "pt"),
      plot.margin            = margin(4, 40, 16, 2)
    )

  file <- sprintf("map-%s.svg", theme_name)
  svglite(file, width = 4.8, height = 4.6, bg = "transparent",
          fix_text_size = FALSE)
  print(p)
  invisible(dev.off())

  # Use the reader's interface font instead of the one installed on this machine.
  svg <- readLines(file, encoding = "UTF-8", warn = FALSE)
  svg <- gsub("font-family: *\"[^\"]+\"", paste("font-family:", font_stack), svg)
  writeLines(svg, file, useBytes = TRUE)
}

invisible(lapply(names(themes), draw_map))
