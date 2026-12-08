pkgs <- c("shiny", "leaflet", "data.table", "sf", "MASS", "terra", "DT",
          "rnaturalearth", "rnaturalearthdata")
install.packages(setdiff(pkgs, rownames(installed.packages())))
