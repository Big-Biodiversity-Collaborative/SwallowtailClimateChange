# Prepare images for workflow figure (Figure 1)
# Jeff Oliver
# jcoliver@arizona.edu
# 2026-11-25

require(dplyr)
require(terra)
require(ggplot2)
require(tidyterra)
require(stringr)

# Will make pngs for the larger Figure 1 workflow file
# 1. Five pngs of contemporary suitability values (one png for each model)
# 2. One png of ensemble contemporary suitability values
# 3. One png of binary suitable/unsuitable raster
# 4. (Four) pngs of binary suitable/unsuitable host rasters (one png for each 
#    host)
# 5. One png of overlap raster

# Base of output filenames
output_basename <- "output/manuscript/Fig-1-img/"

# Load insect-host information and gbif data summaries
ih <- read.csv("data/insect-host.csv")
gbif <- read.csv("data/gbif-pa-summary.csv")

# Decide which species of Papilio to use
workflow_spp <- "Papilio rumiko"
nice_name <- tolower(gsub(pattern = " ", replacement = "_", x = workflow_spp))

# Pull out hosts for this Papilio
workflow_hosts <- ih %>% 
  filter(insect == workflow_spp) %>%
  left_join(select(gbif, c(species, pa_csv)), 
            by = c("host_accepted" = "species")) %>%
  filter(pa_csv == "yes") %>%
  select(host_accepted) %>%
  distinct()

# Grab spatial files with political boundaries
gadm0 <- vect("data/political-boundaries/countries.shp")
countries3 <- filter(gadm0, gadm0$adm0_a3 %in% c("USA", "CAN", "MEX"))
gadm1 <- vect("data/political-boundaries/states.shp")  

#' Make a plot with suitabilities (scale of zero to one)
#' 
#' @param suitability_raster SpatRaster object with suitability values
#' @param countries SpatVector with country boundaries; should be restricted to 
#' Canada, Mexico, and US
#' @param states SpatVector with state boundaries
#' @param legend_pos legend position; defaults to "none"
#' @param xlim, ylim limits for x- and y-axes; if provided, each should be 
#' numeric vector of length two (min, max)
#' 
#' @return a ggplot object of suitability values with terrain colors
suitability_plot <- function(suitability_raster, countries = gadm0,
                             states = gadm1, legend_pos = "none",
                             xlim, ylim) {
  sdm_plot <- ggplot() +
    geom_spatvector(data = countries, color = NA, fill = "white") +
    geom_spatraster(data = suitability_raster, maxcell = Inf) +
    scale_fill_gradientn(colors = terrain.colors(10), trans = "reverse",
                         na.value = "transparent", 
                         guide = guide_colorbar(reverse = TRUE)) +
    geom_spatvector(data = states, color = "gray65", fill = NA) +
    geom_spatvector(data = countries, color = "black", fill = NA) +
    coord_sf(datum = sf::st_crs("EPSG:4326"), xlim = xlim, ylim = ylim) +
    theme_bw() +
    theme(axis.title = element_blank(),
          panel.grid.major = element_blank(),
          axis.text = element_blank(),
          axis.ticks = element_blank(),
          legend.position = legend_pos)
  
  # Finish off plot, depending on whether or not we need a legend
  if (legend_pos != "none") {
    sdm_plot <- sdm_plot +
      theme(legend.title = element_blank(),
            legend.key.width = unit(0.5, "cm"),
            legend.key.height = unit(1.25, "cm"),
            legend.text = element_text(size = 8))
  }
  return(sdm_plot)
}

# Start by reading in the ensemble suitability raster, to determine map limits
suitability_file <- paste0("output/suitabilities/", nice_name,
                           "-current.rds")
insect_suitability <- readRDS(file = suitability_file)

# Get x and y axis limits based on the ensemble suitability raster
xlim <- c(ext(insect_suitability)[1], ext(insect_suitability)[2])
ylim <- c(ext(insect_suitability)[3], ext(insect_suitability)[4])

# 1. Five pngs of contemporary suitability values (one png for each model)
# Create individual suitability maps (0-1) for species of interest
# Suitability rasters for each SDM
sdms <- c("brt", "gam", "lasso", "maxent", "rf")
sdm_names <- paste0("output/suitabilities/", nice_name, "-",
                    sdms, "-current.rds")

for (i in 1:length(sdms)) {
  suitc <- readRDS(sdm_names[i])
  suitc <- mask(suitc, countries3)
  suit_plot <- suitability_plot(suitability_raster = suitc,
                                xlim = xlim, ylim = ylim)
  
  sdm_suitc_out <- paste0(output_basename, nice_name, "-", 
                          sdms[i], "-suitability.png")
  ggsave(filename = sdm_suitc_out,
           plot = suit_plot,
           width = 5,
           height = 4,
           units = "in")
  
  # If this is the first one, go ahead and save a version with a legend
  if (i == 1) {
    legend_plot <- suitability_plot(suitability_raster = suitc,
                                    legend_pos = "right",
                                    xlim = xlim, ylim = ylim)
    sdm_suitcl_name <- paste0(output_basename, nice_name, 
                              "-sdm-suitability-legend.png")
    ggsave(filename = sdm_suitcl_name,
           plot = legend_plot,
           width = 5,
           height = 5,
           units = "in")
  }
}

# 2. One png of ensemble contemporary suitability values
insect_suitability <- mask(insect_suitability, countries3)
suitability_plot <- suitability_plot(suitability_raster = insect_suitability,
                                     legend_pos = "right", xlim = xlim, 
                                     ylim = ylim)
ensemble_plot_name <- paste0(output_basename, nice_name, 
                          "-sdm-ensemble-suitability.png")
ggsave(filename = ensemble_plot_name,
       plot = suitability_plot,
       width = 5,
       height = 5,
       units = "in")
