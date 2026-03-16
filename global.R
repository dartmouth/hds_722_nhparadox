library(tidyverse)
library(biscale)
library(cowplot)
library(sf)
library(ggiraph)
library(ggbump)
library(ggrepel)
library(fontawesome)
library(devtools)
library(markdown)



my_sf <- read_sf("data/us_states_hexgrid.geojson") |>
    mutate(google_name = gsub(" \\(United States\\)", "", google_name))

state_abbrev <- my_sf |>
    as.data.frame() |>
    select(google_name, iso3166_2)

# global.R
nh_colors <- c(
    "All Cancer Types"                       = "#1e88e5",  # blue
    "Brain Cancer"         = "#686868",  # gray
    "Bladder Cancer"  = "#ffa000",  # amber
    "Breast Cancer (Female - Invasive)"                          = "#c2185b")  # pink
    

# Your custom palette
# bi_pal_custom <- c(
#     "1-1" = "#f1eef6", "2-1" = "#d7b5d8", "3-1" = "#df65b0",  # low income
#     "1-2" = "#d7b5d8", "2-2" = "#df65b0", "3-2" = "#dd1c77",  # mid income
#     "1-3" = "#df65b0", "2-3" = "#dd1c77", "3-3" = "#980043"   # high income
# )  # keep your existing palette here
# global.R

bi_pal_breast <- c(
    "1-1" = "#fce8f0",  # low income,  low incidence  - lightest pink
    "2-1" = "#f9b8d0",  # mid income,  low incidence
    "3-1" = "#f472a8",  # high income, low incidence
    "1-2" = "#e8a0bc",  # low income,  mid incidence
    "2-2" = "#d4607a",  # mid income,  mid incidence
    "3-2" = "#c2185b",  # high income, mid incidence
    "1-3" = "#a0306a",  # low income,  high incidence
    "2-3" = "#880048",  # mid income,  high incidence
    "3-3" = "#560026"   # high income, high incidence - darkest pink
)

bi_pal_bladder <- c(
    "1-1" = "#fff8e1",  # low income,  low incidence  - lightest amber
    "2-1" = "#ffe0a0",  # mid income,  low incidence
    "3-1" = "#ffc044",  # high income, low incidence
    "1-2" = "#f0a830",  # low income,  mid incidence
    "2-2" = "#e08000",  # mid income,  mid incidence
    "3-2" = "#c85000",  # high income, mid incidence
    "1-3" = "#a03800",  # low income,  high incidence
    "2-3" = "#7a2800",  # mid income,  high incidence
    "3-3" = "#4e1600"   # high income, high incidence - darkest amber
)


bi_pal_all <- c(
    "1-1" = "#f7fbff",  # lightest blue
    "2-1" = "#deebf7",
    "3-1" = "#c6dbef",
    "1-2" = "#9ecae1",
    "2-2" = "#6baed6",
    "3-2" = "#4292c6",
    "1-3" = "#2171b5",
    "2-3" = "#08519c",
    "3-3" = "#08306b"   # darkest blue
)


bi_pal_brain <- c(
    "1-1" = "#f6f4f8",  # lightest lavender-gray
    "2-1" = "#e5e1eb",
    "3-1" = "#d3cedd",
    
    "1-2" = "#beb8c9",
    "2-2" = "#a9a2b5",
    "3-2" = "#938ca1",
    
    "1-3" = "#7a7388",
    "2-3" = "#5f586d",
    "3-3" = "#3f3a4a"   # darkest lavender-charcoal
)

# --- NH sf builder
suppressPackageStartupMessages({
    library(sf)
    library(dplyr)
    library(stringr)
    library(tigris)
})

options(tigris_use_cache = TRUE)
options(tigris_class = "sf")

clean_county <- function(x) {
    x <- stringr::str_remove(x, "\\s+County$")              # strip " County"
    # normalize diacritics (e.g., "Coös" -> "Coos")
    x2 <- suppressWarnings(iconv(x, from = "", to = "ASCII//TRANSLIT"))
    x2[is.na(x2)] <- x[is.na(x2)]
    x <- x2
    x <- stringr::str_replace_all(x, fixed("Coös"), "Coos")
    x <- stringr::str_replace_all(x, fixed("Coos?"), "Coos")  # extra safety
    stringr::str_trim(x)
}

#main method
make_nh_sf_from_tigris <- function(year = 2023) {
    nh_raw <- tigris::counties(state = "NH", cb = TRUE, year = year) %>%
        sf::st_transform(4326) %>%
        sf::st_make_valid()
    
    # Decide which column to use for county names OUTSIDE of mutate
    county_col <- if ("County" %in% names(nh_raw)) {
        "County"
    } else if ("NAME" %in% names(nh_raw)) {
        "NAME"
    } else {
        stop("Could not find a county name column ('County' or 'NAME') in tigris result.")
    }
    
    name_vec <- nh_raw[[county_col]]
    
    nh_sf <- nh_raw %>%
        dplyr::mutate(County = clean_county(name_vec)) %>%
        dplyr::select(County, geometry) %>%
        dplyr::arrange(County)
    
    nh_sf
}

# back up method
# Example usage:
# nh_sf <- make_nh_sf_from_file("data/nh_counties.geojson")
make_nh_sf_from_file <- function(path) {
    stopifnot(file.exists(path))
    nh_raw <- sf::st_read(path, quiet = TRUE) %>%
        sf::st_transform(4326) %>%
        sf::st_make_valid()
    
    county_col <- if ("County" %in% names(nh_raw)) {
        "County"
    } else if ("NAME" %in% names(nh_raw)) {
        "NAME"
    } else {
        stop("Local file must have a 'County' or 'NAME' column.")
    }
    
    name_vec <- nh_raw[[county_col]]
    
    nh_sf <- nh_raw %>%
        dplyr::mutate(County = clean_county(name_vec)) %>%
        dplyr::select(County, geometry) %>%
        dplyr::arrange(County)
    
    nh_sf
}

nh_sf <- make_nh_sf_from_tigris(2023)
# nh_sf <- make_nh_sf_from_file("path/to/your/nh_counties.geojson")

nh_counties <- nh_sf %>% dplyr::select(County, geometry) %>% dplyr::arrange(County)

nh_centroids_sf <- sf::st_point_on_surface(nh_counties) %>%
    dplyr::mutate(
        cx = sf::st_coordinates(geometry)[, 1],
        cy = sf::st_coordinates(geometry)[, 2]
    )

if (exists("nhdata")) {
    data_clean <- nhdata %>% dplyr::mutate(County_clean = clean_county(County))
    map_only  <- dplyr::anti_join(nh_counties %>% sf::st_drop_geometry(),
                                  data_clean %>% dplyr::distinct(County_clean),
                                  by = c("County" = "County_clean"))
    data_only <- dplyr::anti_join(data_clean %>% dplyr::distinct(County_clean),
                                  nh_counties %>% sf::st_drop_geometry(),
                                  by = c("County_clean" = "County"))
    
    cat("\n--- NH County Name Diagnostic ---\n")
    if (nrow(map_only) == 0 && nrow(data_only) == 0) {
        cat("✓ County names align between nh_sf and nhdata.\n")
    } else {
        if (nrow(map_only)) {
            cat("Present in nh_sf but NOT in nhdata:\n"); print(map_only$County)
        }
        if (nrow(data_only)) {
            cat("Present in nhdata but NOT in nh_sf:\n"); print(data_only$County_clean)
        }
    }
    cat("----------------------------------\n\n")
}

# ---- U.S. Median Household Income (adjusted to 2022 $) ----
# Source: compiled table (Year, median income, multiplier, 2022_median_adjusted)

us_income_2022adj <- data.frame(
    Year = 2013:2022,
    median_income_nominal = c(52250, 53657, 55775, 57617, 60336, 61937, 65712, 64994, 69717, 74755),
    multiplier = c(1.2209, 1.2019, 1.2030, 1.1867, 1.1578, 1.1343, 1.1169, 1.0898, 1.0748, 1.0000),
    income_2022 = c(63792.025, 64490.3483, 67097.325, 68374.0939, 69857.0208, 70255.1391,
                    73393.7328, 70830.4612, 74931.8316, 74755.0000)
)

# Convenience: named vector for fast lookup if you like
us_income_lookup_2022 <- setNames(us_income_2022adj$income_2022, us_income_2022adj$Year)
