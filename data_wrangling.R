## ======================================================================
## Build national/state-level cancer dataset + national/county-level ACS
## ======================================================================
## This file creates:
##   - usdata:  state-level cancer incidence + state median income (2013–2022)
##   - nhdata:  NH county-level cancer incidence + county median income (2013–2022)
##
## Notes:
##   * National census files contain state-level median household income.
##   * NH census files contain county-level median household income.
##   * Income values are inflation-adjusted to 2022 dollars using a provided multiplier.
## ======================================================================

library(tidyverse) 

## ----------------------------------------------------------------------
## read all CSV-like files from a directory and row-bind
## ----------------------------------------------------------------------

# read all files with a reader
read_dir_with <- function(path, reader, pattern = "\\.csv$", ...) {
    stopifnot(dir.exists(path))
    files <- list.files(path, pattern = pattern, full.names = TRUE)
    if (length(files) == 0) stop(glue::glue("No files found in: {path}"))
    purrr::map_dfr(files, ~ reader(.x, ...))
}

# For standard CSVs (UTF-8 or normal)
read_csv_dir <- function(path, ...) {
    read_dir_with(path, readr::read_csv, ...)
}

# For the special UTF-16LE-delimited exports (WONDER sometimes)
read_utf16_dir <- function(path, ...) {
    # read.delim handles encodings and custom separators reliably
    read_dir_with(path, utils::read.delim, fileEncoding = "UTF-16LE", ...)
}

## ----------------------------------------------------------------------
## Read the four folders
## ----------------------------------------------------------------------
# 1) NH cancer (UTF-16LE)
combined_data_nh <- read_utf16_dir(
    "./finalproject/data/downloadedfiles/nhdata/",
    sep = "\t", 
    check.names = FALSE
)

# 2) US cancer (standard CSV)
combined_data_us <- read_csv_dir(
    "./finalproject/data/downloadedfiles/usdata/",
    show_col_types = FALSE
)

# 3) State-level ACS (median household income)
combined_data_census <- read_csv_dir(
    "./finalproject/data/downloadedfiles/census/",
    show_col_types = FALSE
)

# 4) NH county-level ACS (median household income)
combined_data_nh_census <- read_csv_dir(
    "./finalproject/data/downloadedfiles/nhcensus/",
    show_col_types = FALSE
)

## ----------------------------------------------------------------------
## Inflation multiplier to 2022 dollars from CPI
## ----------------------------------------------------------------------
mult <- tibble::tibble(
    Year = 2013:2022,
    multiplier = c(1.2209, 1.2019, 1.2030, 1.1867, 1.1578,
                   1.1343, 1.1169, 1.0898, 1.0748, 1.0000)
)

## ----------------------------------------------------------------------
## Quick checks
## ----------------------------------------------------------------------
# unique(combined_data_nh$Selected.geography)
# unique(combined_data_nh$Indicator)

## ----------------------------------------------------------------------
## Clean New Hampshire cancer data
## Fields (typical):
##   Selected.geography: "County: Hillsborough" etc.
##   Indicator: cancer type text
##   Year, Age.adjusted.rate: numeric
## ----------------------------------------------------------------------
nhcancerdata_raw <- combined_data_nh %>%
    filter(
        !Selected.geography %in% c(
            "County: 2 selected",
            "County: Rest of Hillsborough",
            "City: Manchester"
        )
    )

## ----------------------------------------------------------------------
## Clean US (state-level) cancer data
## ----------------------------------------------------------------------
uscancerdata <- combined_data_us %>%
    filter(!is.na(States.Code)) %>%      # drop aggregates/unknown
    select(Year, Cancer.Sites, States, Age.Adjusted.Rate) %>%
    rename(
        Cancer_Type        = Cancer.Sites,
        State              = States,
        Age_Adjusted_Rate  = Age.Adjusted.Rate
    )

## ----------------------------------------------------------------------
## Tidy state-level ACS median income (wide -> long)
## Input fields typically look like:
##   Year, Label..Grouping., <StateName>..Households..Estimate
## We filter "Median income (dollars)" then pivot longer.
## ----------------------------------------------------------------------
census_state_wide <- combined_data_census %>%
    select(Year, Label..Grouping., ends_with("..Households..Estimate")) %>%
    filter(Label..Grouping. == "Median income (dollars)")

census_state_long <- census_state_wide %>%
    pivot_longer(
        cols = -c(Year, Label..Grouping.),
        names_to  = "State",
        values_to = "median_house_income"
    ) %>%
    filter(State != "Label..Grouping.")

# Clean column name tails and convert dotted names to spaces:
# e.g., "New.Hampshire..Households..Estimate" -> "New Hampshire"
census_state_long <- census_state_long %>%
    mutate(
        State = str_replace(State, "\\.\\.?Households\\.?\\.Estimate$", ""),
        State = str_replace_all(State, "\\.", " ")
    ) %>%
    select(-Label..Grouping.) %>%
    rename(median_income = median_house_income)

## ----------------------------------------------------------------------
## Build final US dataset = cancer + ACS income + inflation multiplier
## ----------------------------------------------------------------------
usdata <- uscancerdata %>%
    filter(!is.na(Year), Year >= 2013) %>%
    left_join(census_state_long, by = c("Year", "State")) %>%
    mutate(
        # Remove commas and convert to numeric
        median_income = as.numeric(gsub(",", "", median_income)),
        
        # Normalize cancer type labels across sources
        Cancer_Type = dplyr::case_when(
            Cancer_Type == "Brain and Other Nervous System"         ~ "Brain Cancer",
            Cancer_Type == "Urinary Bladder, invasive and in situ"  ~ "Bladder Cancer",
            Cancer_Type == "Female Breast"                          ~ "Breast Cancer (Female - Invasive)",
            TRUE                                                    ~ "All Cancer Types"
        )
    ) %>%
    left_join(mult, by = "Year") %>%
    mutate(
        # Create 2022-dollar median household income
        median_house_income = round(median_income * multiplier, 0)
    )

## ======================================================================
## NEW HAMPSHIRE COUNTY DATA
## ----------------------------------------------------------------------
## Tidy NH county-level ACS median income (wide -> long)
## Similar to state flow, but we derive a County field from the column name.
## ----------------------------------------------------------------------
nhcensus_wide <- combined_data_nh_census %>%
    select(Year, Label..Grouping., ends_with("..Households..Estimate")) %>%
    filter(Label..Grouping. == "Median income (dollars)")

nhcensus_long <- nhcensus_wide %>%
    pivot_longer(
        cols = -c(Year, Label..Grouping.),
        names_to  = "State",                   
        values_to = "median_house_income"
    ) %>%
    filter(State != "Label..Grouping.") %>%
    mutate(
        State  = str_replace(State, "\\.\\.?Households\\.?\\.Estimate$", ""),
        State  = str_replace_all(State, "\\.", " "),
        # Derive County as the first token BEFORE " County" artifacts if any.
        # Your original approach split on first space and dropped "New".
        # Keeping your approach for consistency; adjust if you have edge cases.
        County = sapply(strsplit(State, " ", fixed = TRUE), `[`, 1)
    ) %>%
    filter(County != "New") %>%  
    select(-Label..Grouping.) %>%
    rename(median_income = median_house_income)

# Standardize colnames
colnames(nhcensus_long) <- c("Year", "State", "median_income", "County")

## ----------------------------------------------------------------------
## Prepare NH cancer (county) data:
## Parse County from "Selected.geography" (e.g., "County: Hillsborough")
## ----------------------------------------------------------------------
nhcancerdata <- nhcancerdata_raw %>%
    mutate(
        County = sapply(strsplit(Selected.geography, ": ", fixed = TRUE), `[`, 2)
    ) %>%
    select(Indicator, County, Year, Age.adjusted.rate) %>%
    rename(
        Cancer_Type        = Indicator,
        Age_Adjusted_Rate  = Age.adjusted.rate
    )

## ----------------------------------------------------------------------
## Build final NH dataset = cancer + county median income + inflation
## ----------------------------------------------------------------------
nhdata <- nhcancerdata %>%
    filter(!is.na(Year), Year >= 2013) %>%
    left_join(nhcensus_long, by = c("Year", "County")) %>%
    filter(County != "New Hampshire", !is.na(Age_Adjusted_Rate)) %>%
    mutate(
        median_income = as.numeric(gsub(",", "", median_income)),
        Cancer_Type = dplyr::case_when(
            Cancer_Type == "Brain and Other CNS"  ~ "Brain Cancer",
            Cancer_Type == "Bladder"              ~ "Bladder Cancer",
            Cancer_Type == "Breast (Female)"      ~ "Breast Cancer (Female - Invasive)",
            Cancer_Type == "Breast (Female) In Situ" ~ "Breast Cancer (Female - In Situ)",
            TRUE                                  ~ "All Cancer Types"
        )
    ) %>%
    left_join(mult, by = "Year") %>%
    mutate(
        median_house_income = round(median_income * multiplier, 0)
    )

## ----------------------------------------------------------------------
## Optional slice: state-specific subset (e.g., New Hampshire from US data)
## ----------------------------------------------------------------------
nh_median <- usdata %>%
    filter(State == "New Hampshire") %>%
    distinct()