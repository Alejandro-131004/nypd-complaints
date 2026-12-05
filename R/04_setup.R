# Every script that starts with `source("R/00_setup.R")` runs this code

# It's centralized so each member of the group uses the same colors, sizes
# and clean data for their plots, ensuring the sugiyama sequence stays consistent

library(dplyr)
library(ggplot2)

# Enable this to run our cleanup rationale
# We disable it to avoid constantly redoing what is already saved

# --------- Dataset Cleanup ---------- #

REBUILD_CLEAN <- FALSE

# rationale:
#  - data/nypd_2020_2026.rds is not modified
#  - "(null)" -> NA 
#  - Age groups other than <18, 18-24, 25-44, 45-64, 65+, UNKNOWN -> NA
#  - No rows removed (3 386 974)
#  - data/nypd_clean.rds is written only when:
#    - it is missing or REBUILD_CLEAN is TRUE
#    - and if raw file has the right row size

n_expected <- 3386974
valid_ages <- c("<18", "18-24", "25-44", "45-64", "65+", "UNKNOWN")

# Claude helped setup these conditionals 

if (!file.exists("data/nypd_clean.rds") | REBUILD_CLEAN) {

  nypd <- readRDS("data/nypd_2020_2026.rds")
  nypd <- as.data.frame(nypd)

  if (nrow(nypd) != n_expected) {
    stop("The raw file has ", nrow(nypd), " rows, expected ", n_expected, ". Nothing was saved.")
  }

  # "(null)" -> NA
  nypd <- nypd |> mutate(across(where(is.character), ~na_if(.x, "(null)")))

  # Invalid age groups -> NA
  nypd <- nypd |> mutate(
    vic_age_group  = if_else(vic_age_group %in% valid_ages |
                               is.na(vic_age_group), vic_age_group, NA_character_),
    susp_age_group = if_else(susp_age_group %in% valid_ages |
                               is.na(susp_age_group), susp_age_group, NA_character_)
  )

  saveRDS(nypd, "data/nypd_clean.rds")
  cat("Rebuilt data/nypd_clean.rds\n")

} else {

  nypd <- readRDS("data/nypd_clean.rds")
  nypd <- as.data.frame(nypd)
  cat("Loaded data/nypd_clean.rds\n")
}

# Checks: stop if the clean file does not follow the rules above
null_left <- sapply(nypd[sapply(nypd, is.character)], function(x) sum(x == "(null)", na.rm = TRUE))

if (nrow(nypd) != n_expected)                          stop("nypd_clean.rds does not have ", n_expected, " rows. Set REBUILD_CLEAN <- TRUE.")
if (sum(null_left) > 0)                                stop("nypd_clean.rds still has \"(null)\" text. Set REBUILD_CLEAN <- TRUE.")
if (!all(nypd$vic_age_group  %in% c(valid_ages, NA)))  stop("nypd_clean.rds has invalid victim ages. Set REBUILD_CLEAN <- TRUE.")
if (!all(nypd$susp_age_group %in% c(valid_ages, NA)))  stop("nypd_clean.rds has invalid suspect ages. Set REBUILD_CLEAN <- TRUE.")

cat("nypd:", format(nrow(nypd), big.mark = ","), "rows,", ncol(nypd), "columns. Checks passed.\n")


# --------- Color Setup ---------- #

# Here, we decided to choose colors that respect the classes' rulesets:
# robust to color blindness, print in grayscale and color-cultural meanings

# First, we define specific colors for specific concepts to avoid confusion:
# Orange is spike hours (7h and 15h)
# Navy is the comparison without the spikes (class-less calendar days)
# Grey is the context, so everything that isn't transit, totals, etc


# Boroughs, severity and offences go on axes and heatmaps use grey

# We use this pallette because lightness is far apart and thus works
# in greyscale print. We also avoid red and green for cultural meaning or color blindness.

ORANGE      <- "#E8792F"   # the spike (lines, points, bars)
ORANGE_TEXT <- "#A8501A"   # text in the spike colour (plain orange is too light for text)
NAVY        <- "#1B2A4A"   # comparison without the spike
CONTEXT     <- "#CCCCCC"   # context. Never grey60 next to orange: same grey in print

SEQ_LOW     <- "#F2F2F2"   # heatmaps: fewest
SEQ_HIGH    <- "#262626"   # heatmaps: most
SPIKE_BAND  <- "#EDEDED"   # band behind the spike hours on an hour axis
REF_LINE    <- "#4D4D4D"   # reference lines and thresholds, always dashed
TEXT        <- "#1A1A1A"   # titles
TEXT_2      <- "#595959"   # subtitles and captions



pal_spike   <- c("Spike hours" = ORANGE, "Other hours" = NAVY)
pal_classes <- c("Classes"     = ORANGE, "No classes"  = NAVY)

# Consistent heatmap gradient

scale_fill_count <- scale_fill_gradient(low = SEQ_LOW, high = SEQ_HIGH,
                                        na.value = "white", labels = scales::comma)
