#===============================================================================
# Script to create a sampling order for the Progeny Plot at the PMRC
#-------------------------------------------------------------------------------

# load dependencies ----
library(tibble)
library(dplyr)
library(readxl)
library(openxlsx)

# Initialize the name for the spreadsheet ----
file_name  <- "C:/Users/Owner/Downloads/PhD/Research/ProgenySapSugar_TM.xlsx"

# Read the Spreadsheet locally
dat <- read_excel(file_name, 
                  sheet = "3-11-26", col_types = c("numeric", 
                                                   "date", "numeric", "numeric", 
                                                   "numeric", "numeric", "skip", "skip"))



# Determine a number of trees that can be measured within a 3-hour block ----
n <- 60

# Set seed for reproducibility ----
seed = 36 # If you don't like "36" talk to Teaghan

# Function to rank using a step function based on the number of previous measurements "m" ----
rank_step_by_m <- function(df, id = id, m = m, n_top = n, seed = seed) {
  if (!is.null(seed)) set.seed(seed)
  
  # Determine which step rule applies ----
  u <- sort(unique(df$m))
  rng <- max(u) - min(u)
  
  # Compute weights according to your rules ----
  if (rng == 0) {
    # All equal m -> equal chance ----
    w <- rep(1, nrow(df))
    rule <- "All m identical: equal weights."
    
  } else if (rng == 1 && length(u) == 2 && all(u == seq(min(u), max(u)))) {
    # Two consecutive levels -> 2:1 (≈66:33)
    low  <- min(u)
    w <- ifelse(df$m == low, 2, 1)
    rule <- "Two consecutive m levels: weights 2:1 (≈66%:33%)."
    
  } else if (rng == 2 && length(u) <= 3 && all(u %in% seq(min(u), max(u)))) {
    # Three consecutive levels -> 3:2:1 (≈75:50:25)
    center <- round(mean(df$m))
    w <- dplyr::case_when(
      df$m <= center - 1 ~ 3,
      df$m == center     ~ 2,
      df$m >= center + 1 ~ 1
    )
    rule <- "Three consecutive m levels: weights 3:2:1 (≈75%:50%:25%)."
    
  }
  
  n_top <- min(n_top, nrow(df))
  
  # ---- Choose top-n by weighted sampling without replacement
  top_ids <- df$id[ sample.int(n = nrow(df), size = n_top, replace = FALSE, prob = w) ]
  
  # ---- Order within top-n (uniform random), and randomize the rest
  top_tbl <- df %>%
    filter(id %in% top_ids) %>%
    arrange(id)
  
  rest_tbl <- df %>%
    filter(!id %in% top_ids) %>%
    slice_sample(prop = 1) %>%
    mutate(rank = n_top + row_number())
  
  out <- bind_rows(top_tbl, rest_tbl)
  
  attr(out, "rule") <- rule
  attr(out, "weights") <- w[match(out$id, df$id)]
  out
}

# Use the dat, that was read in from the spreadsheet to create a new order ----
tmp <- rank_step_by_m(df = dat, id = id, m = m, n_top = n, seed = seed)

sheet_name <- "New"   # choose your desired sheet name
data <- tmp                   # <- your newly generated tibble (replace with your object)

data <- data %>% mutate(date = NA, ssc_1 = NA, ssc_2 = NA, ssc_3 = NA) %>% 
  select (-rank)
  
# 1) Load the workbook
wb <- loadWorkbook(file_name)

# 2) If the sheet name already exists, remove it (or choose a new name)
if (sheet_name %in% sheets(wb)) {
  removeWorksheet(wb, sheet_name)
}

# 3) Add the new sheet and write the tibble
addWorksheet(wb, sheet_name)
writeData(wb, sheet = sheet_name, x = data)

# If you have Date columns, optionally apply a date style:
date_cols <- names(dat)[vapply(dat, inherits, what = "Date", FUN.VALUE = logical(1))]
if (length(date_cols) > 0) {
  date_style <- createStyle(numFmt = "yyyy-mm-dd")
  for (col in match(date_cols, names(dat))) {
    addStyle(wb, sheet = sheet_name, style = date_style,
             rows = 2:(nrow(dat)+1), cols = col, gridExpand = TRUE, stack = TRUE)
  }
}

# 4) Save back to the same file (or a new file if you want a backup)
saveWorkbook(wb = wb, file = "example.xlsx", overwrite = TRUE)

#===============================================================================
