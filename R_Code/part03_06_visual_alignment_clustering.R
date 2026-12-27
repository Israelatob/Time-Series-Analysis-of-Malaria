# ==============================================================================
# FIGURES 6 AND 7
# Visual Alignment of Hierarchical Clustering
#
# Figure 6: Malaria Incidence vs Temperature
# Figure 7: Malaria Death Rate vs Rainfall
#
# Outputs:
#   Plots/Figure6_Visual_Alignment_INC_TEMP.pdf
#   Plots/Figure7_Visual_Alignment_MOR_RAIN.pdf
# ==============================================================================

# --- PRE-FLIGHT ---
while (!is.null(dev.list())) dev.off()
graphics.off()
rm(list = ls(all = TRUE))

# ==============================================================================
# 1. LOAD LIBRARIES
# ==============================================================================

suppressPackageStartupMessages({
  library(dendextend)
  library(dplyr)
  library(countrycode)
})

# ==============================================================================
# 2. SETTINGS & PATH DECLARATIONS
# ==============================================================================

# Set working directory to project R_Code directory
base_dir <- "C:/Users/17034/Downloads/GSU PhD/Prof. Kirpich/Datasets/GitHub Files/Time-Series-Analysis-of-Malaria/R_Code"
if (dir.exists(base_dir)) setwd(base_dir)

# Define clean relative paths from R_Code
dir_data  <- file.path("..", "R_Data")
dir_plots <- file.path("..", "Plots")

# Automatically create output Plots directory if it does not exist
if (!dir.exists(dir_plots)) {
  dir.create(dir_plots, recursive = TRUE)
}

hclust_method <- "average"

aux_files <- list(
  RAIN = "rain_summary.RData",
  AGE  = "age_summary.RData",
  DEN  = "den_summary.RData",
  PHY  = "phy_summary.RData",
  GDP  = "gdp_summary.RData",
  TEMP = "temp_summary.RData",
  ELEV = "elev_summary.RData",
  LAT  = "lat_summary.RData"
)

# ==============================================================================
# 3. HELPER FUNCTIONS
# ==============================================================================

load_obj <- function(path) {
  if (!file.exists(path)) return(NULL)
  env <- new.env()
  load(path, envir = env)
  if (length(ls(env)) == 0) return(NULL)
  get(ls(env)[1], envir = env)
}

clean_country <- function(x) {
  x <- trimws(as.character(x))
  standard_names <- suppressWarnings(
    countrycode(
      x,
      origin = "country.name",
      destination = "country.name"
    )
  )
  standard_names[is.na(standard_names)] <- x[is.na(standard_names)]
  standard_names
}

build_hclust <- function(input_obj) {
  # Option A: Input is already a distance matrix or square matrix
  if (is.matrix(input_obj) && nrow(input_obj) == ncol(input_obj)) {
    hc <- hclust(as.dist(input_obj), method = hclust_method)
    hc$labels <- clean_country(rownames(input_obj))
    return(hc)
  }
  
  # Option B: Input is a data frame (e.g., malaria incidence or raw summary)
  df <- as.data.frame(input_obj)
  char_cols <- which(sapply(df, function(x) is.character(x) | is.factor(x)))
  if (length(char_cols) == 0) return(NULL)
  
  country_col <- char_cols[1]
  countries   <- clean_country(df[, country_col])
  
  df$CleanedCountryTmp <- countries
  df <- df[!duplicated(df$CleanedCountryTmp), ]
  rownames(df) <- df$CleanedCountryTmp
  df$CleanedCountryTmp <- NULL
  
  nums <- df[, sapply(df, is.numeric), drop = FALSE]
  if (nrow(nums) < 3) return(NULL)
  
  scaled_nums <- scale(nums)
  
  hc <- hclust(dist(scaled_nums), method = hclust_method)
  hc$labels <- rownames(scaled_nums)
  hc
}

align_dends <- function(d1, d2) {
  common <- intersect(labels(d1), labels(d2))
  if (length(common) < 3) return(NULL)
  
  d1p <- prune(d1, setdiff(labels(d1), common))
  d2p <- prune(d2, setdiff(labels(d2), common))
  
  list(d1p, d2p)
}
# ==============================================================================
# 4. LOAD MALARIA DATA
# ==============================================================================

cat("Loading malaria and auxiliary datasets...\n")

all_objs <- list()

malaria_file <- file.path(dir_data, "Malaria_data_all.RData")

if (file.exists(malaria_file)) {
  mal <- load_obj(malaria_file)
  
  if ("country" %in% names(mal)) {
    if ("incidence_rate" %in% names(mal)) {
      all_objs$INC <- build_hclust(mal[, c("country", "incidence_rate")])
    }
    if ("death_rate" %in% names(mal)) {
      all_objs$MOR <- build_hclust(mal[, c("country", "death_rate")])
    }
  }
}

# ==============================================================================
# 5. LOAD AUXILIARY DISTANCE MATRICES
# ==============================================================================

aux_matrix_path <- file.path(dir_data, "auxiliary_distance_matrices.RData")

if (file.exists(aux_matrix_path)) {
  aux_mats <- load_obj(aux_matrix_path)
  
  for (nm in names(aux_mats)) {
    clust_res <- build_hclust(aux_mats[[nm]])
    if (!is.null(clust_res)) {
      all_objs[[nm]] <- clust_res
    }
  }
} else {
  warning("Precomputed distance matrix file not found at: ", aux_matrix_path)
}
# ==============================================================================
# 6. CONVERT TO DENDROGRAMS
# ==============================================================================

dends <- lapply(
  all_objs,
  function(hc) {
    hc$height <- (hc$height / max(hc$height)) * 1000
    as.dendrogram(hc)
  }
)

cat(
  "Successfully loaded clusters:",
  paste(names(dends), collapse = ", "),
  "\n"
)

# ==============================================================================
# 7. PUBLICATION LABELS
# ==============================================================================

pretty_names <- c(
  INC  = "Average CCD Malaria Incidence Rate",
  MOR  = "Average CCD Malaria Death Rate",
  RAIN = "Median Annual Rainfall",
  AGE  = "Median Population Age",
  DEN  = "Median Population Density",
  PHY  = "Median Physicians per 1000 People",
  GDP  = "Median GDP per Capita",
  TEMP = "Median Annual Surface Temperature",
  ELEV = "Mean Elevation",
  LAT  = "Mean Latitude"
)

# ==============================================================================
# 8. TANGLEGRAM FUNCTION
# ==============================================================================

save_tanglegram <- function(
    left_var,
    right_var,
    fig_num,
    outfile_name
) {
  if (!(left_var %in% names(dends))) {
    warning("Missing dendrogram: ", left_var)
    return(NULL)
  }
  
  if (!(right_var %in% names(dends))) {
    warning("Missing dendrogram: ", right_var)
    return(NULL)
  }
  
  aligned <- align_dends(dends[[left_var]], dends[[right_var]])
  
  if (is.null(aligned)) {
    warning("Insufficient common countries for ", left_var, " vs ", right_var)
    return(NULL)
  }
  
  cat("Saving Figure ", fig_num, ": ", left_var, " vs ", right_var, "\n")
  
  # --------------------------------------------------------------------------
  # COLOR AND FORMAT DENDROGRAMS
  # --------------------------------------------------------------------------
  d1 <- color_branches(aligned[[1]], k = 5)
  d2 <- color_branches(aligned[[2]], k = 5)
  
  d1 <- color_labels(d1, k = 5)
  d2 <- color_labels(d2, k = 5)
  
  d1 <- set(d1, "branches_lty", 1)
  d2 <- set(d2, "branches_lty", 1)
  
  dl <- dendlist(d1, d2)
  
  # --------------------------------------------------------------------------
  # CALCULATE COPHENETIC CORRELATION
  # --------------------------------------------------------------------------
  temp_dl <- dendlist(aligned[[1]], aligned[[2]]) %>%
    untangle(method = "step2side")
  
  cophenetic_value <- cor_cophenetic(temp_dl[[1]], temp_dl[[2]])
  
  # --------------------------------------------------------------------------
  # OUTPUT PDF
  # --------------------------------------------------------------------------
  outfile <- file.path(dir_plots, outfile_name)
  
  pdf(
    outfile,
    width  = 16,
    height = 10
  )
  
  par(
    font = 2,
    mar  = c(3, 3, 6, 3)
  )
  
  tanglegram(
    dl,
    lab.cex                     = 1.2,
    lwd                         = 2.2,
    edge.lwd                    = 2.2,
    margin_inner                = 14,
    common_subtrees_color_lines = TRUE,
    highlight_distinct_edges    = TRUE,
    sort                        = TRUE,
    main_left                   = pretty_names[left_var],
    main_right                  = pretty_names[right_var],
    sub                         = paste0("Cophenetic Correlation = ", round(cophenetic_value, 3))
  )
  
  dev.off()
  
  cat("Saved:", normalizePath(outfile, mustWork = FALSE), "\n")
}

# ==============================================================================
# 9. FIGURE 6: MALARIA INCIDENCE VS TEMPERATURE
# ==============================================================================

save_tanglegram(
  left_var     = "INC",
  right_var    = "PHY",
  fig_num      = 6,
  outfile_name = "Figure6_Visual_Alignment_INC_PHY.pdf"
)

# ==============================================================================
# 10. FIGURE 7: MALARIA DEATH RATE VS RAINFALL
# ==============================================================================

save_tanglegram(
  left_var     = "MOR",
  right_var    = "RAIN",
  fig_num      = 7,
  outfile_name = "Figure7_Visual_Alignment_MOR_RAIN.pdf"
)

# ==============================================================================
# COMPLETED
# ==============================================================================

cat("\n======================================================================\n")
cat("SUCCESS: Figures 6 and 7 saved to Plots directory.\n")
cat("======================================================================\n")