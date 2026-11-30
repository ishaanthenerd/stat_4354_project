# ------------------------------------------------------------------------------
# initialization

library(data.table)
library(ggplot2)
setwd("C:/Users/ishaa/OneDrive/Desktop/STAT 4354")
plot_dir <- file.path(getwd(), "final_project_plots")
param_names <- c(
  paste0("beta_1", c("0", "1", "2", "3", "4")),
  paste0("beta_2", c("0", "1", "2", "3", "4"))
)
output_files <- c(
  normal  = "final_params_v2_normal.csv",
  setNames(paste0("final_params_v2_rank_", 16:19, ".csv"),
           paste0("rank_", 16:19))
)
ranks = c("normal", "rank_16", "rank_17", "rank_18", "rank_19")

# ------------------------------------------------------------------------------

# ------------------------------------------------------------------------------
# generate estimates

# start of AI code
param_names <- c(
  paste0("beta_1", c("0", "1", "2", "3", "4")),
  paste0("beta_2", c("0", "1", "2", "3", "4"))
)

summarize_file <- function(path) {
  if (!file.exists(path)) {
    warning("Missing output file: ", path)
    return(NULL)
  }
  df <- read.csv(path)          # header row at top, no row-name column
  if (ncol(df) != length(param_names)) {
    warning(path, " has ", ncol(df), " columns, expected ",
            length(param_names))
    return(NULL)
  }
  colnames(df) <- param_names   # replace V1..V10
  
  data.frame(
    param  = param_names,
    n      = colSums(!is.na(df)),
    mean   = sapply(df, mean,   na.rm = TRUE),
    median = sapply(df, median, na.rm = TRUE),
    lo95   = sapply(df, quantile, probs = 0.025, 
                    na.rm = TRUE, names = FALSE),
    hi95   = sapply(df, quantile, probs = 0.975, 
                    na.rm = TRUE, names = FALSE),
    row.names = NULL
  )
}

for (nm in names(output_files)) {
  cat("\n====", nm, "====\n")
  res <- summarize_file(output_files[[nm]])
  if (!is.null(res)) {
    print(res, digits = 4)
    write.csv(res, paste0("summary_", nm, ".csv"), row.names = FALSE)
  }
  else {
    cat("ERROR occured: ", nm, sep = "")
  }
  cat("\n")
}
# end of AI code

# ------------------------------------------------------------------------------

# ------------------------------------------------------------------------------
# create line graphs for per-decision win rates for X = (0, 1, 16, 0)

# start of AI code
# ---- load cached rows (all games processed so far) ----
cache_dir <- file.path("C:/Users/ishaa/Downloads/archive", "processed_games")
cal_data  <- rbindlist(lapply(
  list.files(cache_dir, pattern = "\\.rds$", full.names = TRUE), readRDS))
cat("Calibration rows:", nrow(cal_data), "\n")

defaults <- c(X1 = 0, X2 = 1, X3 = 16, X4 = 0)
rank_ids <- 16:19
line_rows <- list()

for (r in rank_ids) {
  path <- output_files[[paste0("rank_", r)]]
  if (!file.exists(path)) { warning("Missing: ", path); next }
  
  df <- read.csv(path, header = TRUE)
  stopifnot(ncol(df) == length(param_names))
  colnames(df) <- param_names
  
  # --- calibrate the existing Y2 model for this rank ---
  allowed <- if (r >= 19) c(19, 20) else r
  d <- cal_data[dan %in% allowed]
  if (nrow(d) == 0) { warning("No calibration rows for rank ", r); next }
  
  b_hat <- colMeans(df[, paste0("beta_2", 0:4)], na.rm = TRUE)  # point-estimate model
  Xd    <- as.matrix(d[, .(X1, X2, X3, X4)])
  d$eta <- drop(b_hat[1] + Xd %*% b_hat[2:5])
  
  cal   <- glm(Y2 ~ eta, family = binomial, data = d)
  a_cal <- coef(cal)[1]
  b_cal <- coef(cal)[2]
  
  cat("rank", r, ": observed win rate =", round(mean(d$Y2), 4),
      "| mean calibrated prediction =", round(mean(fitted(cal)), 4), "\n")
  
  # --- apply to each bootstrap run at the chosen covariates ---
  eta_runs <- df$beta_20 + as.matrix(df[, paste0("beta_2", 1:4)]) %*% defaults
  v <- plogis(a_cal + b_cal * drop(eta_runs))
  
  line_rows[[length(line_rows) + 1]] <- data.frame(
    rank = r,
    mean = mean(v, na.rm = TRUE),
    lo95 = quantile(v, 0.025, na.rm = TRUE, names = FALSE),
    hi95 = quantile(v, 0.975, na.rm = TRUE, names = FALSE)
  )
}

line_df <- do.call(rbind, line_rows)

p_line <- ggplot(line_df, aes(x = rank, y = mean)) +
  geom_ribbon(aes(ymin = lo95, ymax = hi95), fill = "#49BDE6", alpha = 0.2) +
  geom_line(color = "#49BDE6", linewidth = 1) +
  geom_point(color = "#174A63", size = 2.5) +
  scale_x_continuous(breaks = rank_ids) +
  labs(title = "Predicted Win Rate by Rank",
       subtitle = "1-shanten, 16 tiles of acceptance, no calls, no dora",
       x = "Rank", y = "Predicted win rate (mean, 95% percentile band)") +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", color = "#174A63", hjust = 0.5),
    plot.subtitle = element_text(color = "#174A63", hjust = 0.5),
    axis.title = element_text(color = "#174A63"),
    panel.grid.minor = element_blank()
  )

ggsave(file.path(plot_dir, "win_rate_by_rank_lineplot.png"),
       plot = p_line, width = 8, height = 6, dpi = 300)
# end of AI code

# ------------------------------------------------------------------------------

# ------------------------------------------------------------------------------
# create histograms for each variable

# start of AI code
# create inside the working directory (no error if it already exists)
dir.create(plot_dir, showWarnings = FALSE)

for (group in names(output_files)) {
  path <- output_files[[group]]
  if (!file.exists(path)) { warning("Missing: ", path); next }
  
  df <- read.csv(path, header = TRUE)
  stopifnot(ncol(df) == length(param_names))
  colnames(df) <- param_names
  
  for (col_name in param_names) {
    p <- ggplot(df, aes(x = .data[[col_name]])) +
      geom_histogram(bins = 30, fill = "#49BDE6",
                     color = "#174A63", linewidth = 0.4) +
      geom_vline(xintercept = median(df[[col_name]], na.rm = TRUE),
                 linetype = "dashed", color = "#174A63") +
      labs(title = paste("Distribution of", col_name, "(", group, ")"),
           x = col_name, y = "Frequency") +
      theme_minimal(base_size = 13) +
      theme(
        plot.title = element_text(face = "bold", color = "#174A63", 
                                  hjust = 0.5),
        axis.title = element_text(color = "#174A63"),
        panel.grid.minor = element_blank(),
        panel.grid.major.x = element_blank()
      )
    
    # save into ./plots
    ggsave(
      filename = file.path(
        plot_dir, paste0(group, "_", col_name, "_histogram.png")),
           plot = p, width = 8, height = 6, dpi = 300)
  }
}
# end of AI code

# ------------------------------------------------------------------------------

# ------------------------------------------------------------------------------
# AI ACKNOWLEDGEMENT

# The author of this document is Ishaan Gupta. 
# Artificial intelligence was used in the creation of this script to
# generate syntax as indicated in comments above/below the relevant code.
# ------------------------------------------------------------------------------