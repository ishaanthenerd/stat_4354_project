# ------------------------------------------------------------------------------
# workflow for running files

# install.packages("this.path")
library(this.path)

wd = "C:/Users/ishaa/OneDrive/Desktop/STAT 4354/"
setwd(wd)
simul_script = paste(wd, "gupta_ishaan_bootstrap_simulator.R", sep = "")
plot_script = paste(wd, "gupta_ishaan_bootstrap_plot.R", sep = "")
FINAL_SEED = 100

for (seed in seq(1, FINAL_SEED)) {
  cat("-----\n")
  cat("STARTING SEED = ", seed, "\n", sep = "")
  
  # start of AI code
  source(simul_script, local = TRUE) |> this.path::withArgs(seed)
  # end of AI code
  
  cat("ENDING SEED = ", seed, "\n", sep = "")
}
cat("-----\n")
source(plot_script, local = TRUE)

# ------------------------------------------------------------------------------

# ------------------------------------------------------------------------------
# AI ACKNOWLEDGEMENT

# The author of this document is Ishaan Gupta. 
# Artificial intelligence was used in the creation of this script to
# generate syntax as indicated in comments above/below the relevant code.
# ------------------------------------------------------------------------------