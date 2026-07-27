# Purpose: automatically optimize the main parameter values of the model for
# contrasted situations with the radiative transfer computation.
# Date: 13/05/2022
# Author: R. Vezy

# Install the packages (to do only once) ----------------------------------

# remotes::install_github("SticsRPacks/SticsRPacks")

# Import the packages -----------------------------------------------------

library(SticsRPacks)
library(foreach)
library(doParallel)
library(dplyr)
source("1-code/functions.R")

# First step --------------------------------------------------------------

# Copy all usms from 0-data/usms-optim-beer into 0-data/usms-optimized.
# The usms are first optimized for the Beer-lambert law of extinction because
# simulations with the radiative transfert option may fall back to the Beer
# computation for some days if the difference in height between the crops is low
# i.e. if it is < hauteur_threshold.

# Set-up the optimization process:
df_optim <- read.csv("0-data/calibration.csv", sep = ";")
javastics_path <- normalizePath(
  "/Users/rvezy/Documents/dev/stics/JavaSTICS-v11.0.0-rc2",
  winslash = "/"
)
worspaces_path <- normalizePath(
  "0-data/usms-optim-radiative_v11",
  winslash = "/"
)

unlink(
  list.files(worspaces_path, full.names = TRUE, recursive = TRUE),
  recursive = TRUE
)

# Copy the usms optimized for the Beer-lambert law of extinction into the new folder for the radiative transfer optimization:
dir.create(worspaces_path, recursive = TRUE, showWarnings = FALSE)
# file.copy(
#   from = "0-data/usms-optim-beer_v11",
#   to = worspaces_path
#   # recursive = TRUE,
#   # overwrite = TRUE
# )
system2("cp", c("-R", "0-data/usms-optim-beer_v11", worspaces_path))

# workspace_usms is a list of workspace-name -> usm names for all sole crop USMs
workspace_usms <-
  list(
    "Angers-SC-Barley" = "Angers_SC_Barley_2003_N0",
    "Angers-SC-Pea" = "Angers_SC_Pea_2003_N0",
    "Auzeville-Pea-SC" = "Auzeville_SC_Pea_2005_N0", # substitutive (mixed between rows)
    "Auzeville-Wheat-SC" = "Auzeville_SC_Wheat_2005_N0", # substitutive
    "Auzeville-Pea-2012-SC" = "Auzeville_SC_Pea_2012_N1", # mixed on the row
    "Auzeville-Wheat-2012-SC" = "Auzeville_SC_Wheat_2012_N1", # mixed on the row
    "sojaTardif2012-SC" = "Auzeville_SC_Soybean_Late_2012",
    "tourPrecoce2012-SC" = "Auzeville_SC_Sunflower_Early_2012",
    "Auzeville_wfb-Fababean-SC" = "Auzeville_SC_FabaBean_2006",
    "Auzeville_wfb-Wheat-SC" = "Auzeville_SC_Wheat_2006"
  )

plant_files <- list.files(
  file.path("0-data/usms-optim-radiative_v11", "plant"),
  full.names = TRUE
)

plant_files_beer <- normalizePath(list.files(
  file.path("0-data/usms-optim-beer_v11", names(workspace_usms), "plant"),
  full.names = TRUE
))

workspace_usms_IC <-
  list(
    "Angers-IC-Pea_Barley" = "Angers_IC_Pea_Barley_2003_N0", # replace by N1?
    "Auzeville-IC" = "Auzeville_IC_alt_Wheat_Pea_2005_N0",
    "Auzeville-IC-2012" = "Auzeville_IC_mix_Wheat_Pea_2012_N1",
    "1Tprecoce2Stardif2012" = "Auzeville_IC_1_Sunflower_2_Soybean_2012",
    "Auzeville_wfb-Fababean-Wheat-IC" = "Auzeville_IC_FabaBean_Wheat_2006"
  )

# Activate Radiative transfer, and put the optimized extin value from beer optim:
for (i in 1:length(plant_files)) {
  set_param_xml(
    file = plant_files[i],
    param = "codetransrad",
    values = 2,
    overwrite = TRUE
  )
}

# /!\ Careful, this is very long (2/3 days): /!\
parameters_vars <- extract_parameters(df_optim)
param_values <- optimize_workspace(
  worspaces_path,
  unlist(workspace_usms),
  parameters_vars,
  javastics_path,
  # stics_version = "Stics_IC_v24-05-2022_mac"
)

# Summarizing the optimization results ------------------------------------

workspaces_orig <- normalizePath(
  "0-data/usms_v11",
  winslash = "/"
)
workspaces_opti <- normalizePath(
  worspaces_path,
  winslash = "/"
)
parameters_vars <- extract_parameters(df_optim)

df <- summarize_optimization(workspaces_orig, workspaces_opti, parameters_vars)

write.csv(df, "2-outputs/optimization/optim_results.csv", row.names = FALSE)

# Comparison before and after ---------------------------------------------

# sim_variables = c("lai(n)","QNplante","Qfix","masec(n)","hauteur","CNgrain","mafruit","chargefruit")
sim_variables <- unique(unlist(lapply(parameters_vars, function(x) x$vars)))
sim_variables <- c(sim_variables, "hauteur")

# Remove generated simulation folders
all_dirs <- list.dirs(
  file.path(worspaces_path),
  full.names = TRUE,
  recursive = FALSE
)

# Select simulation directories names after the usm names and parameter optimized name:
grep_pattern <- paste0(
  "(",
  paste(unlist(workspace_usms), collapse = "|"),
  ")"
)
sim_dirs <- all_dirs[grep(grep_pattern, all_dirs)]

unlink(sim_dirs, recursive = TRUE, force = TRUE)

# Run the simulations -----------------------------------------------------

# Comparison before and after ---------------------------------------------

# sim_variables = c("lai(n)","QNplante","Qfix","masec(n)","hauteur","CNgrain","mafruit","chargefruit")
sim_variables <- unique(unlist(lapply(parameters_vars, function(x) x$vars)))
sim_variables <- c(sim_variables, "hauteur", "largeur")

# Run the simulations -----------------------------------------------------

gen_varmod(
  worspaces_path,
  sim_variables
)
worspaces_path_orig <- normalizePath("0-data/usms_v11", winslash = "/")

gen_varmod(
  worspaces_path_orig,
  sim_variables
)

# plotting_var <- sim_variables
plotting_var <- c("lai_n", "Qfix", "QNplante", "masec_n", "hauteur")

gen_usms_xml2txt(
  javastics = javastics_path,
  workspace = worspaces_path_orig,
  usm = unlist(workspace_usms_IC),
  verbose = TRUE,
  java_converter = TRUE # Because I'm waiting for the new version of SticsRFiles to be released (compatible with Stics v11)
)

model_options_orig <- stics_wrapper_options(
  javastics = javastics_path,
  workspace = worspaces_path_orig,
  parallel = TRUE
)

sim_orig_beer <- stics_wrapper(
  model_options_orig,
  situation = unlist(workspace_usms_IC)
)$sim_list

for (i in 1:length(sim_orig_beer)) {
  sim_orig_beer[[i]]$Plant <- sim_orig_beer[[i]]$pla
}

gen_usms_xml2txt(
  javastics = javastics_path,
  workspace = worspaces_path,
  usm = unlist(workspace_usms_IC),
  verbose = TRUE,
  java_converter = TRUE # Because I'm waiting for the new version of SticsRFiles to be released (compatible with Stics v11)
)

model_options_opti <- stics_wrapper_options(
  javastics = javastics_path,
  workspace = worspaces_path,
  parallel = TRUE
)

sim_opti_beer <- stics_wrapper(
  model_options_opti,
  situation = unlist(workspace_usms_IC)
)$sim_list

for (i in 1:length(sim_opti_beer)) {
  sim_opti_beer[[i]]$Plant <- sim_opti_beer[[i]]$pla
}

# Make the plots ----------------------------------------------------------

obs <- get_obs(
  workspace = worspaces_path_orig,
  usm = unlist(workspace_usms_IC),
  var = plotting_var
)

# Rename the plant names in the obs data frame to match the simulation data frames
for (i in 1:length(obs)) {
  usm <- names(obs)[[i]]
  obs[[usm]]$Plant[obs[[usm]]$Dominance == "Principal"] <-
    sim_opti_beer[[usm]]$Plant[sim_opti_beer[[usm]]$Dominance == "Principal"][1]
  obs[[usm]]$Plant[obs[[usm]]$Dominance == "Associated"] <-
    sim_opti_beer[[usm]]$Plant[sim_opti_beer[[usm]]$Dominance == "Associated"][
      1
    ]
}

p_IC <- plot(
  original = sim_orig_beer,
  optimized = sim_opti_beer,
  obs = obs,
  type = "scatter",
  var = plotting_var,
  shape_sit = "symbol"
)

library(ggplot2)
ggsave("2-outputs/optimization/intercrops_radiative_transfer.png", p_IC)

p <- plot(
  original = sim_orig_beer,
  optimized = sim_opti_beer,
  obs = obs,
  type = "dynamic"
)

p[4]

# ---------- Sole crops (used for calibration) -----------------------------

gen_usms_xml2txt(
  javastics = javastics_path,
  workspace = worspaces_path,
  usm = unlist(workspace_usms),
  verbose = TRUE,
  java_converter = TRUE # Because I'm waiting for the new version of SticsRFiles to be released (compatible with Stics v11)
)

model_options_opti_SC <- stics_wrapper_options(
  javastics = javastics_path,
  workspace = worspaces_path,
  parallel = TRUE
)

sim_opti_beer_SC <- stics_wrapper(
  model_options_opti_SC,
  situation = unlist(workspace_usms)
)$sim_list

for (i in 1:length(sim_opti_beer_SC)) {
  sim_opti_beer_SC[[i]]$Plant <- sim_opti_beer_SC[[i]]$pla
}

plotting_var <- c(
  "lai_n",
  # "fapar",
  "Qfix",
  "QNplante",
  "masec_n",
  # "chargefruit",
  # "mafruit",
  # "CNgrain",
  "hauteur"
)

obs_SC <- get_obs(
  workspace = worspaces_path_orig,
  usm = unlist(workspace_usms),
  var = plotting_var
)

# Rename the plant names in the obs data frame to match the simulation data frames
for (i in 1:length(obs_SC)) {
  usm <- names(obs_SC)[[i]]
  obs_SC[[usm]]$Plant[obs_SC[[usm]]$Dominance == "Principal"] <-
    sim_opti_beer_SC[[usm]]$Plant[
      sim_opti_beer_SC[[usm]]$Dominance == "Principal"
    ][1]
  obs_SC[[usm]]$Plant[obs_SC[[usm]]$Dominance == "Associated"] <-
    sim_opti_beer_SC[[usm]]$Plant[
      sim_opti_beer_SC[[usm]]$Dominance == "Associated"
    ][
      1
    ]
}

p_SC <- plot(
  # original = sim_orig_beer,
  optimized = sim_opti_beer_SC,
  obs = obs_SC,
  type = "scatter",
  var = plotting_var,
  shape_sit = "symbol"
)

library(ggplot2)
ggsave("2-outputs/optimization/sole_crops_radiative_transfer.png", p_SC)

p_SC <- plot(
  # original = sim_orig_beer,
  optimized = sim_opti_beer_SC,
  obs = obs_SC,
  type = "dynamic"
)

p_SC[7]

names(p_SC)

# Look at Auzeville_SC_Wheat_2005_N0 -> the lai is badly calilbrated (too high at the begining)
