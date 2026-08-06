# Purpose: simulate contrasted intercrop systems to show the validity domain of
# the model. This figure shows the results at their most important steps only,
# e.g. maximum LAI, biomass at harvest...
# Date: 27/10/2021

# Install the packages (to do only once) ----------------------------------

# remotes::install_github("SticsRPacks/SticsRPacks")

# Import the packages -----------------------------------------------------

# remotes::install_version("ggplot2", version = "3.5.1", dependencies = FALSE)
library(ggplot2) # ggplot2 4.0.1
library(dplyr)
library(lubridate)
library(SticsRPacks) # v0.7.1
source("1-code/functions.R")


# Prevent implicit diagnostic plots from creating Rplots.pdf. The paper figure
# is written explicitly with ggsave below.
pdf(NULL)
# detach(package:CroPlotR, unload = TRUE)

# Define javaStics installation -------------------------------------------

# STICS version -----------------------------------------------------------

javastics <- normalizePath(
  "/Users/rvezy/Documents/dev/stics/JavaSTICS-v11.0.0-rc2",
  winslash = "/"
)
stics_executable <- calibration_stics_executable(
  Sys.getenv("STICS_EXECUTABLE", unset = "")
)
main_dir <- normalizePath("0-data/usms-optim-radiative_v11", winslash = "/")

# Define the workspaces ---------------------------------------------------

link_IC_SC <-
  list(
    "Angers_IC_Pea_Barley_2003_N0" = c(
      p = "Angers_SC_Pea_2003_N0",
      a = "Angers_SC_Barley_2003_N0"
    ),
    "Auzeville_IC_alt_Wheat_Pea_2005_N0" = c(
      p = "Auzeville_SC_Wheat_2005_N0",
      a = "Auzeville_SC_Pea_2005_N0"
    ),
    "Auzeville_IC_mix_Wheat_Pea_2012_N1" = c(
      p = "Auzeville_SC_Wheat_2012_N1",
      a = "Auzeville_SC_Pea_2012_N1"
    ),
    "Auzeville_IC_1_Sunflower_2_Soybean_2012" = c(
      p = "Auzeville_SC_Sunflower_Early_2012",
      a = "Auzeville_SC_Soybean_Late_2012"
    ),
    "Auzeville_IC_FabaBean_Wheat_2006" = c(
      p = "Auzeville_SC_FabaBean_2006",
      a = "Auzeville_SC_Wheat_2006"
    )
  )

plant_species <- data.frame(
  sit_name = rep(names(link_IC_SC), each = 2),
  Dominance = rep(c("Principal", "Associated"), length(link_IC_SC)),
  Plant_species = c(
    "Pea", "Barley",
    "Wheat", "Pea",
    "Wheat", "Pea",
    "Sunflower", "Soybean",
    "Fababean", "Wheat"
  )
)

set_plant_species <- function(x, sit_name) {
  lookup <- plant_species[plant_species$sit_name == sit_name, ]
  species <- lookup$Plant_species[match(x$Dominance, lookup$Dominance)]
  if (anyNA(species)) {
    stop("Could not identify every plant species in situation: ", sit_name)
  }
  x$Plant <- species
  x
}

usms_sc <- unname(unlist(link_IC_SC))
usms_ic <- names(link_IC_SC)
usms_to_simulate <- c(usms_ic, usms_sc)

# Define the variables to simulate ----------------------------------------
sim_variables <- c(
  "lai(n)",
  "masec(n)",
  "QNplante",
  "mafruit",
  "iflos",
  "imats",
  "hauteur",
  "CNgrain"
)

first_non_missing <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) NA_real_ else x[[1]]
}

last_non_missing <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) NA_real_ else x[[length(x)]]
}

max_non_missing <- function(x) {
  if (length(x) == 0 || all(is.na(x))) NA_real_ else max(x, na.rm = TRUE)
}

julian_day <- function(x) {
  value <- first_non_missing(as.integer(x))
  if (is.na(value)) NA_integer_ else ((value - 1L) %% 365L) + 1L
}

# Run from clean text inputs outside the tracked XML workspace and remove them
# even if input generation or STICS fails.
sim_result <- local({
  run_workspace <- tempfile("figure-5-stics-")
  dir.create(run_workspace)
  on.exit(unlink(run_workspace, recursive = TRUE, force = TRUE), add = TRUE)

  gen_usms_xml2txt(
    javastics = javastics,
    workspace = main_dir,
    out_dir = run_workspace,
    usm = usms_to_simulate,
    stics_version = "11.0",
    verbose = FALSE,
    java_converter = FALSE
  )
  for (usm in usms_to_simulate) {
    SticsRFiles::gen_varmod(
      file.path(run_workspace, usm),
      sim_variables,
      force = TRUE
    )
  }

  sim_options <- stics_wrapper_options(
    javastics = javastics,
    stics_exe = normalizePath(stics_executable, winslash = "/", mustWork = TRUE),
    workspace = run_workspace,
    parallel = FALSE,
    verbose = FALSE,
    force = TRUE
  )

  stics_wrapper(
    sim_options,
    situation = usms_to_simulate,
    var = sim_variables
  )
})
if (isTRUE(sim_result$error) ||
  !setequal(names(sim_result$sim_list), usms_to_simulate)) {
  stop("STICS did not return every requested Figure 5 simulation.")
}
sim <- sim_result$sim_list

# Compute new variables ---------------------------------------------------

# Reduce each simulated crop to the critical values used in the figure.
sim <- lapply(
  usms_ic,
  function(usm_ic) {
    usm_sc <- link_IC_SC[[usm_ic]]
    sole_crop_yield <- c(
      Principal = max_non_missing(sim[[usm_sc[["p"]]]]$mafruit),
      Associated = max_non_missing(sim[[usm_sc[["a"]]]]$mafruit)
    )

    sim[[usm_ic]] %>%
      group_by(.data$Plant, .data$Dominance) %>%
      summarise(
        Date = as.POSIXct("2022-08-18", tz = "UTC"),
        iflos = julian_day(.data$iflos),
        imats = julian_day(.data$imats),
        masec_n = max_non_missing(.data$masec_n),
        QNplante = max_non_missing(.data$QNplante),
        hauteur = max_non_missing(.data$hauteur),
        mafruit = max_non_missing(.data$mafruit),
        CNgrain = last_non_missing(.data$CNgrain),
        lai_n = max_non_missing(.data$lai_n),
        LER = max_non_missing(.data$mafruit) /
          sole_crop_yield[first(.data$Dominance)],
        .groups = "drop"
      )
  }
)
names(sim) <- usms_ic
sim <- Map(set_plant_species, sim, names(sim))
attr(sim, "class") <- "cropr_simulation"

# Get the observations ----------------------------------------------------

obs <- get_obs(
  workspace = main_dir,
  usm = usms_to_simulate,
  usms_file = file.path(main_dir, "usms.xml"),
  var = sim_variables
)
# Remove duplicated columns:
obs <- lapply(obs, function(x) {
  x[, !duplicated(names(x))]
})

# Reduce observations to the same critical values as the simulations.
obs <- lapply(
  usms_ic,
  function(usm_ic) {
    usm_sc <- link_IC_SC[[usm_ic]]
    sole_crop_yield <- c(
      Principal = if ("mafruit" %in% names(obs[[usm_sc[["p"]]]])) {
        max_non_missing(obs[[usm_sc[["p"]]]]$mafruit)
      } else {
        NA_real_
      },
      Associated = if ("mafruit" %in% names(obs[[usm_sc[["a"]]]])) {
        max_non_missing(obs[[usm_sc[["a"]]]]$mafruit)
      } else {
        NA_real_
      }
    )
    x <- obs[[usm_ic]]
    x <- group_by(x, .data$Plant, .data$Dominance)

    if ("iflos" %in% names(x)) {
      x <- mutate(x, iflos = julian_day(.data$iflos))
    }
    if ("imats" %in% names(x)) {
      x <- mutate(x, imats = julian_day(.data$imats))
    }
    if ("masec_n" %in% names(x)) {
      x <- mutate(x, masec_n = max_non_missing(.data$masec_n))
    }
    if ("mafruit" %in% names(x)) {
      x <- mutate(
        x,
        mafruit = max_non_missing(.data$mafruit),
        LER = .data$mafruit / sole_crop_yield[first(.data$Dominance)]
      )
    }
    if ("CNgrain" %in% names(x)) {
      x <- mutate(x, CNgrain = last_non_missing(.data$CNgrain))
    }
    if ("hauteur" %in% names(x)) {
      x <- mutate(x, hauteur = max_non_missing(.data$hauteur))
    }
    if ("QNplante" %in% names(x)) {
      x <- mutate(x, QNplante = max_non_missing(.data$QNplante))
    }
    if ("lai_n" %in% names(x)) {
      x <- mutate(x, lai_n = max_non_missing(.data$lai_n))
    }

    if ("Qfix" %in% names(x)) {
      x <- x %>% mutate(NDFA = Qfix / QNplante)
    }

    x %>%
      slice_min(.data$Date, n = 1, with_ties = FALSE) %>%
      mutate(Date = as.POSIXct("2022-08-18", tz = "UTC")) %>%
      ungroup()
  }
)
names(obs) <- usms_ic
obs <- Map(set_plant_species, obs, names(obs))
attr(obs, "class") <- "cropr_simulation"

for (sit_name in usms_ic) {
  expected_species <- plant_species$Plant_species[
    plant_species$sit_name == sit_name
  ]
  if (!setequal(unique(sim[[sit_name]]$Plant), expected_species) ||
    !setequal(unique(obs[[sit_name]]$Plant), expected_species)) {
    stop("Simulation and observation species do not match for: ", sit_name)
  }
}


# Make the plots:
plots <- plot(sim, obs = obs, type = "scatter", shape_sit = "txt")
# devtools::load_all("/Users/rvezy/Documents/dev/SticsRPacks/CroPlotR")

# Statistics --------------------------------------------------------------
stats <-
  summary(
    sim,
    obs = obs,
    stats = c(
      "n_obs",
      "MAPE",
      "EF",
      "RMSE",
      "nRMSE",
      "Bias",
      "RMSEu",
      "RMSEs",
      "sd_obs"
    )
  ) %>%
  mutate(RMSEu_stdobs = RMSEu / sd_obs, RMSEs_stdobs = RMSEs / sd_obs) %>%
  select(-group, -situation) %>%
  filter(variable != "Qfix") %>%
  mutate(across(where(is.numeric), ~ round(.x, 2))) %>%
  mutate(
    variable = recode_factor(
      variable,
      "iflos" = "Flowering~(Julian~day)",
      "imats" = "Maturity~(Julian~day)",
      "hauteur" = "Max.~height~(m)",
      "lai_n" = "Max.~LAI~(m^{2}~m^{-2})",
      "masec_n" = "Harvested~Biomass~(t~ha^{-1})",
      "mafruit" = "Grain~(t~ha^{-1})",
      "QNplante" = "N~acq.~(kg~N~ha^{-1})",
      "CNgrain" = "N~grain~('%')",
      "NDFA" = "NDFA~('%')",
      "LER" = "Partial~LER",
      .ordered = TRUE
    )
  ) %>%
  rename(n = n_obs, var = variable) %>%
  arrange(var)
stats
# Save the stats:
write.csv(stats, "2-outputs/stats/stats_contrasted_systems.csv")

# Plot --------------------------------------------------------------------

df_ic <-
  plots$all_situations$data %>%
  filter(var != "Qfix") %>%
  mutate(
    Association = recode(
      sit_name,
      "Angers_IC_Pea_Barley_2003_N0" = "Pea-Barley",
      "Auzeville_IC_alt_Wheat_Pea_2005_N0" = "Wheat-Pea (alt.)",
      "Auzeville_IC_mix_Wheat_Pea_2012_N1" = "Wheat-Pea (mix.)",
      "Auzeville_IC_1_Sunflower_2_Soybean_2012" = "Sunflower-Soybean",
      "Auzeville_IC_FabaBean_Wheat_2006" = "Fababean-Wheat"
    ),
    var = recode_factor(
      var,
      "iflos" = "Flowering~(Julian~day)",
      "imats" = "Maturity~(Julian~day)",
      "hauteur" = "Max.~height~(m)",
      "lai_n" = "Max.~LAI~(m^{2}~m^{-2})",
      "masec_n" = "Harvested~Biomass~(t~ha^{-1})",
      "mafruit" = "Grain~(t~ha^{-1})",
      "QNplante" = "N~acq.~(kg~N~ha^{-1})",
      "CNgrain" = "N~grain~('%')",
      "NDFA" = "NDFA~('%')",
      "LER" = "Partial~LER"
    )
  ) %>%
  arrange(var)

# make a dataframe with custom limits for each facet of the plot:
var_ <- c(
  "Flowering~(Julian~day)",
  "Flowering~(Julian~day)",
  "Maturity~(Julian~day)",
  "Maturity~(Julian~day)",
  "Max.~height~(m)",
  "Max.~height~(m)",
  "Max.~LAI~(m^{2}~m^{-2})",
  "Max.~LAI~(m^{2}~m^{-2})",
  "Harvested~Biomass~(t~ha^{-1})",
  "Harvested~Biomass~(t~ha^{-1})",
  "Grain~(t~ha^{-1})",
  "Grain~(t~ha^{-1})",
  "N~acq.~(kg~N~ha^{-1})",
  "N~acq.~(kg~N~ha^{-1})",
  "N~grain~('%')",
  "N~grain~('%')",
  "Partial~LER",
  "Partial~LER"
)

variable_levels <- unique(var_)
df_ic <- df_ic %>%
  mutate(var = factor(as.character(var), levels = variable_levels, ordered = TRUE))
stats <- stats %>%
  mutate(var = factor(as.character(var), levels = variable_levels, ordered = TRUE))

df_limits <- data.frame(
  var = factor(var_, levels = variable_levels, ordered = TRUE),
  Observed = c(
    100,
    300,
    100,
    300,
    0,
    2,
    0,
    4,
    0,
    10,
    0,
    4.5,
    0,
    250,
    0,
    4,
    0,
    1
  ),
  # ymax = c(300, 300, 4, 10, 20, 10, 200, 100, 5, 1)
  Simulated = c(
    300,
    100,
    300,
    100,
    2,
    0,
    4,
    0,
    10,
    0,
    4.5,
    0,
    250,
    0,
    4,
    0,
    1,
    0
  )
) %>%
  arrange(var)

fig_num <-
  df_limits %>%
  group_by(var) %>%
  summarise(
    y = max(Simulated, Observed),
    ymin = min(Simulated, Observed),
  ) %>%
  mutate(plot_index = paste0(order(var), ".")) %>%
  arrange(var)

# Plotting
presentation <- FALSE # FALSE for the paper (white background), TRUE for the presentation

if (presentation) {
  text_color <- "white"
} else {
  text_color <- "black"
}

p <-
  ggplot(
    df_ic,
    aes(x = Observed, color = Plant, fill = Plant, shape = Association)
  ) +
  geom_blank(
    data = df_limits,
    aes(x = Observed, y = Simulated),
    inherit.aes = FALSE
  ) +
  geom_point(
    aes(y = Simulated),
    size = 1.5,
    fill = "transparent",
    stroke = 1.5
  ) +
  geom_point(
    aes(y = Simulated, fill = Plant),
    size = 1.5,
    alpha = 0.5,
    stroke = 1
  ) +
  geom_point(aes(y = Observed), color = "transparent", fill = "transparent") + # Just to get y=x scales
  geom_label(
    x = -Inf,
    aes(y = y, label = plot_index),
    inherit.aes = FALSE,
    data = fig_num,
    hjust = 0,
    size = 3.1,
    linewidth = 0,
    fontface = "bold",
    parse = FALSE,
    color = text_color,
    fill = if (presentation) {
      "#2F2F31"
    } else {
      "white"
    }
  ) +
  geom_label(
    x = -Inf,
    aes(
      y = y - (y - ymin) * 0.33,
      label = paste0(
        "EF:",
        EF,
        "\nnRMSE:",
        nRMSE,
        "\nRMSE:",
        RMSE,
        "\nBias:",
        Bias,
        "\nn:",
        n
      )
    ),
    data = left_join(stats, fig_num, by = "var"),
    hjust = 0,
    size = 2.6,
    linewidth = 0,
    inherit.aes = FALSE,
    parse = FALSE,
    color = text_color,
    fill = if (presentation) {
      "#2F2F31"
    } else {
      "transparent"
    }
  ) +
  facet_wrap(
    vars(var),
    scales = "free",
    ncol = if (presentation) {
      5
    } else {
      NULL
    },
    labeller = label_parsed,
    shrink = TRUE
  ) +
  labs(
    colour = "Plant species:",
    shape = "Asso.:",
    fill = "Plant species:"
  ) +
  theme_minimal() +
  geom_abline() +
  scale_color_brewer(palette = "Set2") +
  scale_fill_brewer(palette = "Set2") +
  scale_shape_manual(
    values = c(
      "Pea-Barley" = 21,
      "Wheat-Pea (mix.)" = 22,
      "Wheat-Pea (alt.)" = 25,
      "Sunflower-Soybean" = 23,
      "Fababean-Wheat" = 24
    )
  ) +
  theme(
    legend.position = "bottom",
    legend.box = "vertical",
    legend.spacing.y = unit(.005, "cm"),
    legend.spacing.x = unit(.0005, "cm"),
    # legend.title = element_text(size = 8),
    legend.text = element_text(size = 8),
    strip.text.y = element_text(size = 8),
    axis.title.x = element_text(face = "bold", size = 12),
    axis.title.y = element_text(face = "bold", size = 12)
  ) +
  guides(color = guide_legend(nrow = 1, byrow = TRUE))

p

if (presentation) {
  p <-
    p +
    theme(
      axis.title = element_text(color = "white"),
      axis.text = element_text(color = "white"),
      legend.title = element_text(color = "white"),
      legend.text = element_text(color = "white"),
      strip.text = element_text(color = "white"),
      panel.grid = element_line(color = "#696969", linetype = "dotted")
    )
}

if (!presentation) {
  ggsave(
    filename = "Fig.5_contrasted_systems_2.png",
    path = "2-outputs/plots",
    width = 16,
    height = 18,
    units = "cm"
  )
} else {
  ggsave(
    filename = "Fig.5_contrasted_systems_2.png",
    path = "2-outputs/plots/presentation",
    width = 24,
    height = 14,
    units = "cm"
  )
}

df_LER <-
  df_ic %>%
  filter(var == "Partial~LER") %>%
  group_by(Association, Plant) %>%
  summarise(
    Simulated = unique(Simulated),
    Observed = unique(Observed)
  ) %>%
  group_by(Association) %>%
  summarise(
    Observed = round(sum(Observed), 2),
    Simulated = round(sum(Simulated), 2),
    error = Simulated - Observed,
    nerror = (Simulated - Observed) / Observed
  )

write.csv(df_LER, "2-outputs/stats/stats_LER.csv", row.names = FALSE)

mean(df_LER$nerror)
