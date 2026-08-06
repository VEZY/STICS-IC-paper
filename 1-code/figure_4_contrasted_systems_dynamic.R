# Purpose: simulate contrasted intercrop systems to show the vaildity domain of
# the model.
# Date: 27/10/2021

# Install the packages (to do only once) ----------------------------------

# remotes::install_github("SticsRPacks/SticsRPacks")

# Import the packages -----------------------------------------------------

library(ggplot2)
library(dplyr)
library(lubridate)
library(SticsRPacks)
source("1-code/functions.R")

# Prevent implicit diagnostic plots from creating Rplots.pdf. The paper figure
# is written explicitly with ggsave below.
pdf(NULL)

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
  "hauteur",
  "lai(n)",
  "masec(n)",
  "QNplante",
  "Qfix",
  "chargefruit"
)
# Intercrop fAPAR observations integrate both canopies and cannot be compared
# with the plant-component fAPAR returned by STICS. Retain fAPAR for sole-crop
# calibration, but exclude it from this intercrop evaluation.
# Generate clean STICS text inputs outside the tracked XML workspace and
# remove them even if input generation or STICS fails.
sim_result <- local({
  run_workspace <- tempfile("figure-4-stics-")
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
  stop("STICS did not return every requested Figure 4 simulation.")
}
sim <- sim_result$sim_list

# Compute new variables ---------------------------------------------------

# Add NDFA to sim:
sim <- mapply(
  function(x, usms_sc) {
    if ("Qfix" %in% names(x)) {
      return(x %>% mutate(NDFA = Qfix / QNplante))
    } else {
      x
    }
  },
  sim[usms_ic],
  link_IC_SC,
  SIMPLIFY = FALSE
)
sim <- Map(set_plant_species, sim, names(sim))
attr(sim, "class") <- "cropr_simulation"

# Get the observations ----------------------------------------------------

obs <- get_obs(
  workspace = main_dir,
  usm = usms_to_simulate,
  usms_file = file.path(main_dir, "usms.xml"),
  var = sim_variables
)

# Add NDFA to obs:
obs <- mapply(
  function(x, usms_sc) {
    if ("Qfix" %in% names(x)) {
      return(x %>% mutate(NDFA = Qfix / QNplante))
    } else {
      x
    }
  },
  obs[usms_ic],
  link_IC_SC,
  SIMPLIFY = FALSE
)

obs <- lapply(obs, function(x) {
  x <- data.frame(x)[,
    (colnames(x) %in%
      c(
        "Date",
        "Dominance",
        "Plant",
        SticsRFiles:::var_to_col_names(sim_variables),
        "NDFA"
      )),
    drop = FALSE
  ]
  x
})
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
# plots = plot(sim,obs=obs, type = "scatter") # dynamic plots just in case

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
  # filter(variable != "Qfix")%>%
  mutate(across(where(is.numeric), ~ round(.x, 2))) %>%
  mutate(
    variable = recode(
      variable,
      "lai_n" = "LAI~(m^{2}~m^{-2})",
      "masec_n" = "Biomass~(t~ha^{-1})",
      "Qfix" = "N~Fix.~(kg~N~ha^{-1})",
      "QNplante" = "N~acq.~(kg~N~ha^{-1})",
      "hauteur" = "Height~(m)",
      "NDFA" = "NDFA~('%')"
    )
  ) %>%
  rename(n = n_obs, var = variable) %>%
  arrange(var)
stats

write.csv(stats, "2-outputs/stats/stats_constrasted_systems_all.csv")

# Plot --------------------------------------------------------------------

df_ic <-
  plots$all_situations$data %>%
  # filter(variable != "Qfix")%>%
  mutate(
    Association = recode(
      sit_name,
      "Angers_IC_Pea_Barley_2003_N0" = "Pea-Barley",
      "Auzeville_IC_alt_Wheat_Pea_2005_N0" = "Wheat-Pea (alt.)",
      "Auzeville_IC_mix_Wheat_Pea_2012_N1" = "Wheat-Pea (mix.)",
      "Auzeville_IC_1_Sunflower_2_Soybean_2012" = "Sunflower-Soybean",
      "Auzeville_IC_FabaBean_Wheat_2006" = "Fababean-Wheat"
    ),
    var = recode(
      var,
      "lai_n" = "LAI~(m^{2}~m^{-2})",
      "masec_n" = "Biomass~(t~ha^{-1})",
      "Qfix" = "N~Fix.~(kg~N~ha^{-1})",
      "QNplante" = "N~acq.~(kg~N~ha^{-1})",
      "hauteur" = "Height~(m)",
      "NDFA" = "NDFA~('%')"
    )
  ) %>%
  arrange(var)

fig_num <-
  df_ic %>%
  group_by(var) %>%
  summarise(
    y = max(Simulated, Observed),
    ymin = min(Simulated, Observed),
  ) %>%
  mutate(plot_index = paste0(order(var), ".")) %>%
  arrange(var)
fig_num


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
      y = y - (y - ymin) * 0.31,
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
    var ~ .,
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
    filename = "Fig.4_contrasted_systems_all.png",
    path = "2-outputs/plots",
    width = 16,
    height = 18,
    units = "cm"
  )
} else {
  ggsave(
    filename = "Fig.4_contrasted_systems_all.png",
    path = "2-outputs/plots/presentation",
    width = 24,
    height = 14,
    units = "cm"
  )
}
