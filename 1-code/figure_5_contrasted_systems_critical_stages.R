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
# detach(package:CroPlotR, unload = TRUE)

# Define javaStics installation -------------------------------------------

# STICS version -----------------------------------------------------------

javastics <- normalizePath("JavaSTICS-11.0.0-STICS-11.0.0", winslash = "/")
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
    "Auzeville_IC_1Row_Sunflower_Early_2Rows_Soybean_Late_2012" = c(
      p = "Auzeville_SC_Sunflower_Early_2012",
      a = "Auzeville_SC_Soybean_Late_2012"
    ),
    "Auzeville_IC_FabaBean_Wheat_2006" = c(
      p = "Auzeville_SC_FabaBean_2006",
      a = "Auzeville_SC_Wheat_2006"
    )
  )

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

# Run the IC simulations -----------------------------------------------------
SticsRFiles::gen_varmod(main_dir, sim_variables)

# Generate the txt files
gen_usms_xml2txt(workspace = main_dir, usm = usms_to_simulate)

# Setting the mandatory simulations options
sim_options <- stics_wrapper_options(
  javastics = javastics,
  workspace = main_dir
)

# Making the simulations:
sim <- stics_wrapper(
  sim_options,
  situation = usms_to_simulate,
  var = sim_variables
)$sim_list

sim <- get_sim(
  workspace = main_dir,
  usm = usms_to_simulate,
  usms_file = file.path(main_dir, "usms.xml")
)

# Compute new variables ---------------------------------------------------

# Add NDFA to sim + put all stages at same value along the whole crop for plotting +
# make their value relative to ilev:
sim <- sapply(
  usms_ic,
  function(usm_ic) {
    # usm_ic <- "Auzeville_IC_1Row_Sunflower_Early_2Rows_Soybean_Late_2012" # usms_ic[1]
    usm_sc <- link_IC_SC[[usm_ic]]
    df_sc <- bind_rows(sim[usm_sc[["p"]]][[1]], sim[usm_sc[["a"]]][[1]])

    print(usm_ic)
    df <-
      sim[[usm_ic]] %>%
      group_by(.data$Plant) %>%
      mutate(
        iflos = unique(as.integer(.data$iflos))[2] %% 365,
        imats = unique(as.integer(.data$imats))[2] %% 365,
        # We only want the maximum value for masec_n and QNplante and hauteur (value at harvest):
        masec_n = max(.data$masec_n, na.rm = TRUE),
        QNplante = max(.data$QNplante, na.rm = TRUE),
        hauteur = max(.data$hauteur, na.rm = TRUE),
        mafruit = max(.data$mafruit, na.rm = TRUE),
        CNgrain = tail(.data$CNgrain, 1),
        # Same for LAI, we want the maximum LAI:
        lai_n = max(.data$lai_n, na.rm = TRUE),
        LER = max(.data$mafruit) /
          max(df_sc$mafruit[df_sc$Plant == unique(.data$Plant)])
      )

    if ("Qfix" %in% names(df)) {
      df <- df %>% mutate(NDFA = Qfix / QNplante)
    }

    # Take the first row only
    df <- filter(group_by(df, Plant), .data$Date == min(.data$Date))
    df$Date <- as.POSIXct("2022-08-18")

    return(df)
  },
  simplify = FALSE
)
attr(sim, "class") <- "cropr_simulation"

# Get the observations ----------------------------------------------------

obs <- get_obs(
  workspace = main_dir,
  usm = usms_to_simulate,
  usms_file = file.path(main_dir, "usms.xml")
)
# Remove duplicated columns:
obs <- lapply(obs, function(x) {
  x[, !duplicated(names(x))]
})

# Add NDFA to obs:
obs <- sapply(
  usms_ic,
  function(usm_ic) {
    # usm_ic <- "Fababean_Wheat_IC_2007"

    usm_sc <- link_IC_SC[[usm_ic]]
    df_sc <- bind_rows(obs[usm_sc[["p"]]][[1]], obs[usm_sc[["a"]]][[1]])
    df_sc <- df_sc[, !duplicated(names(df_sc))]
    x <- obs[[usm_ic]]
    if ("iflos" %in% names(x)) {
      x <-
        x %>%
        group_by(Plant) %>%
        mutate(
          iflos = ifelse(
            length(na.omit(.data$iflos)) > 0,
            na.omit(.data$iflos),
            NA
          ) %%
            365
        )
    }
    if ("imats" %in% names(x)) {
      x <-
        x %>%
        group_by(Plant) %>%
        mutate(
          imats = ifelse(
            length(na.omit(.data$imats)) > 0,
            na.omit(.data$imats),
            NA
          ) %%
            365
        )
    }
    if ("masec_n" %in% names(x)) {
      # We only want the maximum value for masec_n (biomass at harvest):
      x <-
        x %>%
        group_by(Plant) %>%
        mutate(
          masec_n = ifelse(
            .data$masec_n == max(.data$masec_n, na.rm = TRUE),
            .data$masec_n,
            NA
          ),
          masec_n = replace(
            .data$masec_n,
            is.na(.data$masec_n),
            na.omit(masec_n)
          )
        )
    }
    if ("mafruit" %in% names(x)) {
      x <-
        x %>%
        group_by(Plant) %>%
        mutate(
          mafruit = replace(
            .data$mafruit,
            is.na(.data$mafruit),
            na.omit(mafruit)
          ),
          LER = .data$mafruit /
            max(df_sc$mafruit[df_sc$Plant == unique(.data$Plant)], na.rm = TRUE)
        )
    }
    if ("CNgrain" %in% names(x)) {
      x <-
        x %>%
        group_by(Plant) %>%
        mutate(
          CNgrain = replace(
            .data$CNgrain,
            is.na(.data$CNgrain),
            na.omit(CNgrain)
          )
        )
    }
    if ("hauteur" %in% names(x)) {
      # We only want the maximum value for QNplante (N at harvest):
      x <-
        x %>%
        group_by(Plant) %>%
        mutate(
          hauteur = ifelse(
            .data$hauteur == max(.data$hauteur, na.rm = TRUE),
            .data$hauteur,
            NA
          ),
          hauteur = replace(
            .data$hauteur,
            is.na(.data$hauteur),
            unique(na.omit(hauteur))
          ),
        )
    }
    if ("QNplante" %in% names(x)) {
      # We only want the maximum value for QNplante (N at harvest):
      x <-
        x %>%
        group_by(Plant) %>%
        mutate(
          dup = duplicated(.data$QNplante),
          QNplante = ifelse(
            .data$QNplante == max(.data$QNplante, na.rm = TRUE),
            .data$QNplante,
            NA
          ),
          QNplante = replace(
            .data$QNplante,
            is.na(.data$QNplante),
            na.omit(QNplante)
          ),
        )
    }
    if ("lai_n" %in% names(x)) {
      # Same for LAI, we want the maximum LAI:
      x <-
        x %>%
        group_by(Plant) %>%
        mutate(
          lai_n = ifelse(
            .data$lai_n == max(.data$lai_n, na.rm = TRUE),
            .data$lai_n,
            NA
          ),
          lai_n = replace(.data$lai_n, is.na(.data$lai_n), na.omit(lai_n)),
        )
    }

    if ("Qfix" %in% names(x)) {
      x <- x %>% mutate(NDFA = Qfix / QNplante)
    }

    # Take the first row only
    x <- filter(group_by(x, Plant), .data$Date == min(.data$Date))
    x$Date <- as.POSIXct("2022-08-18")

    return(x)
  },
  simplify = FALSE
)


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
    Plant = recode(
      Plant,
      "poi" = "Pea",
      "ble" = "Wheat",
      "soj" = "Soybean",
      "faba" = "Fababean",
      "tou" = "Sunflower",
      "esc" = "Barley"
    ),
    Association = recode(
      sit_name,
      "Angers_IC_Pea_Barley_2003_N0" = "Pea-Barley",
      "Auzeville_IC_alt_Wheat_Pea_2005_N0" = "Wheat-Pea (alt.)",
      "Auzeville_IC_mix_Wheat_Pea_2012_N1" = "Wheat-Pea (mix.)",
      "Auzeville_IC_1Row_Sunflower_Early_2Rows_Soybean_Late_2012" = "Sunflower-Soybean",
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

df_limits <- data.frame(
  var = factor(var_, levels = unique(var_), ordered = TRUE),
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
    label.size = NA,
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
    label.size = NA,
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


plot(sim$`SC_Pea_2005-2006_N0`$hauteur)


sim_pea <- stics_wrapper(
  sim_options,
  situation = "SC_Pea_2005-2006_N0",
  var = c(sim_variables, "somupvtsem")
)$sim_list

sim_pea$`SC_Pea_2005-2006_N0`$somupvtsem

plot(sim_pea$`SC_Pea_2005-2006_N0`$Date, sim_pea$`SC_Pea_2005-2006_N0`$hauteur)
plot(
  sim_pea$`SC_Pea_2005-2006_N0`$somupvtsem,
  sim_pea$`SC_Pea_2005-2006_N0`$hauteur
)
plot(
  sim_pea$`SC_Pea_2005-2006_N0`$Date,
  sim_pea$`SC_Pea_2005-2006_N0`$somupvtsem
)

obs

P_hautbase <- 0.0
P_hautmax <- 0.883333333333333
P_haut_dev_k <- 0.0113605979397447
P_haut_dev_x0 <- 685.395497474724
somupvtsem <- sim_pea$`SC_Pea_2005-2006_N0`$somupvtsem
potential_height <- P_hautbase +
  P_hautmax / (1 + exp(-P_haut_dev_k * (somupvtsem - P_haut_dev_x0)))

plot(sim_pea$`SC_Pea_2005-2006_N0`$Date, sim_pea$`SC_Pea_2005-2006_N0`$hauteur)
lines(sim_pea$`SC_Pea_2005-2006_N0`$Date, potential_height, col = "red")

plot(sim_pea$`SC_Pea_2005-2006_N0`$Date, sim_pea$`SC_Pea_2005-2006_N0`$hauteur)
lines(sim_pea$`SC_Pea_2005-2006_N0`$Date, potential_height, col = "red")
points(
  obs$`SC_Pea_2005-2006_N0`$Date,
  obs$`SC_Pea_2005-2006_N0`$hauteur,
  col = "blue",
  pch = 16
)
