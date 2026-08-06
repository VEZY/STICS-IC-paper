run_simulation <- function(workspaces, variables, javastics, usms = NULL) {
  res <-
    lapply(workspaces, function(i) {
      if (!is.null(usms)) {
        usms_i <- usms[[basename(i)]]
      } else {
        usms_i <- SticsRFiles::get_usms_list(
          usm_path = file.path(i, "usms.xml")
        )
      }
      # Generate the var.mod file:
      SticsRFiles::gen_varmod(i, variables)
      # Run the simulations:
      SticsOnR::run_javastics(
        javastics = javastics,
        workspace = i,
        stics_exe = "Stics_IC_v24-05-2022_mac",
        usm = usms_i
      )
      # Get the results
      sim <- get_sim(
        workspace = i,
        usm = usms_i,
        usms_file = file.path(i, "usms.xml")
      )

      # Get the observations
      obs <- get_obs(
        workspace = i,
        usm = usms_i,
        usms_file = file.path(i, "usms.xml")
      )

      sim <- lapply(
        sim,
        rename_plant,
        "poi" = "pea",
        "ble" = "wheat",
        "esc" = "barley"
      )
      class(sim) <- append(class(sim), "cropr_simulation")
      obs <- lapply(
        obs,
        rename_plant,
        "poi" = "pea",
        "ble" = "wheat",
        "esc" = "barley"
      )
      list(sim = sim, obs = obs)
    })
  names(res) <- basename(workspaces)
  res
}


# usms is a list of vector of usms for each workspace, names by the folder name
import_simulations <- function(workspaces, variables, usms = NULL) {
  res <-
    lapply(workspaces, function(i) {
      if (!is.null(usms)) {
        usms_i <- usms[[basename(i)]]
      } else {
        usms_i <- SticsRFiles::get_usms_list(
          usm_path = file.path(i, "usms.xml")
        )
      }

      # Get the results
      sim <- get_sim(
        workspace = i,
        usm_name = usms,
        usms_filepath = file.path(i, "usms.xml")
      )
      # Get the observations
      obs <- get_obs(
        workspace = i,
        usm_name = usms,
        usms_filepath = file.path(i, "usms.xml")
      )
      sim <- lapply(
        sim,
        rename_plant,
        "poi" = "pea",
        "ble" = "wheat",
        "esc" = "barley"
      )
      class(sim) <- append(class(sim), "cropr_simulation")
      obs <- lapply(
        obs,
        rename_plant,
        "poi" = "pea",
        "ble" = "wheat",
        "esc" = "barley"
      )
      list(sim = sim, obs = obs)
    })
  names(res) <- basename(workspaces)
  res
}

rename_plant <- function(data, ...) {
  dot_args <- list(...)
  if (!is.null(data$Plant)) {
    for (i in seq_along(dot_args)) {
      data$Plant[data$Plant == names(dot_args)[i]] <- dot_args[[i]]
    }
  }
  data
}


merge_sim <- function(sim) {
  new_sim <- vector("list")
  new_obs <- vector("list")

  for (i in seq_along(sim)) {
    new_sim <- c(new_sim, sim[[i]]$sim)
    new_obs <- c(new_obs, sim[[i]]$obs)
  }
  class(new_sim) <- append(class(new_sim), "cropr_simulation")

  list(sim = new_sim, obs = new_obs)
}


optim_height <- function(workspace, usms) {
  # Choose the variables we want in output:
  sim_variables <- c("hauteur", "somupvtsem", "masec(n)", "lai(n)")
  # NB, use get_var_info() to get the variables by names or keywords if you don't remember, e.g.: get_var_info('laisen')
  # get_var_info("lai")

  # Generate the var.mod file:
  SticsRFiles::gen_varmod(workspace, sim_variables)

  run_javastics(
    javastics_path = javastics,
    workspace_path = workspace,
    stics_exe = "Stics_IC_v24-05-2022.exe",
    usms_list = usms
  )

  # Get the results ---------------------------------------------------------

  sim <- get_sim(workspace = workspace, usm_name = usms)
  obs <- get_obs(
    workspace = workspace,
    usm_name = usms,
    usms_filepath = file.path(workspace, "usms.xml")
  )

  x0 <- get_param_xml(
    file.path(workspace, "param_newform.xml"),
    "haut_dev_x01"
  )[[1]][[1]]
  k <- get_param_xml(file.path(workspace, "param_newform.xml"), "haut_dev_k1")[[
    1
  ]][[1]]
  plant_file <- list.files(file.path(workspace, "plant"), full.names = TRUE)
  hautmax_ref <- get_param_xml(file = plant_file, param = "hautmax")[[1]][[1]]

  obs_merged <- dplyr::bind_rows(obs, .id = "situation")

  sim_merged <- CroPlotR::bind_rows(sim)

  res_all <- left_join(
    obs_merged,
    sim_merged %>% select("situation", "Date", "somupvtsem"),
    by = c("situation", "Date")
  )

  df_optim <-
    res_all %>%
    select(hauteur, somupvtsem) %>%
    na.omit()

  hautmax <- max(df_optim$hauteur)
  optim_res <-
    nls(
      hauteur ~ hautmax / (1 + exp(-k_mod * (somupvtsem - x0_mod))),
      data = df_optim,
      start = list(x0_mod = x0, k_mod = k)
    )

  x0_mod <- coef(optim_res)[["x0_mod"]]
  k_mod <- coef(optim_res)[["k_mod"]]

  set_param_xml(
    file.path(workspace, "param_newform.xml"),
    "haut_dev_x01",
    param_value = x0_mod,
    overwrite = TRUE
  )

  set_param_xml(
    file.path(workspace, "param_newform.xml"),
    "haut_dev_k1",
    param_value = k_mod,
    overwrite = TRUE
  )

  set_param_xml(
    plant_file,
    "hautmax",
    param_value = hautmax,
    overwrite = TRUE
  )

  hauteur_sim <- hautmax / (1 + exp(-k_mod * (df_optim$somupvtsem - x0_mod)))
  plot(
    x = df_optim$somupvtsem,
    y = df_optim$hauteur,
    xlab = "somupvtsem",
    ylab = "height (m)",
    main = basename(plant_file),
  )

  lines(df_optim$somupvtsem, hauteur_sim)

  list(hautmax = hautmax, x0 = x0_mod, k = k_mod)
}


# Species-specific CroptimizR calibration --------------------------------

split_calibration_cell <- function(value) {
  if (length(value) != 1L || is.na(value) || !nzchar(trimws(value))) {
    return(character())
  }
  trimws(strsplit(value, ",", fixed = TRUE)[[1]])
}


read_calibration_plan <- function(
  phase,
  path = file.path("0-data", "calibration.csv")
) {
  plan <- read.csv(
    path,
    sep = ";",
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  required <- c(
    "phase",
    "species",
    "step",
    "process",
    "factor_name",
    "model_parameters",
    "start_factor",
    "lower_factor",
    "upper_factor",
    "variables",
    "eligible_usms",
    "optimize",
    "reason"
  )
  if (!identical(names(plan), required)) {
    stop("0-data/calibration.csv has an unexpected schema.")
  }
  if (!phase %in% c("beer", "radiative")) {
    stop("phase must be 'beer' or 'radiative'.")
  }
  plan <- plan[plan$phase == phase, , drop = FALSE]
  plan$optimize <- as.logical(plan$optimize)
  plan
}


calibration_stics_variables <- function() {
  c(
    "iamfs",
    "idrps",
    "ilaxs",
    "imats",
    "irecs",
    "lai(n)",
    "fapar",
    "Qfix",
    "QNplante",
    "masec(n)",
    "chargefruit",
    "mafruit",
    "CNgrain",
    "hauteur"
  )
}


calibration_stics_executable <- function(path) {
  expected_revision <- "ef18328fa"
  if (!nzchar(path)) {
    stop(
      "Set STICS_EXECUTABLE to stics_modulo built from STICS revision ",
      expected_revision,
      " (or a reviewed descendant containing the intercrop grain-density fix)."
    )
  }
  normalizePath(path, winslash = "/", mustWork = TRUE)
}


validate_angers_management_inputs <- function(workspace) {
  workspace <- normalizePath(workspace, winslash = "/", mustWork = TRUE)

  xml_values <- function(file, xpath) {
    document <- XML::xmlParse(file)
    on.exit(XML::free(document))
    nodes <- XML::getNodeSet(document, xpath)
    vapply(nodes, XML::xmlValue, character(1))
  }
  xml_attributes <- function(file, xpath, attribute) {
    document <- XML::xmlParse(file)
    on.exit(XML::free(document))
    nodes <- XML::getNodeSet(document, xpath)
    vapply(nodes, function(node) {
      XML::xmlAttrs(node)[[attribute]]
    }, character(1))
  }
  require_numeric <- function(actual, expected, description) {
    actual <- as.numeric(actual)
    if (length(actual) != length(expected) ||
      anyNA(actual) ||
      !isTRUE(all.equal(actual, expected, tolerance = 1e-8))) {
      stop(
        "Angers input validation failed for ", description,
        ": expected ", paste(expected, collapse = ", "),
        "; found ",
        if (length(actual) == 0L) "<missing>" else paste(actual, collapse = ", "),
        " in ", workspace, "."
      )
    }
  }
  require_character <- function(actual, expected, description) {
    if (!identical(unname(actual), expected)) {
      stop(
        "Angers input validation failed for ", description,
        ": expected ", paste(expected, collapse = ", "),
        "; found ",
        if (length(actual) == 0L) "<missing>" else paste(actual, collapse = ", "),
        " in ", workspace, "."
      )
    }
  }

  soil_file <- file.path(workspace, "sols.xml")
  soil_xpath <- "/sols/sol[@nom='Angers_Clay_Loam_2003']"
  soil_nodes <- xml_attributes(soil_file, soil_xpath, "nom")
  require_character(
    soil_nodes,
    "Angers_Clay_Loam_2003",
    "the unique Angers soil record"
  )
  require_numeric(
    xml_values(
      soil_file,
      paste0(soil_xpath, "/param[@nom='concseuil']")
    ),
    0.30,
    "Angers soil concseuil"
  )

  angers_usms <- c(
    "Angers_IC_Pea_Barley_2003_N0",
    "Angers_SC_Barley_2003_N0",
    "Angers_IC_Barley_Barley_2003_N0",
    "Angers_SC_Pea_2003_N0"
  )
  usms_file <- file.path(workspace, "usms.xml")
  for (usm in angers_usms) {
    require_character(
      xml_values(
        usms_file,
        paste0("/usms/usm[@nom='", usm, "']/nomsol")
      ),
      "Angers_Clay_Loam_2003",
      paste0(usm, " soil assignment")
    )
  }

  initial_files <- c(
    "Angers_SC_Barley_2003_ini.xml",
    "Angers_SC_Pea_2003_ini.xml",
    "Angers_IC_Pea_Barley_2003_ini.xml"
  )
  for (initial_file in initial_files) {
    path <- file.path(workspace, initial_file)
    require_numeric(
      xml_values(path, "/initialisations/sol/NO3initf/horizon"),
      c(26, 26, 13, 6, 0),
      paste0(initial_file, " initial nitrate (71 kg N/ha)")
    )
    require_numeric(
      xml_values(path, "/initialisations/sol/NH4initf/horizon"),
      rep(0, 5),
      paste0(initial_file, " initial ammonium")
    )
  }

  technical_inputs <- list(
    Angers_SC_Barley_2003_N0_tec.xml = list(
      density = 250,
      irrigation = c(15, 30, 30, 30)
    ),
    Angers_SC_Pea_2003_N0_tec.xml = list(
      density = 92,
      irrigation = c(15, 30, 30, 30)
    ),
    Angers_IC_Pea_2003_N0_D50_tec.xml = list(
      density = 40,
      irrigation = c(7.5, 15, 15, 15)
    ),
    Angers_IC_Barley_2003_N0_D50_tec.xml = list(
      density = 125,
      irrigation = c(7.5, 15, 15, 15)
    ),
    Angers_IC_Barley_2003_N0_tec.xml = list(
      density = 125,
      irrigation = c(7.5, 15, 15, 15)
    )
  )
  for (technical_file in names(technical_inputs)) {
    path <- file.path(workspace, technical_file)
    expected <- technical_inputs[[technical_file]]
    require_numeric(
      xml_values(path, "//param[@nom='densitesem']"),
      expected$density,
      paste0(technical_file, " sowing density")
    )
    require_numeric(
      xml_attributes(
        path,
        "//option[@nomParam='codecalirrig']",
        "choix"
      ),
      2,
      paste0(technical_file, " explicit irrigation mode")
    )
    require_numeric(
      xml_values(
        path,
        "//ta[@nom='water inputs']/intervention/colonne[@nom='julapI_or_sum_upvt']"
      ),
      c(80, 107, 136, 161),
      paste0(technical_file, " irrigation dates")
    )
    require_numeric(
      xml_values(
        path,
        "//ta[@nom='water inputs']/intervention/colonne[@nom='amount']"
      ),
      expected$irrigation,
      paste0(technical_file, " irrigation amounts")
    )
    require_numeric(
      xml_attributes(
        path,
        "//formalisme[@nom='fertilisation']/ta[@nom='mineral nitrogen inputs']",
        "nb_interventions"
      ),
      0,
      paste0(technical_file, " mineral fertilizer applications")
    )
    require_numeric(
      xml_values(
        path,
        "//formalisme[@nom='fertilisation']/param[@nom='concirr']"
      ),
      0,
      paste0(technical_file, " irrigation-water N concentration")
    )
  }

  invisible(TRUE)
}


angers_n_diagnostic_variables <- function() {
  c(
    "lai(n)",
    "masec(n)",
    "QNplante",
    "mafruit",
    "chargefruit",
    "inns",
    "swfac",
    "turfac",
    "zrac",
    "LRACH(1)",
    "LRACH(2)",
    "LRACH(3)",
    "LRACH(4)",
    "azomes",
    "Qminh",
    "Qles",
    "idrps",
    "imats"
  )
}


run_angers_barley_n_diagnostic <- function(
  workspace,
  javastics,
  stics_executable
) {
  validate_angers_management_inputs(workspace)
  workspace <- normalizePath(workspace, winslash = "/", mustWork = TRUE)
  javastics <- normalizePath(javastics, winslash = "/", mustWork = TRUE)
  stics_executable <- normalizePath(
    stics_executable,
    winslash = "/",
    mustWork = TRUE
  )
  cases <- data.frame(
    system = c("sole_barley", "pea_barley_intercrop"),
    usm = c(
      "Angers_SC_Barley_2003_N0",
      "Angers_IC_Pea_Barley_2003_N0"
    ),
    plant = c("plant_1", "plant_2"),
    density_plants_m2 = c(250, 125),
    stringsAsFactors = FALSE
  )
  scratch <- tempfile("angers-n-diagnostic-")
  dir.create(scratch)
  on.exit(unlink(scratch, recursive = TRUE, force = TRUE), add = TRUE)
  inputs <- file.path(scratch, "stics_inputs")
  prepare_calibration_stics_inputs(
    workspace,
    inputs,
    cases$usm,
    javastics
  )
  variables <- angers_n_diagnostic_variables()
  for (usm in cases$usm) {
    SticsRFiles::gen_varmod(
      workspace = file.path(inputs, usm),
      var = variables,
      force = TRUE
    )
  }
  simulation <- SticsOnR::stics_wrapper(
    list(
      javastics = javastics,
      stics_exe = stics_executable,
      workspace = normalizePath(inputs),
      parallel = FALSE,
      verbose = FALSE,
      force = TRUE
    ),
    situation = cases$usm,
    var = variables
  )
  if (isTRUE(simulation$error)) {
    stop("STICS failed during the Angers barley N diagnostic.")
  }

  summarize_case <- function(case) {
    data <- simulation$sim_list[[case$usm]]
    data <- data[data$Plant == case$plant & data$masec_n > 0, , drop = FALSE]
    if (nrow(data) == 0L) {
      stop("No simulated barley rows found for ", case$usm, ".")
    }
    day_of_year <- as.integer(format(data$Date, "%j"))
    idrp <- unique(data$idrps[is.finite(data$idrps)])[[1]]
    imat <- unique(data$imats[is.finite(data$imats)])[[1]]
    vegetative <- data[day_of_year < idrp, , drop = FALSE]
    reproductive <- data[
      day_of_year >= idrp & day_of_year <= imat,
      ,
      drop = FALSE
    ]
    idrp_row <- data[which.min(abs(day_of_year - idrp)), , drop = FALSE]
    final_row <- data[nrow(data), , drop = FALSE]
    root_columns <- paste0("LRACH_", seq_len(4))
    data.frame(
      system = case$system,
      density_plants_m2 = case$density_plants_m2,
      mean_inns_vegetative = mean(vegetative$inns, na.rm = TRUE),
      mean_inns_reproductive = mean(reproductive$inns, na.rm = TRUE),
      min_inns = min(data$inns, na.rm = TRUE),
      min_swfac = min(data$swfac, na.rm = TRUE),
      min_turfac = min(data$turfac, na.rm = TRUE),
      max_root_depth_cm = max(data$zrac, na.rm = TRUE),
      root_length_at_idrp = sum(
        unlist(idrp_row[root_columns], use.names = FALSE)
      ),
      soil_mineral_n_at_idrp = idrp_row$azomes,
      soil_mineral_n_final = final_row$azomes,
      plant_n_at_idrp = idrp_row$QNplante,
      plant_n_final = final_row$QNplante,
      max_lai = max(data$lai_n, na.rm = TRUE),
      max_biomass = max(data$masec_n, na.rm = TRUE),
      final_yield = final_row$mafruit,
      final_chargefruit = final_row$chargefruit,
      cumulative_leaching = max(data$Qles, na.rm = TRUE),
      cumulative_humus_mineralisation = max(data$Qminh, na.rm = TRUE),
      stringsAsFactors = FALSE
    )
  }
  do.call(rbind, lapply(seq_len(nrow(cases)), function(i) {
    summarize_case(cases[i, , drop = FALSE])
  }))
}


validate_calibration_plan <- function(plan, workspace) {
  if (nrow(plan) == 0L) {
    stop("The calibration plan is empty.")
  }
  if (anyNA(plan$optimize) || any(!is.finite(plan$start_factor))) {
    stop("The calibration plan contains an invalid logical or start factor.")
  }
  optimized <- plan[plan$optimize, , drop = FALSE]
  if (any(!is.finite(optimized$lower_factor)) ||
    any(!is.finite(optimized$upper_factor)) ||
    any(optimized$lower_factor >= optimized$upper_factor) ||
    any(optimized$lower_factor < 0.8) ||
    any(optimized$upper_factor > 1.2) ||
    any(optimized$lower_factor > 1) ||
    any(optimized$upper_factor < 1)) {
    stop("All optimized factors must have reduced bounds around one.")
  }
  for (species in unique(plan$species)) {
    species_plan <- optimized[optimized$species == species, , drop = FALSE]
    if (!identical(sort(species_plan$step), seq_len(nrow(species_plan)))) {
      stop("Optimized steps must be contiguous for ", species, ".")
    }
    if (anyDuplicated(species_plan$factor_name)) {
      stop("Factor names must be unique within ", species, ".")
    }
  }
  declared_usms <- unique(unlist(lapply(
    plan$eligible_usms,
    split_calibration_cell
  )))
  available_usms <- SticsRFiles::get_usms_list(
    file = file.path(workspace, "usms.xml")
  )
  missing_usms <- setdiff(declared_usms, available_usms)
  if (length(missing_usms) > 0L) {
    stop("Unknown calibration USMs: ", paste(missing_usms, collapse = ", "))
  }
  invisible(TRUE)
}


copy_calibration_workspace <- function(source, destination) {
  source <- normalizePath(source, winslash = "/", mustWork = TRUE)
  if (dir.exists(destination)) {
    unlink(destination, recursive = TRUE, force = TRUE)
  }
  dir.create(destination, recursive = TRUE, showWarnings = FALSE)
  source_files <- list.files(
    source,
    full.names = TRUE,
    recursive = FALSE,
    all.files = TRUE,
    no.. = TRUE
  )
  source_files <- source_files[file.info(source_files)$isdir %in% FALSE]
  if (!all(file.copy(source_files, destination, overwrite = FALSE))) {
    stop("Failed to copy the top-level STICS inputs.")
  }
  destination_plant <- file.path(destination, "plant")
  dir.create(destination_plant)
  plant_files <- list.files(
    file.path(source, "plant"),
    full.names = TRUE,
    recursive = FALSE,
    all.files = TRUE,
    no.. = TRUE
  )
  if (!all(file.copy(plant_files, destination_plant, overwrite = FALSE))) {
    stop("Failed to copy the plant inputs.")
  }
  normalizePath(destination, winslash = "/", mustWork = TRUE)
}


set_calibration_light_mode <- function(workspace, phase) {
  mode <- c(beer = 1, radiative = 2)[[phase]]
  plant_files <- list.files(
    file.path(workspace, "plant"),
    pattern = "_plt[.]xml$",
    full.names = TRUE
  )
  for (plant_file in plant_files) {
    SticsRFiles::set_param_xml(
      file = plant_file,
      param = "codetransrad",
      values = mode,
      overwrite = TRUE
    )
  }
  invisible(plant_files)
}


calibration_usm_parameter_state <- function(
  workspace,
  usm,
  parameters
) {
  plant_file <- SticsRFiles::get_files_list(
    workspace = workspace,
    usm = usm,
    file_type = "fplt"
  )[[usm]]$paths
  technical_file <- SticsRFiles::get_files_list(
    workspace = workspace,
    usm = usm,
    file_type = "ftec"
  )[[usm]]$paths
  if (length(plant_file) != 1L || length(technical_file) != 1L) {
    stop("Calibration requires one plant and technical file for ", usm, ".")
  }
  cultivar <- as.integer(SticsRFiles::get_param_xml(
    technical_file,
    "variete"
  )[[1]][["variete"]])
  rows <- lapply(parameters, function(parameter) {
    values <- as.numeric(SticsRFiles::get_param_xml(
      plant_file,
      parameter
    )[[1]][[parameter]])
    occurrence <- if (length(values) == 1L) 1L else cultivar
    if (length(occurrence) != 1L || occurrence > length(values)) {
      stop("Cannot resolve ", parameter, " for ", usm, ".")
    }
    data.frame(
      usm = usm,
      plant_file = basename(plant_file),
      parameter = parameter,
      occurrence = occurrence,
      original_value = values[[occurrence]],
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}


write_calibration_parameter_state <- function(
  workspace,
  state,
  value_column
) {
  unique_state <- state[!duplicated(state[c(
    "plant_file",
    "parameter",
    "occurrence"
  )]), , drop = FALSE]
  for (i in seq_len(nrow(unique_state))) {
    row <- unique_state[i, , drop = FALSE]
    plant_file <- file.path(workspace, "plant", row$plant_file)
    values <- as.numeric(SticsRFiles::get_param_xml(
      plant_file,
      row$parameter
    )[[1]][[row$parameter]])
    values[[row$occurrence]] <- row[[value_column]]
    SticsRFiles::set_param_xml(
      file = plant_file,
      param = row$parameter,
      values = values,
      overwrite = TRUE
    )
  }
  invisible(TRUE)
}


initialize_calibration_state <- function(workspace, plan) {
  rows <- list()
  row_id <- 1L
  for (i in seq_len(nrow(plan))) {
    usms <- split_calibration_cell(plan$eligible_usms[[i]])
    parameters <- split_calibration_cell(plan$model_parameters[[i]])
    for (usm in usms) {
      state <- calibration_usm_parameter_state(
        workspace,
        usm,
        parameters
      )
      state$phase <- plan$phase[[i]]
      state$species <- plan$species[[i]]
      state$step <- plan$step[[i]]
      state$process <- plan$process[[i]]
      state$factor_name <- plan$factor_name[[i]]
      state$start_factor <- plan$start_factor[[i]]
      state$lower_factor <- plan$lower_factor[[i]]
      state$upper_factor <- plan$upper_factor[[i]]
      state$variables <- plan$variables[[i]]
      state$optimize <- plan$optimize[[i]]
      state$reason <- plan$reason[[i]]
      rows[[row_id]] <- state
      row_id <- row_id + 1L
    }
  }
  state <- do.call(rbind, rows)
  duplicate_keys <- interaction(
    state$plant_file,
    state$parameter,
    state$occurrence,
    drop = TRUE,
    lex.order = TRUE
  )
  start_factors <- split(state$start_factor, duplicate_keys)
  if (any(vapply(start_factors, function(x) length(unique(x)) > 1L, logical(1)))) {
    stop("A plant parameter has conflicting screened starting factors.")
  }
  state$screened_value <- state$original_value * state$start_factor
  write_calibration_parameter_state(workspace, state, "screened_value")
  state
}


as_calibration_factor_vector <- function(values) {
  if (is.data.frame(values)) {
    values <- unlist(values[1, , drop = TRUE], use.names = TRUE)
  }
  result <- as.numeric(values)
  names(result) <- names(values)
  result
}


calibration_stics_wrapper <- function(
  param_values = NULL,
  situation = NULL,
  model_options,
  var = NULL,
  ...
) {
  if (is.null(situation)) {
    situation <- model_options$situations
  }
  factors <- as_calibration_factor_vector(param_values)
  simulations <- setNames(vector("list", length(situation)), situation)
  error <- FALSE
  for (usm in situation) {
    state <- model_options$base_state[
      model_options$base_state$usm == usm,
      ,
      drop = FALSE
    ]
    factor_values <- vapply(state$factor_name, function(factor_name) {
      if (factor_name %in% names(factors)) factors[[factor_name]] else 1
    }, numeric(1))
    absolute_values <- state$screened_value * factor_values
    run_workspace <- file.path(model_options$stics$workspace, usm)
    plant_file <- file.path(run_workspace, "ficplt1.txt")

    # The modular executable reads the generated text plant file directly.
    # Editing it here makes each CroptimizR proposal effective and also handles
    # cultivar-specific occurrences without relying on param.sti overrides.
    plant_lines <- readLines(plant_file, warn = FALSE)
    for (i in seq_len(nrow(state))) {
      parameter_lines <- grep(
        paste0("^:{0,1}", state$parameter[[i]], "$"),
        plant_lines
      ) + 1L
      occurrence <- as.integer(state$occurrence[[i]])
      if (length(parameter_lines) < occurrence) {
        stop(
          "Cannot set ", state$parameter[[i]], " occurrence ", occurrence,
          " in ", plant_file, "."
        )
      }
      plant_lines[[parameter_lines[[occurrence]]]] <- format(
        absolute_values[[i]],
        scientific = FALSE,
        trim = TRUE,
        digits = 15
      )
    }
    writeLines(plant_lines, plant_file)
    result <- SticsOnR::stics_wrapper(
      model_options$stics,
      situation = usm,
      var = var
    )
    if (isTRUE(result$error) || is.null(result$sim_list[[usm]])) {
      error <- TRUE
    } else {
      simulations[[usm]] <- result$sim_list[[usm]]
    }
  }
  attr(simulations, "class") <- "cropr_simulation"
  list(error = error, sim_list = simulations)
}


prepare_calibration_stics_inputs <- function(
  workspace,
  destination,
  usms,
  javastics
) {
  dir.create(destination, recursive = TRUE, showWarnings = FALSE)
  SticsRFiles::gen_usms_xml2txt(
    javastics = javastics,
    workspace = workspace,
    out_dir = destination,
    usm = usms,
    stics_version = "11.0",
    verbose = FALSE,
    java_converter = FALSE
  )
  for (usm in usms) {
    SticsRFiles::gen_varmod(
      workspace = file.path(destination, usm),
      var = calibration_stics_variables(),
      force = TRUE
    )
  }
  invisible(normalizePath(destination, winslash = "/", mustWork = TRUE))
}


optimize_calibration_species <- function(
  workspace,
  plan,
  state,
  javastics,
  stics_executable,
  maxeval = 150L
) {
  optimized_plan <- plan[plan$optimize, , drop = FALSE]
  factor_results <- list()
  for (species in unique(plan$species)) {
    species_plan <- optimized_plan[
      optimized_plan$species == species,
      ,
      drop = FALSE
    ]
    species_plan <- species_plan[order(species_plan$step), , drop = FALSE]
    species_state <- state[
      state$species == species & state$optimize,
      ,
      drop = FALSE
    ]
    usms <- unique(unlist(lapply(
      species_plan$eligible_usms,
      split_calibration_cell
    )))
    scratch <- tempfile(paste0("croptimizr-", species, "-"))
    dir.create(scratch)
    on.exit(unlink(scratch, recursive = TRUE, force = TRUE), add = TRUE)
    stics_inputs <- file.path(scratch, "stics_inputs")
    prepare_calibration_stics_inputs(
      workspace,
      stics_inputs,
      usms,
      javastics
    )
    model_options <- list(
      stics = list(
        javastics = normalizePath(javastics),
        stics_exe = normalizePath(stics_executable),
        workspace = normalizePath(stics_inputs),
        parallel = FALSE,
        verbose = FALSE,
        force = TRUE
      ),
      base_state = species_state,
      situations = usms
    )
    observations <- suppressWarnings(SticsRFiles::get_obs(
      workspace = workspace,
      usm = usms,
      var = calibration_stics_variables()
    ))
    observed_variables <- unique(unlist(lapply(
      species_plan$variables,
      split_calibration_cell
    )))
    observations <- CroptimizR::filter_obs(
      observations,
      var = observed_variables,
      include = TRUE
    )
    steps <- lapply(seq_len(nrow(species_plan)), function(i) {
      list(
        major_param = species_plan$factor_name[[i]],
        obs_var = split_calibration_cell(species_plan$variables[[i]]),
        situation = split_calibration_cell(species_plan$eligible_usms[[i]])
      )
    })
    names(steps) <- paste0(species, "_", species_plan$step)
    calibration_passes <- if (identical(
      unique(species_plan$phase),
      "radiative"
    )) 2L else 1L
    factors <- setNames(rep(1, nrow(species_plan)), species_plan$factor_name)
    for (calibration_pass in seq_len(calibration_passes)) {
      parameter_info <- lapply(seq_len(nrow(species_plan)), function(i) {
        list(
          lb = species_plan$lower_factor[[i]],
          ub = species_plan$upper_factor[[i]],
          default = factors[[species_plan$factor_name[[i]]]]
        )
      })
      names(parameter_info) <- species_plan$factor_name
      set.seed(1)
      result <- CroptimizR::estim_param(
        obs_list = observations,
        model_function = calibration_stics_wrapper,
        model_options = model_options,
        # Each step targets one variable, so ordinary least squares is sufficient
        # and remains finite for species with a single observed stage.
        crit_function = CroptimizR::crit_ols,
        optim_method = "nloptr.simplex",
        optim_options = list(
          nb_rep = 5,
          maxeval = as.integer(maxeval),
          xtol_rel = 1e-4,
          ranseed = 1
        ),
        param_info = parameter_info,
        step = steps,
        var_to_simulate = observed_variables,
        out_dir = file.path(
          scratch,
          paste0("croptimizr_pass_", calibration_pass)
        ),
        info_level = 1
      )
      factors <- result$final_values[species_plan$factor_name]
      if (length(factors) != nrow(species_plan) || anyNA(factors)) {
        stop(
          "CroptimizR did not return all factors for ",
          species,
          " in pass ",
          calibration_pass,
          "."
        )
      }
    }
    factor_results[[species]] <- setNames(
      as.numeric(factors),
      paste(species, names(factors), sep = "::")
    )
  }
  factors <- do.call(c, unname(factor_results))
  state$final_factor <- 1
  optimized_rows <- state$optimize
  factor_keys <- paste(
    state$species[optimized_rows],
    state$factor_name[optimized_rows],
    sep = "::"
  )
  state$final_factor[optimized_rows] <- vapply(
    factor_keys,
    function(factor_key) factors[[factor_key]],
    numeric(1)
  )
  state$optimized_value <- state$screened_value * state$final_factor
  state$calibration_passes <- ifelse(state$phase == "radiative", 2L, 1L)
  state$lower_value <- state$screened_value * state$lower_factor
  state$upper_value <- state$screened_value * state$upper_factor
  state$at_boundary <- state$optimize & (
    abs(state$final_factor - state$lower_factor) <= 1e-6 |
      abs(state$final_factor - state$upper_factor) <= 1e-6
  )
  write_calibration_parameter_state(workspace, state, "optimized_value")
  state
}


run_calibration_phase <- function(
  phase,
  source_workspace,
  destination_workspace,
  output_file,
  javastics,
  stics_executable,
  maxeval = 150L
) {
  plan <- read_calibration_plan(phase)
  validate_calibration_plan(plan, source_workspace)
  validate_angers_management_inputs(source_workspace)
  workspace <- copy_calibration_workspace(
    source_workspace,
    destination_workspace
  )
  set_calibration_light_mode(workspace, phase)
  state <- initialize_calibration_state(workspace, plan)
  result <- optimize_calibration_species(
    workspace,
    plan,
    state,
    javastics,
    stics_executable,
    maxeval
  )
  result <- result[c(
    "phase",
    "calibration_passes",
    "species",
    "step",
    "process",
    "factor_name",
    "usm",
    "plant_file",
    "parameter",
    "occurrence",
    "original_value",
    "start_factor",
    "screened_value",
    "lower_factor",
    "lower_value",
    "final_factor",
    "optimized_value",
    "upper_factor",
    "upper_value",
    "at_boundary",
    "variables",
    "optimize",
    "reason"
  )]
  dir.create(dirname(output_file), recursive = TRUE, showWarnings = FALSE)
  write.csv(result, output_file, row.names = FALSE)
  invisible(result)
}


gg_circle <- function(r, xc, yc, color = "black", fill = NA, ...) {
  x <- xc + r * cos(seq(0, pi, length.out = 100))
  ymax <- yc + r * sin(seq(0, pi, length.out = 100))
  ymin <- yc + r * sin(seq(0, -pi, length.out = 100))
  annotate(
    "ribbon",
    x = x,
    ymin = ymin,
    ymax = ymax,
    color = color,
    fill = fill,
    ...
  )
}
