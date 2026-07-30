upgrade_v85_to_v10 <- function(workspace_v85, workspace_v10) {
  print(paste("Upgrading workspace from V8.5 to V10.0:", workspace_v85))
  dir_path_9_2 <- get_examples_path(file_type = "xml", stics_version = "V9.2")
  # Sta file
  file_v8.5_sta <- list.files(
    workspace_v85,
    pattern = "sta.xml",
    full.names = TRUE
  )
  upgrade_sta_xml(
    file_v8.5_sta,
    workspace_v10,
    file.path(dir_path_9_2, "param_gen.xml"),
    # stics_version = "V9.2",
    # target_version = "V10.0",
    overwrite = TRUE
  )

  # V8.5 didn't have boundaries for aangst parameter, so we need to add them:
  upgrade_aangst <- function(file) {
    xml_doc <- SticsRFiles:::get_xml_doc(file)
    # Add aangst bounds
    aangst_path <- SticsRFiles:::get_param_type(xml_doc, param_name = "aangst")
    attrs_new <- c(format = "real", max = "1.0", min = "1.0E-4")
    SticsRFiles:::add_attrs(
      xml_doc,
      path = aangst_path$xpath,
      named_vector = attrs_new
    )
    SticsRFiles:::write_xml_file(xml_doc, file, overwrite = TRUE)
    XML::free(xml_doc@content)
  }

  upgrade_aangst(file.path(workspace_v10, basename(file_v8.5_sta)))

  # Tec files
  file_v8.5_tec <- list.files(
    workspace_v85,
    pattern = "tec.xml",
    full.names = TRUE
  )
  if (length(file_v8.5_tec) == 1) {
    file_v8.5_tec <- c(file_v8.5_tec)
  }
  lapply(file_v8.5_tec, function(file) {
    upgrade_tec_xml(
      file = file,
      out_dir = workspace_v10,
      param_newform_file = file.path(dir_path_9_2, "param_newform.xml"),
      param_gen_file = file.path(dir_path_9_2, "param_gen.xml"),
      overwrite = TRUE
    )

    # Fix stage_start_irrigauto and stage_end_irrigauto to be character instead of integer
    fix_irrigauto_stages(file.path(workspace_v10, basename(file)))
  })

  # Ini files
  file_v8.5_ini <- list.files(
    workspace_v85,
    pattern = "ini.xml",
    full.names = TRUE
  )
  lapply(file_v8.5_ini, function(file) {
    upgrade_ini_xml(
      file,
      workspace_v10,
      file.path(dir_path_9_2, "param_gen.xml"),
      # stics_version = "V9.2",
      # target_version = "V10.0",
      overwrite = TRUE
    )

    # Fix parameter order: magrain0 should come after lai0
    fix_ini_parameter_order(file.path(workspace_v10, basename(file)))
  })

  # Sols files
  file_v8.5_sols <- list.files(
    workspace_v85,
    pattern = "sols.xml",
    full.names = TRUE
  )
  upgrade_sols_xml(
    file = file_v8.5_sols[1],
    out_dir = workspace_v10,
    param_gen_file = file.path(dir_path_9_2, "param_gen.xml"),
    # check_version = FALSE,
    overwrite = TRUE
  )

  # Usms files
  file_v8.5_usms <- list.files(
    workspace_v85,
    pattern = "usms.xml",
    full.names = TRUE
  )
  upgrade_usms_xml(
    file = file_v8.5_usms[1],
    out_dir = workspace_v10,
    param_gen_file = file.path(dir_path_9_2, "param_gen.xml"),
    # check_version = FALSE,
    overwrite = TRUE
  )

  # Obs files:
  file_v8.5_obs <- list.files(
    workspace_v85,
    pattern = ".obs",
    full.names = TRUE
  )
  file.copy(
    from = file_v8.5_obs,
    to = file.path(workspace_v10, basename(file_v8.5_obs)),
    overwrite = TRUE
  )

  # Plant files:
  file_v8.5_plant <- list.files(
    file.path(workspace_v85, "plant"),
    pattern = ".xml",
    full.names = TRUE
  )

  lapply(file_v8.5_plant, function(file) {
    # Use the standard conversion from SticsRFiles that applies changes from v9 to v10:
    upgrade_plt_xml(
      file,
      file.path(workspace_v10, "plant"),
      param_newform_file = file.path(dir_path_9_2, "param_newform.xml"),
      param_gen_file = file.path(dir_path_9_2, "param_gen.xml"),
      # stics_version = "V9.2",
      # check_version = TRUE,
      overwrite = TRUE
    )

    # Further upgrade from v8.5 to v9 structure (other parameters changes):
    upgrade_plant_v85_to_v9(file.path(workspace_v10, "plant", basename(file)))
  })

  # Climate files:
  file_v8.5_clim <- list.files(
    workspace_v85,
    pattern = ".[0-9]{4}$",
    full.names = TRUE,
    recursive = TRUE
  )
  file.copy(
    from = file_v8.5_clim,
    to = file.path(workspace_v10, basename(file_v8.5_clim)),
    overwrite = TRUE
  )

  # lai files:
  file_v8.5_lai <- list.files(
    workspace_v85,
    pattern = ".lai$",
    full.names = TRUE,
    recursive = TRUE
  )
  file.copy(
    from = file_v8.5_lai,
    to = file.path(workspace_v10, basename(file_v8.5_lai)),
    overwrite = TRUE
  )
}
