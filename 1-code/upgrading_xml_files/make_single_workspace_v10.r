single_workspace_from_folders <- function(
  workspace_v10_per_usm,
  workspace_v10_single,
  usm_folder_rename,
  usm_rename,
  tec_file_rename,
  ini_files_rename,
  soil_rename,
  plant_file_rename
) {
  dir.create(workspace_v10_single, showWarnings = FALSE, recursive = TRUE)

  all_files_per_usm <- list.files(
    workspace_v10_per_usm,
    full.names = TRUE,
    recursive = TRUE
  )

  files_sta <- all_files_per_usm[grep("sta.xml$", all_files_per_usm)]
  # For station files, we have the same station in different files... We take only one and update the values in the usms.xml accordingly:
  files_auzeville_idx <- grep("auzevi", files_sta, ignore.case = TRUE)
  sta_auzeville <- files_sta[grep("auzevilj_sta.xml", files_sta)[1]] # We keep this one because it exists in SMS with the same name.
  files_sta <- files_sta[-files_auzeville_idx]
  files_anger_idx <- grep("angers", files_sta, ignore.case = TRUE)
  file_anger <- files_sta[1]
  files_sta <- files_sta[-files_anger_idx]
  if (length(files_sta) > 0) {
    stop("There are unhandled station files!")
  }

  file.copy(
    sta_auzeville,
    file.path(workspace_v10_single, basename(sta_auzeville)),
    overwrite = TRUE
  )
  file.copy(
    file_anger,
    file.path(workspace_v10_single, basename(file_anger)),
    overwrite = TRUE
  )

  # usms files:
  usms_files_per_usm <- all_files_per_usm[grep("usms.xml$", all_files_per_usm)]
  # Merge all usms.xml into a single one, by copying the first file, and then adding the "usm" nodes (and children) from the other files into it:
  file_usms_single <- file.path(workspace_v10_single, "usms.xml")

  # Making the new usms.xml file:
  parent_usms_xml <- SticsRFiles:::get_xml_doc(usms_files_per_usm[1])
  for (i in seq_along(usms_files_per_usm)) {
    # file = usms_files_per_usm[2]
    if (i == 1) {
      xml_doc_usm <- parent_usms_xml
    } else {
      xml_doc_usm <- SticsRFiles:::get_xml_doc(usms_files_per_usm[i])
    }
    xml_doc_usm <- update_station(xml_doc_usm, "auzevi", "auzevilj_sta.xml")

    if (i > 1) {
      usm_nodes <- SticsRFiles:::get_nodes(xml_doc_usm, "/usms/usm")
      lapply(usm_nodes, function(usm_node) {
        XML::addChildren(
          XML::xmlRoot(parent_usms_xml@content),
          XML::xmlClone(usm_node)
        )
      })
    }
  }
  SticsRFiles:::write_xml_file(
    parent_usms_xml,
    file_usms_single,
    overwrite = TRUE
  )
  XML::free(parent_usms_xml@content)

  # Opening the usms.xml to update the usm names and obs file names accordingly:
  usms_xml_doc <- SticsRFiles:::get_xml_doc(file_usms_single)

  # Observation files:
  obs_per_usm <- all_files_per_usm[grep(".obs$", all_files_per_usm)]
  # Rename the obs files accordingly to the usm renaming (for sole crop obs file name == usm name + .obs, for intercrop obs file name == usm name +p.obs for principal and a.obs for associated):

  # Track matched and unmatched obs files
  matched_obs_files <- character()
  unmatched_obs_files <- character()

  for (obs_file in obs_per_usm) {
    # obs_file = obs_per_usm[1]
    usm_dir <- dirname(obs_file)
    usm_name <- basename(usm_dir)
    new_usm_name <- usm_folder_rename[[usm_name]]
    if (is.null(new_usm_name)) {
      stop(paste("No renaming found for usm:", usm_name))
    }

    obs_file_basename <- basename(obs_file)

    # Determine the obs file type and new name
    if (grepl("p\\.obs$", obs_file_basename)) {
      obs_type <- "p"
      new_obs_file_name <- paste0(new_usm_name, "p.obs")
    } else if (grepl("a\\.obs$", obs_file_basename)) {
      obs_type <- "a"
      new_obs_file_name <- paste0(new_usm_name, "a.obs")
    } else if (grepl("\\.obs$", obs_file_basename)) {
      obs_type <- "sole"
      new_obs_file_name <- paste0(new_usm_name, ".obs")
    } else {
      stop(paste("Unexpected obs file name:", obs_file_basename))
    }

    # Copy the obs file
    file.copy(
      obs_file,
      file.path(workspace_v10_single, new_obs_file_name),
      overwrite = TRUE
    )

    # Update the usms.xml file with the obs file name
    usm_nodes <- SticsRFiles:::get_nodes(usms_xml_doc, "/usms/usm")
    obs_matched <- FALSE
    for (usm_node in usm_nodes) {
      # usm_node = usm_nodes[[1]]
      usm_nom <- XML::xmlAttrs(usm_node)["nom"]

      # Check if this usm matches the current obs file's usm
      if (grepl(paste0("^", usm_nom, "[ap]?\\.obs$"), obs_file_basename)) {
        obs_matched <- TRUE
        # Get all plante nodes within this usm
        plante_nodes <- XML::getNodeSet(usm_node, "./plante")

        if (obs_type == "sole") {
          # For sole crops, set the obs file in the unique plante node
          if (length(plante_nodes) > 0) {
            node_fobs <- XML::getNodeSet(plante_nodes[[1]], "./fobs")[[1]]
            XML::xmlValue(node_fobs) <- new_obs_file_name
          }
        } else if (obs_type == "p") {
          # For principal crop (dominance=1), set the obs file
          for (plante_node in plante_nodes) {
            dominance <- XML::xmlAttrs(plante_node)["dominance"]
            if (dominance == "1") {
              node_fobs <- XML::getNodeSet(plante_node, "./fobs")[[1]]
              XML::xmlValue(node_fobs) <- new_obs_file_name
            }
          }
        } else if (obs_type == "a") {
          # For associated crop (dominance=2), set the obs file
          for (plante_node in plante_nodes) {
            dominance <- XML::xmlAttrs(plante_node)["dominance"]
            if (dominance == "2") {
              node_fobs <- XML::getNodeSet(plante_node, "./fobs")[[1]]
              XML::xmlValue(node_fobs) <- new_obs_file_name
            }
          }
        }
      }
    }

    if (obs_matched) {
      matched_obs_files <- c(matched_obs_files, obs_file_basename)
    } else {
      unmatched_obs_files <- c(
        unmatched_obs_files,
        paste0(usm_name, " -> ", obs_file_basename)
      )
    }
  }

  # Check for USMs without obs files
  usm_nodes <- SticsRFiles:::get_nodes(usms_xml_doc, "/usms/usm")
  usms_without_obs <- character()
  for (usm_node in usm_nodes) {
    usm_nom <- XML::xmlAttrs(usm_node)["nom"]
    plante_nodes <- XML::getNodeSet(usm_node, "./plante")
    has_obs <- FALSE

    for (plante_node in plante_nodes) {
      node_fobs <- XML::getNodeSet(plante_node, "./fobs")
      if (length(node_fobs) > 0) {
        fobs_value <- XML::xmlValue(node_fobs[[1]])
        if (fobs_value != "null") {
          has_obs <- TRUE
          break
        }
      }
    }

    if (!has_obs) {
      usms_without_obs <- c(usms_without_obs, usm_nom)
    }
  }

  usms_without_obs
  # Should be the "self-intercrop" usms (no obs files)

  # Report issues
  if (length(unmatched_obs_files) > 0) {
    warning(
      "The following obs files could not be associated with a USM in usms.xml:"
    )
    print(unmatched_obs_files)
    for (unmatched in unmatched_obs_files) {
      print(paste("  -", unmatched))
    }
  }
  # Should be "Auzeville-Pea-2012-SC -> SC_Pea_2012-2013_N1_D0.5.obs" and "Auzeville-Pea-SC -> SC_Pea_2005-2006_N0_D0.5.obs"

  # Write the updated usms.xml file
  SticsRFiles:::write_xml_file(usms_xml_doc, file_usms_single, overwrite = TRUE)

  # Tec files:
  tec_files_per_usm <- all_files_per_usm[grep("tec.xml$", all_files_per_usm)]

  # tec_files_per_usm[duplicated(basename(tec_files_per_usm))]
  # file.copy(tec_files_per_usm, file.path(workspace_v10_single, basename(tec_files_per_usm)), overwrite = TRUE)
  for (tec_file in tec_files_per_usm) {
    # tec_file = tec_files_per_usm[1]
    tec_file_basename <- basename(tec_file)
    new_tec_file_name <- tec_file_rename[[tec_file_basename]]
    if (is.null(new_tec_file_name)) {
      stop(paste("No renaming found for tec file:", tec_file_basename))
    }
    file.copy(
      tec_file,
      file.path(workspace_v10_single, new_tec_file_name),
      overwrite = TRUE
    )
  }

  # Update the usms.xml file to point to the new tec file names:
  usm_nodes <- SticsRFiles:::get_nodes(usms_xml_doc, "/usms/usm")
  for (usm_node in usm_nodes) {
    # usm_node = usm_nodes[[1]]
    usm_name <- XML::xmlAttrs(usm_node)["nom"]
    plante_nodes <- XML::getNodeSet(usm_node, "./plante")
    nbplantes <- XML::getNodeSet(usm_node, "./nbplantes")[[1]]
    nbplantes_value <- as.integer(XML::xmlValue(nbplantes))
    i <- 1
    for (plante_node in plante_nodes) {
      # plante_node = plante_nodes[[1]]
      if (i <= nbplantes_value) {
        node_tec <- XML::getNodeSet(plante_node, "./ftec")[[1]]
        tec_value <- XML::xmlValue(node_tec)
        new_tec_file_name <- tec_file_rename[[tec_value]]

        if (is.null(new_tec_file_name)) {
          stop(paste(
            "No renaming found for tec file in usm:",
            usm_name,
            "tec:",
            tec_value
          ))
        }

        XML::xmlValue(node_tec) <- new_tec_file_name
      }
      i <- i + 1
    }
  }
  # Write the updated usms.xml file again
  SticsRFiles:::write_xml_file(usms_xml_doc, file_usms_single, overwrite = TRUE)

  # ini files:
  ini_files_per_usm <- all_files_per_usm[grep("ini.xml$", all_files_per_usm)]
  # Auzeville_wfb usms have the same name for the ini files between sole and intercrops, but the nbplants parameter is different.
  # We need to rename the ini files for intercrops before copying them to the single workspace:
  ini_auzeville_wfb_idx <- grep(
    "Auzeville_wfb.*IC$",
    basename(dirname(ini_files_per_usm))
  )

  for (i in ini_auzeville_wfb_idx) {
    # i = ini_auzeville_wfb_idx[1]
    ini_file <- ini_files_per_usm[i]
    new_ini_file_name <- gsub("ini.xml", "IC_ini.xml", basename(ini_file))
    new_ini_file_path <- file.path(dirname(ini_file), new_ini_file_name)
    file.rename(ini_file, new_ini_file_path)

    usm_name_orig <- get_usms_list(file.path(dirname(ini_file), "usms.xml"))

    # We also need to update the usms.xml file to point to the new ini file name:
    usm_nodes <- SticsRFiles:::get_nodes(usms_xml_doc, "/usms/usm")
    for (usm_node in usm_nodes) {
      # usm_node = usm_nodes[[25]]
      usm_name <- XML::xmlAttrs(usm_node)["nom"]
      if (usm_name %in% usm_name_orig) {
        # This is one of the usms to update
        node_ini <- XML::getNodeSet(usm_node, "./finit")[[1]]
        XML::xmlValue(node_ini) <- new_ini_file_name
      }
    }
    SticsRFiles:::write_xml_file(
      usms_xml_doc,
      file_usms_single,
      overwrite = TRUE
    )
  }

  for (ini_file in ini_files_per_usm) {
    # ini_file = ini_files_per_usm[1]
    ini_file_basename <- basename(ini_file)
    new_ini_file_name <- ini_files_rename[[ini_file_basename]]
    if (is.null(new_ini_file_name)) {
      stop(paste("No renaming found for ini file:", ini_file_basename))
    }
    file.copy(
      ini_file,
      file.path(workspace_v10_single, new_ini_file_name),
      overwrite = TRUE
    )

    # Update the usms.xml file to point to the new ini file name:
    usm_nodes <- SticsRFiles:::get_nodes(usms_xml_doc, "/usms/usm")
    for (usm_node in usm_nodes) {
      # usm_node = usm_nodes[[1]]
      usm_name <- XML::xmlAttrs(usm_node)["nom"]
      ini_value <- XML::xmlValue(XML::getNodeSet(usm_node, "./finit")[[1]])
      if (ini_value == ini_file_basename) {
        # This is one of the usms to update
        node_ini <- XML::getNodeSet(usm_node, "./finit")[[1]]
        XML::xmlValue(node_ini) <- new_ini_file_name
      }
    }
  }
  # Write the updated usms.xml file again
  SticsRFiles:::write_xml_file(usms_xml_doc, file_usms_single, overwrite = TRUE)

  # Sols files:
  sols_files_per_usm <- all_files_per_usm[grep("sols.xml$", all_files_per_usm)]

  # Getting existing soil names (for inspection):
  all_soils <- lapply(sols_files_per_usm, function(file) {
    # file = sols_files_per_usm[1]
    parent_sols_xml <- SticsRFiles:::get_xml_doc(file)
    existing_soil_names <- sapply(
      XML::getNodeSet(parent_sols_xml@content, "/sols/sol"),
      function(sol_node) {
        XML::xmlAttrs(sol_node)["nom"]
      }
    )
    XML::free(parent_sols_xml@content)
    return(existing_soil_names)
  })
  # Merge all soil names:
  # all_soil_names <- unique(unlist(all_soils))

  # Merge the sols.xml files into a single one, by copying the first file, and then adding the "sol" nodes (and children) from the other files into it.
  # Also, we need to make sure that there are no duplicated soil names, and also we rename the soil name in the sols.xml and their reference in the usms.xml
  file_sols_single <- file.path(workspace_v10_single, "sols.xml")
  parent_sols_xml <- SticsRFiles:::get_xml_doc(sols_files_per_usm[1])
  # existing_soil_names <- sapply(XML::getNodeSet(parent_sols_xml@content, "/sols/sol"), function(sol_node) {
  #   XML::xmlAttrs(sol_node)["nom"]
  # })

  existing_soil_names <- c()

  for (i in seq_along(sols_files_per_usm)) {
    # i = 1 file = sols_files_per_usm[1]
    if (i == 1) {
      xml_doc_sol <- parent_sols_xml
    } else {
      xml_doc_sol <- SticsRFiles:::get_xml_doc(sols_files_per_usm[i])
    }
    sol_nodes <- SticsRFiles:::get_nodes(xml_doc_sol, "/sols/sol")
    lapply(sol_nodes, function(sol_node) {
      # sol_node = sol_nodes[[1]]
      soil_name <- XML::xmlAttrs(sol_node)["nom"]
      new_soil_name <- soil_rename[[soil_name]]
      merged_soil_name <- if (is.null(new_soil_name)) {
        soil_name
      } else {
        new_soil_name
      }
      if (!(merged_soil_name %in% existing_soil_names)) {
        # Rename soil if needed:
        if (!is.null(new_soil_name)) {
          XML::xmlAttrs(sol_node)["nom"] <- new_soil_name
          # Also need to update the usms.xml file accordingly:
          usm_nodes <- SticsRFiles:::get_nodes(usms_xml_doc, "/usms/usm")
          for (usm_node in usm_nodes) {
            # usm_node = usm_nodes[[1]]
            node_sol <- XML::getNodeSet(usm_node, "./nomsol")[[1]]
            sol_value <- XML::xmlValue(node_sol)
            if (sol_value == soil_name) {
              XML::xmlValue(node_sol) <- new_soil_name
            }
          }
        }
        if (i > 1) {
          # Adding the soil if not on the parent xml:
          XML::addChildren(
            XML::xmlRoot(parent_sols_xml@content),
            XML::xmlClone(sol_node)
          )
        }
        existing_soil_names <<- c(
          existing_soil_names,
          merged_soil_name
        )
      }
    })
  }
  SticsRFiles:::write_xml_file(
    parent_sols_xml,
    file_sols_single,
    overwrite = TRUE
  )
  XML::free(parent_sols_xml@content)
  # Write the updated usms.xml file again
  SticsRFiles:::write_xml_file(usms_xml_doc, file_usms_single, overwrite = TRUE)

  # Climate files:
  clim_files_per_usm <- all_files_per_usm[grep(".[0-9]{4}$", all_files_per_usm)]
  # Note that climate files are duplicated for usms that share the same climate.
  # There are also some duplicates that have different names but with the ~same content (same location). We identify them and keep only one copy.
  # These duplicates are "auzevilj.year", "AuzevilleJ.year" and "Climat_Auzeville.year" for some years.
  # We keep the auzevilj.year files (they already exist in SMS) and remove the other duplicates for the same years, and rename the other years in the same format too.
  # Note that we also must update the usms.xml file accordingly.
  angers_climate_files <- clim_files_per_usm[grep(
    "angers",
    basename(clim_files_per_usm),
    ignore.case = TRUE
  )]
  angers_climate_files <- angers_climate_files[
    !duplicated(basename(angers_climate_files))
  ]
  file.copy(
    angers_climate_files,
    file.path(workspace_v10_single, basename(angers_climate_files)),
    overwrite = TRUE
  )

  auz_climate_files <- grep(
    "auzevil",
    basename(clim_files_per_usm),
    ignore.case = TRUE,
    value = TRUE
  )
  auz_climate_years <- gsub(
    ".*\\.([0-9]{4})$",
    "\\1",
    basename(auz_climate_files)
  )

  # Make a list mapping years to files:
  year_file_map <- sapply(auz_climate_years, function(year) {
    # year = auz_climate_years[1]
    files_for_year <- clim_files_per_usm[grep(
      paste0("^(auzevilj|Auzevillej|Climat_Auzeville)\\.", year, "$"),
      basename(clim_files_per_usm),
      ignore.case = TRUE
    )]
    files_for_year
  })

  chosen_year_file_map <- sapply(unique(auz_climate_years), function(year) {
    # year = auz_climate_years[3]
    files_for_year <- year_file_map[[year]]
    ref_file <- files_for_year[grep("auzevilj", basename(files_for_year))]
    if (length(ref_file) > 0) {
      ref_file <- ref_file[1]
    } else {
      ref_file <- files_for_year[grep(
        "Climat_Auzeville",
        basename(files_for_year)
      )]
      if (length(ref_file) > 0) {
        ref_file <- ref_file[1]
      } else {
        ref_file <- files_for_year[1]
      }
    }
    ref_file
  })

  file.copy(
    chosen_year_file_map,
    file.path(
      workspace_v10_single,
      paste0("auzevilj.", names(chosen_year_file_map))
    ),
    overwrite = TRUE
  )

  # Update the usms.xml file accordingly:
  usm_nodes <- SticsRFiles:::get_nodes(usms_xml_doc, "/usms/usm")
  for (usm_node in usm_nodes) {
    # usm_node = usm_nodes[[1]]
    node_clim <- XML::getNodeSet(usm_node, "./fclim1")[[1]]
    clim_file <- XML::xmlValue(node_clim)
    # If its a climate from auzeville, rename it to Climat_Auzeville.year:
    if (grepl("^(auzevilj|Auzevillej|Climat_Auzeville)", clim_file)) {
      clim_year <- gsub(".*\\.([0-9]{4})$", "\\1", clim_file)
      XML::xmlValue(node_clim) <- paste0("auzevilj.", clim_year)
    }

    node_clim <- XML::getNodeSet(usm_node, "./fclim2")[[1]]
    clim_file <- XML::xmlValue(node_clim)
    # If its a climate from auzeville, rename it to Climat_Auzeville.year:
    if (grepl("^(auzevilj|Auzevillej|Climat_Auzeville)", clim_file)) {
      clim_year <- gsub(".*\\.([0-9]{4})$", "\\1", clim_file)
      XML::xmlValue(node_clim) <- paste0("auzevilj.", clim_year)
    }
  }
  SticsRFiles:::write_xml_file(usms_xml_doc, file_usms_single, overwrite = TRUE)

  # plant files:
  plant_files <- all_files_per_usm[grep("_plt.xml$", all_files_per_usm)]
  #plant_files <- plant_files[!duplicated(basename(plant_files))]
  dir.create(file.path(workspace_v10_single, "plant"))

  for (plant_file in plant_files) {
    # plant_file = plant_files[5]
    usm_path <- dirname(dirname(plant_file))
    usms_this_plant <- get_usms_list(file.path(usm_path, "usms.xml"))
    # usms_this_plant <- sapply(usms_this_plant, function(usm) {
    #   usm_rename[[usm]]
    # })
    climate_files <- grep(
      ".*\\.([0-9]{4})$",
      list.files(usm_path),
      ignore.case = TRUE,
      value = TRUE
    )
    climate_files_years <- gsub(
      ".*\\.([0-9]{4})$",
      "\\1",
      basename(climate_files)
    )
    year <- min(as.integer(climate_files_years))

    plant_file_basename <- basename(plant_file)
    new_plant_file_name <- plant_file_rename[[plant_file_basename]]
    if (is.list(new_plant_file_name)) {
      # Need to determine which year to use:
      if (year == 2005) {
        new_plant_file_name <- new_plant_file_name[["2005"]]
      } else if (year == 2012) {
        new_plant_file_name <- new_plant_file_name[["2012"]]
      } else {
        stop(paste("Cannot determine year for plant file:", plant_file))
      }
    }
    file.copy(
      plant_file,
      file.path(workspace_v10_single, "plant", new_plant_file_name),
      overwrite = TRUE
    )

    # Update the usms.xml file to point to the new plant file name:
    # 1. Find the usms in the xml that use this plant file (based on usms_this_plant):
    # usm_nodes <- SticsRFiles:::get_nodes(usms_xml_doc, "/usms/usm")
    for (usm_node in usm_nodes) {
      # usm_node = usm_nodes[[3]]
      this_usm_name <- XML::xmlAttrs(usm_node)["nom"]
      if (this_usm_name %in% usms_this_plant) {
        # This usm uses this plant file
        plante_nodes <- XML::getNodeSet(usm_node, "./plante")
        for (plante_node in plante_nodes) {
          # plante_node = plante_nodes[[1]]
          node_plant <- XML::getNodeSet(plante_node, "./fplt")[[1]]
          plant_value <- XML::xmlValue(node_plant)
          if (plant_value == plant_file_basename) {
            XML::xmlValue(node_plant) <- new_plant_file_name
          }
        }
      }
    }
  }
  # Write the updated usms.xml file again
  SticsRFiles:::write_xml_file(usms_xml_doc, file_usms_single, overwrite = TRUE)

  # Update usm names in the usms.xml file according to the usm_rename list:
  usm_nodes <- SticsRFiles:::get_nodes(usms_xml_doc, "/usms/usm")
  for (usm_node in usm_nodes) {
    # usm_node = usm_nodes[[3]]
    usm_name <- XML::xmlAttrs(usm_node)["nom"]
    new_usm_name <- usm_rename[[usm_name]]
    if (is.null(new_usm_name)) {
      stop(paste("No renaming found for usm:", usm_name))
    }
    XML::xmlAttrs(usm_node)["nom"] <- new_usm_name
  }
  # Write the updated usms.xml file again
  SticsRFiles:::write_xml_file(usms_xml_doc, file_usms_single, overwrite = TRUE)
  XML::free(usms_xml_doc@content)

  print("Single workspace creation completed.")

  return(invisible(NULL))
}

update_station <- function(xml_doc, grep_string, new_name) {
  usm_nodes <- SticsRFiles:::get_nodes(xml_doc, "/usms/usm")
  for (usm_node in usm_nodes) {
    # usm_node = usm_nodes[[1]]
    node_station <- XML::getNodeSet(usm_node, "./fstation")[[1]]
    station <- XML::xmlValue(node_station)

    if (grepl(grep_string, station, ignore.case = TRUE)) {
      XML::xmlValue(node_station) <- new_name
    }
  }

  return(xml_doc)
}
