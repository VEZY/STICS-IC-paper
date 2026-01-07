library("SticsRFiles")
library("XML")

source("1-code/upgrading_xml_files/upgrade_plant_v85_to_v9.R")
source("1-code/upgrading_xml_files/upgrade_tec.r")
source("1-code/upgrading_xml_files/upgrade_ini.r")

upgrade_v85_to_v10 <- function(workspace_v85, workspace_v10) {
  print(paste("Upgrading workspace from V8.5 to V10.0:", workspace_v85))
  dir_path_9_2 <- get_examples_path(file_type = "xml", stics_version = "V9.2")
  # Sta file
  file_v8.5_sta <- list.files(workspace_v85, pattern = "sta.xml", full.names = TRUE)
  upgrade_sta_xml(
    file_v8.5_sta,
    workspace_v10,
    file.path(dir_path_9_2, "param_gen.xml"),
    stics_version = "V9.2",
    target_version = "V10.0",
    overwrite = TRUE,
  )

  # V8.5 didn't have boundaries for aangst parameter, so we need to add them:
  upgrade_aangst <- function(file) {
    xml_doc <- SticsRFiles:::get_xml_doc(file)
    # Add aangst bounds
    aangst_path <- SticsRFiles:::get_param_type(xml_doc, param_name = "aangst")
    attrs_new <- c(format = "real", max = "1.0", min = "1.0E-4")
    SticsRFiles:::add_attrs(xml_doc, path = aangst_path$xpath, named_vector = attrs_new)
    SticsRFiles:::write_xml_file(xml_doc, file, overwrite = TRUE)
    XML::free(xml_doc@content)
  }

  upgrade_aangst(file.path(workspace_v10, basename(file_v8.5_sta)))

  # Tec files
  file_v8.5_tec <- list.files(workspace_v85, pattern = "tec.xml", full.names = TRUE)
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
  file_v8.5_ini <- list.files(workspace_v85, pattern = "ini.xml", full.names = TRUE)
  lapply(file_v8.5_ini, function(file) {
    upgrade_ini_xml(
      file,
      workspace_v10,
      file.path(dir_path_9_2, "param_gen.xml"),
      stics_version = "V9.2",
      target_version = "V10.0",
      overwrite = TRUE,
    )

    # Fix parameter order: magrain0 should come after lai0
    fix_ini_parameter_order(file.path(workspace_v10, basename(file)))
  })

  # Sols files
  file_v8.5_sols <- list.files(workspace_v85, pattern = "sols.xml", full.names = TRUE)
  upgrade_sols_xml(
    file = file_v8.5_sols[1],
    out_dir = workspace_v10,
    param_gen_file = file.path(dir_path_9_2, "param_gen.xml"),
    check_version = FALSE,
    overwrite = TRUE,
  )

  # Usms files
  file_v8.5_usms <- list.files(workspace_v85, pattern = "usms.xml", full.names = TRUE)
  upgrade_usms_xml(
    file = file_v8.5_usms[1],
    out_dir = workspace_v10,
    param_gen_file = file.path(dir_path_9_2, "param_gen.xml"),
    check_version = FALSE,
    overwrite = TRUE,
  )

  # Obs files:
  file_v8.5_obs <- list.files(workspace_v85, pattern = ".obs", full.names = TRUE)
  file.copy(
    from = file_v8.5_obs,
    to = file.path(workspace_v10, basename(file_v8.5_obs)),
    overwrite = TRUE
  )

  # Plant files:
  file_v8.5_plant <- list.files(file.path(workspace_v85, "plant"), pattern = ".xml", full.names = TRUE)

  lapply(file_v8.5_plant, function(file) {
    # Use the standard conversion from SticsRFiles that applies changes from v9 to v10:
    upgrade_plt_xml(
      file,
      file.path(workspace_v10, "plant"),
      param_newform_file = file.path(dir_path_9_2, "param_newform.xml"),
      param_gen_file = file.path(dir_path_9_2, "param_gen.xml"),
      stics_version = "V9.2",
      check_version = TRUE,
      overwrite = TRUE,
    )

    # Further upgrade from v8.5 to v9 structure (other parameters changes):
    upgrade_plant_v85_to_v9(file.path(workspace_v10, "plant", basename(file)))
  })

  # Climate files:
  file_v8.5_clim <- list.files(workspace_v85, pattern = ".[0-9]{4}$", full.names = TRUE, recursive = TRUE)
  file.copy(
    from = file_v8.5_clim,
    to = file.path(workspace_v10, basename(file_v8.5_clim)),
    overwrite = TRUE
  )

  # lai files:
  file_v8.5_lai <- list.files(workspace_v85, pattern = ".lai$", full.names = TRUE, recursive = TRUE)
  file.copy(
    from = file_v8.5_lai,
    to = file.path(workspace_v10, basename(file_v8.5_lai)),
    overwrite = TRUE
  )
}

workspace_v85 <- "0-data/usms-optim-radiative"
workspace_v10 <- "0-data/usms-optim-radiative_v10"
workspace_v10_per_usm <- file.path(workspace_v10, "per_usm")
workspace_v10_single <- file.path(workspace_v10, "single_workspace")
workspace_v10_single_standard_plants <- file.path(workspace_v10, "single_workspace_standard_plants")

all_usms <- list.files(workspace_v85)
lapply(all_usms, function(usm) {
  workspace_v85 <- file.path(workspace_v85, usm)
  workspace_v10 <- file.path(workspace_v10_per_usm, usm)
  dir.create(workspace_v10, recursive = TRUE, showWarnings = FALSE)
  upgrade_v85_to_v10(workspace_v85, workspace_v10)
})

all_usms_v10 <- list.files(workspace_v10_per_usm)
length(all_usms_v10) == length(all_usms)

# Making a single workspace out of all upgraded usms:
all_files_per_usm <- list.files(workspace_v10_per_usm, full.names = TRUE, recursive = TRUE)

# Observation files:
obs_per_usm <- all_files_per_usm[grep(".obs$", all_files_per_usm)]
file.copy(obs_per_usm, file.path(workspace_v10_single, basename(obs_per_usm)), overwrite = TRUE)

files_sta <- all_files_per_usm[grep("sta.xml$", all_files_per_usm)]
# For station files, we have the same station in different files... We take only one and update the values in the usms.xml accordingly:
files_auzeville_idx <- grep("auzevi", files_sta, ignore.case = TRUE)
sta_auzeville <- files_sta[grep("Station_Auzeville_sta.xml", files_sta)[1]]
files_sta <- files_sta[-files_auzeville_idx]
files_anger_idx <- grep("angers", files_sta, ignore.case = TRUE)
files_anger <- files_sta[files_anger_idx]
file_anger <- files_sta[1]
files_sta <- files_sta[-files_anger_idx]
if (length(files_sta) > 0) {
  stop("There are unhandled station files!")
}

dir.create(workspace_v10_single)
file.copy(sta_auzeville, file.path(workspace_v10_single, basename(sta_auzeville)), overwrite = TRUE)
file.copy(file_anger, file.path(workspace_v10_single, basename(file_anger)), overwrite = TRUE)

# usms files:
usms_files_per_usm <- all_files_per_usm[grep("usms.xml$", all_files_per_usm)]
# Merge all usms.xml into a single one, by copying the first file, and then adding the "usm" nodes (and children) from the other files into it:
file_usms_single <- file.path(workspace_v10_single, "usms.xml")

update_station <- function(xml_doc, grep_string, new_name) {
  usm_nodes <- SticsRFiles:::get_nodes(xml_doc, "/usms/usm")
  for (usm_node in usm_nodes) { # usm_node = usm_nodes[[1]]
    node_station <- XML::getNodeSet(usm_node, "./fstation")[[1]]
    station <- XML::xmlValue(node_station)

    if (grepl(grep_string, station, ignore.case = TRUE)) {
      XML::xmlValue(node_station) <- new_name
    }
  }

  return(xml_doc)
}

parent_usms_xml <- SticsRFiles:::get_xml_doc(usms_files_per_usm[1])
for (i in seq_along(usms_files_per_usm)) { # file = usms_files_per_usm[2]
  if (i == 1) {
    xml_doc_usm <- parent_usms_xml
  } else {
    xml_doc_usm <- SticsRFiles:::get_xml_doc(usms_files_per_usm[i])
  }
  xml_doc_usm <- update_station(xml_doc_usm, "auzevi", "Station_Auzeville_sta.xml")

  if (i > 1) {
    usm_nodes <- SticsRFiles:::get_nodes(xml_doc_usm, "/usms/usm")
    lapply(usm_nodes, function(usm_node) {
      XML::addChildren(XML::xmlRoot(parent_usms_xml@content), XML::xmlClone(usm_node))
    })
  }
}
SticsRFiles:::write_xml_file(parent_usms_xml, file_usms_single, overwrite = TRUE)
XML::free(parent_usms_xml@content)

# Tec files:
tec_files_per_usm <- all_files_per_usm[grep("tec.xml$", all_files_per_usm)]
# tec_files_per_usm[duplicated(basename(tec_files_per_usm))]
file.copy(tec_files_per_usm, file.path(workspace_v10_single, basename(tec_files_per_usm)), overwrite = TRUE)


# ini files:
ini_files_per_usm <- all_files_per_usm[grep("ini.xml$", all_files_per_usm)]
# file.copy(ini_files_per_usm, file.path(workspace_v10_single, basename(ini_files_per_usm)), overwrite = TRUE)

# Auzeville_wfb usms have the same name for the ini files between sole and intercrops, but the nbplants parameter is different.
# We need to rename the ini files for intercrops before copying them to the single workspace:
ini_auzeville_wfb_idx <- grep("Auzeville_wfb.*IC$", basename(dirname(ini_files_per_usm)))
usms_xml_path <- file.path(workspace_v10_single, "usms.xml")
usms_xml_doc <- SticsRFiles:::get_xml_doc(usms_xml_path)

for (i in ini_auzeville_wfb_idx) { # i = ini_auzeville_wfb_idx[1]
  ini_file <- ini_files_per_usm[i]
  new_ini_file_name <- gsub("ini.xml", "IC_ini.xml", basename(ini_file))
  new_ini_file_path <- file.path(workspace_v10_single, new_ini_file_name)
  file.copy(ini_file, new_ini_file_path, overwrite = FALSE)

  usm_names <- get_usms_list(file.path(dirname(ini_file), "usms.xml"))

  # We also need to update the usms.xml file to point to the new ini file name:
  usm_nodes <- SticsRFiles:::get_nodes(usms_xml_doc, "/usms/usm")
  for (usm_node in usm_nodes) { # usm_node = usm_nodes[[25]]
    usm_name <- XML::xmlAttrs(usm_node)["nom"]
    if (usm_name %in% usm_names) {
      # This is one of the usms to update
      node_ini <- XML::getNodeSet(usm_node, "./finit")[[1]]
      XML::xmlValue(node_ini) <- new_ini_file_name
    }
  }
  SticsRFiles:::write_xml_file(usms_xml_doc, usms_xml_path, overwrite = TRUE)
  XML::free(usms_xml_doc@content)
}

ini_to_copy <- ini_files_per_usm[-ini_auzeville_wfb_idx]
ini_to_copy <- ini_to_copy[!duplicated(basename(ini_to_copy))]
file.copy(ini_to_copy, file.path(workspace_v10_single, basename(ini_to_copy)), overwrite = TRUE)
# Note: there are other duplicated ini files, but they have the same content, so we just overwrite them (taking the last one).
# d <- ini_files_per_usm[duplicated(basename(ini_files_per_usm))]
# grep(basename(d[2]), ini_files_per_usm, value = TRUE)

# Sols files:
sols_files_per_usm <- all_files_per_usm[grep("sols.xml$", all_files_per_usm)]

# Merge the sols.xml files into a single one, by copying the first file, and then adding the "sol" nodes (and children) from the other files into it.
# Also, we need to make sure that there are no duplicated soil names.
file_sols_single <- file.path(workspace_v10_single, "sols.xml")
parent_sols_xml <- SticsRFiles:::get_xml_doc(sols_files_per_usm[1])
existing_soil_names <- sapply(XML::getNodeSet(parent_sols_xml@content, "/sols/sol"), function(sol_node) {
  XML::xmlAttrs(sol_node)["nom"]
})
for (i in seq_along(sols_files_per_usm)) { # file = sols_files_per_usm[1]
  if (i == 1) {
    xml_doc_sol <- parent_sols_xml
  } else {
    xml_doc_sol <- SticsRFiles:::get_xml_doc(sols_files_per_usm[i])
  }
  sol_nodes <- SticsRFiles:::get_nodes(xml_doc_sol, "/sols/sol")
  lapply(sol_nodes, function(sol_node) {
    soil_name <- XML::xmlAttrs(sol_node)["nom"]
    if (!(soil_name %in% existing_soil_names)) {
      XML::addChildren(XML::xmlRoot(parent_sols_xml@content), XML::xmlClone(sol_node))
      existing_soil_names <<- c(existing_soil_names, XML::xmlAttrs(sol_node)["nom"])
    }
  })
}
SticsRFiles:::write_xml_file(parent_sols_xml, file_sols_single, overwrite = TRUE)
XML::free(parent_sols_xml@content)

# Climate files:
clim_files_per_usm <- all_files_per_usm[grep(".[0-9]{4}$", all_files_per_usm)]
# Note that climate files are duplicated for usms that share the same climate.
# There are also some duplicates that have different names but with the ~same content (same location). We identify them and keep only one copy.
# These duplicates are "auzevilj.year", "AuzevilleJ.year" and "Climat_Auzeville.year" for some years.
# We keep the Climat_Auzeville.year files and remove the other duplicates for the same years, and rename the other years in the same format too.
# Note that we also must update the usms.xml file accordingly.
angers_climate_files <- clim_files_per_usm[grep("angers", basename(clim_files_per_usm), ignore.case = TRUE)]
angers_climate_files <- angers_climate_files[!duplicated(basename(angers_climate_files))]
file.copy(angers_climate_files, file.path(workspace_v10_single, basename(angers_climate_files)), overwrite = TRUE)

auz_climate_files <- grep("auzevil", basename(clim_files_per_usm), ignore.case = TRUE, value = TRUE)
auz_climate_years <- gsub(".*\\.([0-9]{4})$", "\\1", basename(auz_climate_files))

# Make a list mapping years to files:
year_file_map <- sapply(auz_climate_years, function(year) { # year = auz_climate_years[1]
  files_for_year <- clim_files_per_usm[grep(paste0("^(auzevilj|Auzevillej|Climat_Auzeville)\\.", year, "$"), basename(clim_files_per_usm), ignore.case = TRUE)]
  files_for_year
})

chosen_year_file_map <- sapply(unique(auz_climate_years), function(year) { # year = auz_climate_years[1]
  files_for_year <- year_file_map[[year]]
  ref_file <- files_for_year[grep("Climat_Auzeville", basename(files_for_year), ignore.case = TRUE)]
  if (length(ref_file) > 0) {
    ref_file <- ref_file[1]
  } else {
    ref_file <- files_for_year[grep("auzevilj", basename(files_for_year))]
    if (length(ref_file) > 0) {
      ref_file <- ref_file[1]
    } else {
      ref_file <- files_for_year[1]
    }
  }
  ref_file
})

file.copy(chosen_year_file_map, file.path(workspace_v10_single, paste0("Climat_Auzeville.", names(chosen_year_file_map))), overwrite = TRUE)

# Update the usms.xml file accordingly:
usms_xml_path <- file.path(workspace_v10_single, "usms.xml")
usms_xml_doc <- SticsRFiles:::get_xml_doc(usms_xml_path)
usm_nodes <- SticsRFiles:::get_nodes(usms_xml_doc, "/usms/usm")
for (usm_node in usm_nodes) { # usm_node = usm_nodes[[1]]
  node_clim <- XML::getNodeSet(usm_node, "./fclim1")[[1]]
  clim_file <- XML::xmlValue(node_clim)
  # If its a climate from auzeville, rename it to Climat_Auzeville.year:
  if (grepl("^(auzevilj|Auzevillej|Climat_Auzeville)", clim_file)) {
    clim_year <- gsub(".*\\.([0-9]{4})$", "\\1", clim_file)
    XML::xmlValue(node_clim) <- paste0("Climat_Auzeville.", clim_year)
  }

  node_clim <- XML::getNodeSet(usm_node, "./fclim2")[[1]]
  clim_file <- XML::xmlValue(node_clim)
  # If its a climate from auzeville, rename it to Climat_Auzeville.year:
  if (grepl("^(auzevilj|Auzevillej|Climat_Auzeville)", clim_file)) {
    clim_year <- gsub(".*\\.([0-9]{4})$", "\\1", clim_file)
    XML::xmlValue(node_clim) <- paste0("Climat_Auzeville.", clim_year)
  }
}
SticsRFiles:::write_xml_file(usms_xml_doc, usms_xml_path, overwrite = TRUE)
XML::free(usms_xml_doc)

# plant files:
plant_files <- all_files_per_usm[grep("_plt.xml$", all_files_per_usm)]
plant_files <- plant_files[!duplicated(basename(plant_files))]
dir.create(file.path(workspace_v10_single, "plant"))
file.copy(plant_files, file.path(workspace_v10_single, "plant", basename(plant_files)), overwrite = TRUE)

# .lai files:
lai_files <- all_files_per_usm[grep(".lai$", all_files_per_usm)]
file.copy(lai_files, file.path(workspace_v10_single, basename(lai_files)), overwrite = TRUE)


# Upgrade to v11: (note: you need SticsRFiles v1.6.0 or higher for this to work, or branch https://github.com/SticsRPacks/SticsRFiles/tree/add/xml-upgrades/v11)

workspace_v11 <- "0-data/usms-optim-radiative_v11"
dir.create(workspace_v11, showWarnings = FALSE)

upgrade_workspace_xml_10_11(
  workspace_v10_single,
  javastics = "JavaSTICS-11.0.0-STICS-11.0.0",
  out_dir = workspace_v11,
  from_version = "V10.0",
  target_version = "V11.0",
  overwrite = TRUE,
  verbose = TRUE
)

upgrade_param_gen_xml_10_11(
  file.path("JavaSTICS-11.0.0-STICS-11.0.0", "config", "param_gen.xml"),
  workspace_v11,
  hauteur_threshold = 0.2,
  par_to_net = 0.83,
  overwrite = TRUE
)

upgrade_param_newform_xml_10_11(
  file.path("JavaSTICS-11.0.0-STICS-11.0.0", "config", "param_newform.xml"),
  workspace_v11,
  overwrite = TRUE
)

# Check that the lai files declared in the usms.xml exist in the workspace, and if not remove the reference from the usms.xml file:
usms_xml_path <- file.path(workspace_v11, "usms.xml")
usms_xml_doc <- SticsRFiles:::get_xml_doc(usms_xml_path)
usm_nodes <- SticsRFiles:::get_nodes(usms_xml_doc, "/usms/usm")
for (usm_node in usm_nodes) { # usm_node = usm_nodes[[1]]
  # Get all plante nodes within this usm
  plante_nodes <- XML::getNodeSet(usm_node, "./plante")
  for (plante_node in plante_nodes) { # plante_node = plante_nodes[[1]]
    node_lai <- XML::getNodeSet(plante_node, "./flai")
    if (length(node_lai) > 0) {
      node_lai <- node_lai[[1]]
      lai_file <- XML::xmlValue(node_lai)
      if (lai_file != "null" && !file.exists(file.path(workspace_v11, lai_file))) {
        XML::xmlValue(node_lai) <- "null"
      }
    }
  }
}
SticsRFiles:::write_xml_file(usms_xml_doc, usms_xml_path, overwrite = TRUE)
XML::free(usms_xml_doc@content)

# Last step, make a workspace that will use the standard plant files (only the plants missing are added):
dir.create(workspace_v10_single_standard_plants)
all_files <- list.files(workspace_v10_single, full.names = TRUE) # Important: not recursive as we don't want to include the plant files again
file.copy(all_files, file.path(workspace_v10_single_standard_plants, basename(all_files)), overwrite = TRUE)
standard_plant_files <- list.files(file.path(workspace_v10_single_standard_plants, "plant"), pattern = "_plt.xml$", full.names = TRUE)
