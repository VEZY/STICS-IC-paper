library("SticsRFiles")
library("XML")

source("1-code/upgrading_xml_files/upgrade_plant_v85_to_v9.R")
source("1-code/upgrading_xml_files/upgrade_tec.r")
source("1-code/upgrading_xml_files/upgrade_ini.r")
source("1-code/upgrading_xml_files/upgrade_v85_to_v10.R")
source("1-code/upgrading_xml_files/make_single_workspace_v10.r")

workspace_v85 <- "0-data/usms-optim-radiative"
workspace_v10 <- "0-data/usms-optim-radiative_v10"
workspace_v10_per_usm <- file.path(workspace_v10, "per_usm")
workspace_v10_single <- file.path(workspace_v10, "single_workspace")
workspace_v10_single_standard_plants <- file.path(
  workspace_v10,
  "single_workspace_standard_plants"
)

all_usms <- list.files(workspace_v85)
lapply(all_usms, function(usm) {
  workspace_v85 <- file.path(workspace_v85, usm)
  workspace_v10 <- file.path(workspace_v10_per_usm, usm)
  dir.create(workspace_v10, recursive = TRUE, showWarnings = FALSE)
  upgrade_v85_to_v10(workspace_v85, workspace_v10)
})

all_usms_v10 <- list.files(workspace_v10_per_usm)
length(all_usms_v10) == length(all_usms)

# Making a single workspace out of all upgraded usms.
# We also rename the plant names, the usm names and consequently the obs file names to use a more standard naming convention.
# The idea is that the plants are renamed to LOCAL_SITE_YEAR_CROPTYPE_plt.xml
# The usm names are renamed to include the site name for the ones that don't have it already.
# The obs files are renamed accordingly to match the usm names.

# Making a list for renaming the usm folder names (matched the new usm names below):
usm_folder_rename <- list(
  "Angers-SC-Pea" = "Angers_SC_Pea_2003_N0",
  "Angers-SC-Barley" = "Angers_SC_Barley_2003_N0",
  "Angers-IC-Pea_Barley" = "Angers_IC_Pea_Barley_2003_N0",
  "Auzeville_wfb-Fababean-SC" = "Auzeville_SC_FabaBean_2006",
  "Auzeville_wfb-Wheat-SC" = "Auzeville_SC_Wheat_2006",
  "Auzeville_wfb-Fababean-Wheat-IC" = "Auzeville_IC_FabaBean_Wheat_2006",
  "Auzeville-Wheat-SC" = "Auzeville_SC_Wheat_2005_N0",
  "Auzeville-Pea-SC" = "Auzeville_SC_Pea_2005_N0",
  "Auzeville-IC" = "Auzeville_IC_alt_Wheat_Pea_2005_N0",
  "Auzeville-Wheat-2012-SC" = "Auzeville_SC_Wheat_2012_N1",
  "Auzeville-Pea-2012-SC" = "Auzeville_SC_Pea_2012_N1",
  "Auzeville-IC-2012" = "Auzeville_IC_mix_Wheat_Pea_2012_N1",
  "tourPrecoce2012-SC" = "Auzeville_SC_Sunflower_Early_2012",
  "sojaTardif2012-SC" = "Auzeville_SC_Soybean_Late_2012",
  "1Tprecoce2Stardif2012" = "Auzeville_IC_1_Sunflower_2_Soybean_2012"
)

# Making a list for renaming the usm names:
usm_rename <- list(
  "SC_Pea_Angers_2003_N0" = "Angers_SC_Pea_2003_N0",
  "SC_Barley_Angers_2003_N0" = "Angers_SC_Barley_2003_N0",
  "IC_PeaBarley_Angers_2003_N0_D50-50" = "Angers_IC_Pea_Barley_2003_N0",
  "IC_Barley_Barley_Angers_2003_N0" = "Angers_IC_Barley_Barley_2003_N0",
  "Fababean_SC_2007" = "Auzeville_SC_FabaBean_2006",
  "Wheat_SC_2007" = "Auzeville_SC_Wheat_2006",
  "Fababean_Wheat_IC_2007" = "Auzeville_IC_FabaBean_Wheat_2006",
  "Fababean_IC_2007" = "Auzeville_IC_FabaBean_FabaBean_2006",
  "SC_Pea_2005-2006_N0" = "Auzeville_SC_Pea_2005_N0",
  "SC_Wheat_2005-2006_N0" = "Auzeville_SC_Wheat_2005_N0",
  "IC_Wheat_Pea_2005-2006_N0" = "Auzeville_IC_alt_Wheat_Pea_2005_N0",
  "IC_Pea_Pea_2005-2006_N0" = "Auzeville_IC_Pea_Pea_2005_N0",
  "IC_Wheat_Wheat_2005-2006_N0" = "Auzeville_IC_Wheat_Wheat_2005_N0",
  "SC_Pea_2012-2013_N1" = "Auzeville_SC_Pea_2012_N1",
  "SC_Wheat_2012-2013_N1" = "Auzeville_SC_Wheat_2012_N1",
  "IC_Wheat_Pea_2012-2013_N1" = "Auzeville_IC_mix_Wheat_Pea_2012_N1",
  "SojaTardif-SC2012" = "Auzeville_SC_Soybean_Late_2012",
  "TournPrecoce-SC2012" = "Auzeville_SC_Sunflower_Early_2012",
  "SojaTardif-IC2012" = "Auzeville_IC_Soybean_Soybean_Late_2012",
  "TournPrecoce-IC2012" = "Auzeville_IC_Sunflower_Sunflower_Early_2012",
  "1Tprecoce2Stardif2012" = "Auzeville_IC_1_Sunflower_2_Soybean_2012"
)

# Renaming tec files to match the usm renaming:
tec_file_rename <- list(
  "IC_Barley_2003_N0_D50-50_tec.xml" = "Angers_IC_Barley_2003_N0_D50_tec.xml",
  "IC_Pea_2003_N0_D50_tec.xml" = "Angers_IC_Pea_2003_N0_D50_tec.xml",
  "IC_Barley_2003_N0_tec.xml" = "Angers_IC_Barley_2003_N0_tec.xml",
  "SC_Barley_2003_N0_tec.xml" = "Angers_SC_Barley_2003_N0_tec.xml",
  "SC_Pea_2003_N0_tec.xml" = "Angers_SC_Pea_2003_N0_tec.xml",
  "ITK_2007_IC_mix_Fb_tec.xml" = "Auzeville_IC_FabaBean_mix_2006_tec.xml",
  "ITK_2007_SC_mix_Fb_tec.xml" = "Auzeville_SC_FabaBean_2006_tec.xml",
  "ITK_2007_IC_row_Fb_tec.xml" = "Auzeville_IC_FabaBean_row_2006_tec.xml",
  "ITK_2007_IC_row_Wh_tec.xml" = "Auzeville_IC_Wheat_row_2006_tec.xml",
  "ITK_2007_SC_mix_Wh_tec.xml" = "Auzeville_SC_Wheat_2006_tec.xml",
  "IC_Wheat_Pea_2012-2013_N1a_tec.xml" = "Auzeville_IC_Pea_mix_2012_N1_tec.xml",
  "IC_Wheat_Pea_2012-2013_N1p_tec.xml" = "Auzeville_IC_Wheat_mix_2012_N1_tec.xml",
  "IC_Wheat_Pea_2005-2006_N0a_tec.xml" = "Auzeville_IC_Pea_alt_2005_N0_tec.xml",
  "IC_Wheat_Pea_2005-2006_N0p_tec.xml" = "Auzeville_IC_Wheat_alt_2005_N0_tec.xml",
  "SC_Pea_2012-2013_N1_D0.5_tec.xml" = "Auzeville_SC_Pea_2012_N1_D0.5_tec.xml",
  "SC_Pea_2012-2013_N1_tec.xml" = "Auzeville_SC_Pea_2012_N1_tec.xml",
  "IC_Pea_2005-2006_N0_tec.xml" = "Auzeville_IC_Pea_2005_N0_tec.xml",
  "SC_Pea_2005-2006_N0_D0.5_tec.xml" = "Auzeville_SC_Pea_2005_N0_D0.5_tec.xml",
  "SC_Pea_2005-2006_N0_tec.xml" = "Auzeville_SC_Pea_2005_N0_tec.xml",
  "SC_Wheat_2012-2013_N1_tec.xml" = "Auzeville_SC_Wheat_2012_N1_tec.xml",
  "IC_Wheat_Wheat_2005-2006_N0_tec.xml" = "Auzeville_IC_Wheat_Wheat_2005_N0_tec.xml",
  "SC_Wheat_2005-2006_N0_tec.xml" = "Auzeville_SC_Wheat_2005_N0_tec.xml",
  "Soja-IC2012_tec.xml" = "Auzeville_IC_Soybean_Late_2012_tec.xml",
  "Soja-SC2012_tec.xml" = "Auzeville_SC_Soybean_Late_2012_tec.xml",
  "Tournesol-IC2012_tec.xml" = "Auzeville_IC_Sunflower_Early_2012_tec.xml",
  "Tournesol-SC2012_tec.xml" = "Auzeville_SC_Sunflower_Early_2012_tec.xml",
  "1Tournesol2012_tec.xml" = "Auzeville_IC_1Row_Sunflower_Early_2012_tec.xml",
  "2Soja2012_tec.xml" = "Auzeville_IC_2Rows_Soybean_Late_2012_tec.xml"
)

# file.copy(ini_files_per_usm, file.path(workspace_v10_single, basename(ini_files_per_usm)), overwrite = TRUE)
# Renaming ini files:
ini_files_rename <- list(
  "IC_Pea-Barley_2003_ini.xml" = "Angers_IC_Pea_Barley_2003_ini.xml",
  "SC_Pea-Barley_2003_ini.xml" = "Angers_SC_Barley_2003_ini.xml",
  "SC_2003_ini.xml" = "Angers_SC_Pea_2003_ini.xml",
  "Initialisation_2007_IC_ini.xml" = "Auzeville_IC_2006_ini.xml",
  "Initialisation_2007_ini.xml" = "Auzeville_SC_2006_ini.xml",
  "IC_Wheat_Pea_2012-2013_N1_ini.xml" = "Auzeville_IC_mix_Wheat_Pea_2012_ini.xml",
  "IC_Wheat_Pea_2005-2006_N0_ini.xml" = "Auzeville_IC_alt_Wheat_Pea_2005_ini.xml",
  "SC_2012-2013_N0_ini.xml" = "Auzeville_SC_Pea_2012_ini.xml",
  "IC_2005-2006_N0_ini.xml" = "Auzeville_IC_Pea_2005_ini.xml",
  "SC_2005-2006_N0_ini.xml" = "Auzeville_SC_Pea_2005_ini.xml",
  "SC_2012-2013_N1_ini.xml" = "Auzeville_SC_Wheat_2012_ini.xml",
  "toursoja2012_ini.xml" = "Auzeville_IC_Sunflower_Soybean_2012_ini.xml",
  "toursoja2012-IC_ini.xml" = "Auzeville_IC_Sunflower_Soybean_2012_ini.xml",
  "toursoja2012-SC_ini.xml" = "Auzeville_SC_Sunflower_Soybean_2012_ini.xml"
)

soil_rename <- list(
  "toursoja2010" = "Auzeville_Sunflower_Soybean_2010",
  "toursoja2012" = "Auzeville_Sunflower_Soybean_2012",
  "Clay-Sand_2003-2004" = "Angers_Clay_Sand_2003_2004",
  "Sol_Auzevillle.2007" = "Auzeville_Fababean_Wheat_2007",
  "AuzAS13-N1" = "Auzeville_2012_AS13_N1",
  "AuzAS6-N0" = "Auzeville_2005_AS6_N0"
)

# file.copy(plant_files, file.path(workspace_v10_single, "plant", basename(plant_files)), overwrite = TRUE)
# Rename the plant files to have a more standard naming:
plant_file_rename <- list(
  "barley-remi_plt.xml" = "LOCAL_Barley_Auzeville_2003_plt.xml",
  "pea-remi_plt.xml" = "LOCAL_Pea_Auzeville_2003_plt.xml",
  "Wheat_remi_plt.xml" = "LOCAL_Wheat_Auzeville_2006_plt.xml",
  "Plant_FabaBean_plt.xml" = "LOCAL_FabaBean_Auzeville_2006_plt.xml",
  "Pea_Eric_plt.xml" = list(
    "2005" = "LOCAL_Pea_Auzeville_2005_plt.xml",
    "2012" = "LOCAL_Pea_Auzeville_2012_plt.xml"
  ),
  "Wheat_Eric_plt.xml" = list(
    "2005" = "LOCAL_Wheat_Auzeville_2005_plt.xml",
    "2012" = "LOCAL_Wheat_Auzeville_2012_plt.xml"
  ),
  "soybeanAssoTardif_plt.xml" = "LOCAL_Soybean_Late_Auzeville_2012_plt.xml",
  "sunflowerPrecoceAsso_plt.xml" = "LOCAL_Sunflower_Early_Auzeville_2012_plt.xml"
)

single_workspace_from_folders(
  workspace_v10_per_usm,
  workspace_v10_single,
  usm_folder_rename,
  usm_rename,
  tec_file_rename,
  ini_files_rename,
  soil_rename,
  plant_file_rename
)


all_files_per_usm <- list.files(
  workspace_v10_per_usm,
  full.names = TRUE,
  recursive = TRUE
)
# Note, we expect a warning for:
# "Auzeville-Pea-2012-SC -> SC_Pea_2012-2013_N1_D0.5.obs" and "Auzeville-Pea-SC -> SC_Pea_2005-2006_N0_D0.5.obs"

# .lai files:
lai_files <- all_files_per_usm[grep(".lai$", all_files_per_usm)]
file.copy(
  lai_files,
  file.path(workspace_v10_single, basename(lai_files)),
  overwrite = TRUE
)

# Upgrade to v11: (note: you need SticsRFiles v1.6.0 or higher for this to work, or branch https://github.com/SticsRPacks/SticsRFiles/tree/add/xml-upgrades/v11)

workspace_v11 <- "0-data/usms-optim-radiative_v11"
dir.create(workspace_v11, showWarnings = FALSE)

upgrade_workspace_xml_10_11(
  workspace_v10_single,
  javastics = "JavaSTICS-11.0.0-STICS-11.0.0",
  out_dir = workspace_v11,
  from_version = "V10.0",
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
for (usm_node in usm_nodes) {
  # usm_node = usm_nodes[[1]]
  # Get all plante nodes within this usm
  plante_nodes <- XML::getNodeSet(usm_node, "./plante")
  for (plante_node in plante_nodes) {
    # plante_node = plante_nodes[[1]]
    node_lai <- XML::getNodeSet(plante_node, "./flai")
    if (length(node_lai) > 0) {
      node_lai <- node_lai[[1]]
      lai_file <- XML::xmlValue(node_lai)
      if (
        lai_file != "null" && !file.exists(file.path(workspace_v11, lai_file))
      ) {
        XML::xmlValue(node_lai) <- "null"
      }
    }
  }
}
SticsRFiles:::write_xml_file(usms_xml_doc, usms_xml_path, overwrite = TRUE)
XML::free(usms_xml_doc@content)


# Activate the code_strip option for the tec files with strips (set to 1):
tec_files_strip <- "0-data/usms-optim-radiative_v11/Auzeville_IC_2Rows_Soybean_Late_2012_tec.xml"

set_param_xml(
  tec_files_strip,
  param = "code_strip",
  values = 1,
  overwrite = TRUE
)
set_param_xml(tec_files_strip, param = "nrow", values = 2, overwrite = TRUE)

# Make sure all new parameters are set to the optimized values in the plant files:
plant_files <- list.files(
  file.path(workspace_v11, "plant"),
  pattern = "_plt.xml$",
  full.names = TRUE
)

# usms = get_usms_list(file.path(workspace_v11, "usms.xml"))
usms_xml_doc <- SticsRFiles:::get_xml_doc(file.path(
  workspace_v11,
  "usms.xml"
))
usm_nodes <- SticsRFiles:::get_nodes(usms_xml_doc, "/usms/usm")

for (usm_node in usm_nodes) {
  # usm_node = usm_nodes[[5]]

  nbplantes <- XML::getNodeSet(usm_node, "./nbplantes")[[1]]
  nbplantes_value <- as.integer(XML::xmlValue(nbplantes))
  # Don't repeat for intercrops, aleady treated when processing single crops:
  if (nbplantes_value > 1) {
    next
  }

  usm_name <- XML::xmlAttrs(usm_node)["nom"]
  folder_v8.5 <- names(usm_folder_rename)[usm_folder_rename == usm_name]
  param_newform_file <- file.path(
    workspace_v85,
    folder_v8.5,
    "param_newform.xml"
  )

  orig_params <- get_param_xml(
    param_newform_file,
    c("stage_const_height1", "haut_dev_x01", "haut_dev_k1")
  )[[1]]

  plant_file_name <- XML::getNodeSet(usm_node, "./plante/fplt")[[1]]
  plant_file_value <- XML::xmlValue(plant_file_name)

  plant_file_path <- file.path(
    workspace_v11,
    "plant",
    plant_file_value
  )

  set_param_xml(
    plant_file_path,
    "stage_const_height",
    orig_params$stage_const_height1,
    overwrite = TRUE
  )

  set_param_xml(
    plant_file_path,
    c("haut_dev_x0", "haut_dev_k"),
    unlist(orig_params[c("haut_dev_x01", "haut_dev_k1")]),
    overwrite = TRUE
  )
}
XML::free(usms_xml_doc@content)

# Copy the workspace into a more standard name (to avoid being overwritten by the optimization process):
workspace_v11_standard <- file.path("0-data/usms_v11")
file.copy(
  workspace_v11,
  workspace_v11_standard,
  recursive = TRUE,
  overwrite = TRUE
)

# Last step, make a workspace that will use the standard plant files (only the plants missing are added):
# dir.create(workspace_v10_single_standard_plants)
# all_files <- list.files(workspace_v10_single, full.names = TRUE) # Important: not recursive as we don't want to include the plant files again
# file.copy(all_files, file.path(workspace_v10_single_standard_plants, basename(all_files)), overwrite = TRUE)
# standard_plant_files <- list.files(file.path(workspace_v10_single_standard_plants, "plant"), pattern = "_plt.xml$", full.names = TRUE)

# SticsRFiles::get_cultivars_list   SticsRFiles::get_cultivars_param

# Keep only the cultivars we are using in the usms:
# workspace_v11 <- "0-data/usms-optim-radiative_v11"
# plant_files <- list.files(file.path(workspace_v11, "plant"), pattern = "_plt.xml$", full.names = TRUE)
# for (p in plant_files) { # p = plant_files[[1]]
#   SticsRFiles::get_cultivars_list(p)
#   SticsRFiles::get_cultivars_param(p)
# }

# # The cultivar used for each usm is found in the tec file associated to the usm. So first we need to get the tec files used in each usm.
# usms_xml_path <- file.path(workspace_v11, "usms.xml")
# usms_xml_doc <- SticsRFiles:::get_xml_doc(usms_xml_path)
# usm_nodes <- SticsRFiles:::get_nodes(usms_xml_doc, "/usms/usm")
# for (usm_node in usm_nodes) { # usm_node = usm_nodes[[1]]
#   usm_name <- XML::xmlGetAttr(usm_node, "name")
#   # tec file is per plant:
#   plante_nodes <- XML::getNodeSet(usm_node, "./plante")
#   for (plante_node in plante_nodes) { # plante_node = plante_nodes[[1]]
#     tec_node <- XML::getNodeSet(plante_node, "./tec")
#     if (length(tec_node) > 0) {
#       tec_node <- tec_node[[1]]
#       tec_file <- XML::xmlValue(tec_node)
