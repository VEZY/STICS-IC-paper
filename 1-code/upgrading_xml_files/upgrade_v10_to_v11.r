library("SticsRFiles")
library("XML")

workspace_v10 <- normalizePath("/Users/rvezy/Downloads/v10") # Update this path to your v10 workspace

# Upgrade to v11: (note: you need SticsRFiles v1.6.0 or higher for this to work, or branch https://github.com/SticsRPacks/SticsRFiles/tree/add/xml-upgrades/v11)
workspace_v11 <- normalizePath("/Users/rvezy/Downloads/v11") # Path to the new workspace that will be created with the upgraded files
dir.create(workspace_v11, showWarnings = FALSE)

path_to_javastics_11 <- normalizePath("JavaSTICS-11.0.0-STICS-11.0.0") # Update this path to the location of the JavaSTICS-11.0.0-STICS-11.0.0 folder

upgrade_workspace_xml_10_11(
  workspace_v10,
  javastics = path_to_javastics_11,
  out_dir = workspace_v11,
  from_version = "V10.0",
  overwrite = TRUE,
  verbose = TRUE
)

upgrade_param_gen_xml_10_11(
  file.path(path_to_javastics_11, "config", "param_gen.xml"),
  workspace_v11,
  hauteur_threshold = 0.2,
  par_to_net = 0.83,
  overwrite = TRUE
)

upgrade_param_newform_xml_10_11(
  file.path(path_to_javastics_11, "config", "param_newform.xml"),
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


#/!\ Please check parameters values in your plants files for: "stage_const_height", "haut_dev_x", "haut_dev_k" if you are using the new formalism for height development

# If you have strip intercrop usms, apply the following code to each of their tec files to activate the code_strip option and set nrow to 2 (if not already done in the upgrade process):
# Activate the code_strip option for the tec files with strips (set to 1):
tec_files_strip <- normalizePath(file.path(
  workspace_v11,
  "your_usm_name_with_strips_tec.xml"
))

set_param_xml(
  tec_files_strip,
  param = "code_strip",
  values = 1,
  overwrite = TRUE
)
set_param_xml(tec_files_strip, param = "nrow", values = 2, overwrite = TRUE) # Put the number of rows in the strip (here 2 for 2 rows of plants in the strip)
