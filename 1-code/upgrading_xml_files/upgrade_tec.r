# Function to fix irrigauto stage parameters format
fix_irrigauto_stages <- function(file) {
  xml_doc <- xmlParse(file)
  root <- xmlRoot(xml_doc)

  # Find stage_start_irrigauto parameter
  stage_start_nodes <- getNodeSet(root, "//param[@nom='stage_start_irrigauto']")
  if (length(stage_start_nodes) > 0) {
    for (node in stage_start_nodes) {
      # Change format to character and remove min/max attributes
      xmlAttrs(node) <- c(format = "character", nom = "stage_start_irrigauto")
      # Set value to "null"
      if (xmlValue(node) == "0") {
        xmlValue(node) <- "null"
      }
    }
  }

  # Find stage_end_irrigauto parameter
  stage_end_nodes <- getNodeSet(root, "//param[@nom='stage_end_irrigauto']")
  if (length(stage_end_nodes) > 0) {
    for (node in stage_end_nodes) {
      # Change format to character and remove min/max attributes
      xmlAttrs(node) <- c(format = "character", nom = "stage_end_irrigauto")
      # Set value to "null"
      if (xmlValue(node) == "0") {
        xmlValue(node) <- "null"
      }
    }
  }

  # Save the modified XML
  saveXML(xml_doc, file = file)
  XML::free(xml_doc)
}
