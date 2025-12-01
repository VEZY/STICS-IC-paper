# Function to upgrade plant XML files from v9 structure to v10 structure
# This function performs the following transformations:
# 1. Move tgmin parameter from germination option to "emergence and starting" formalisme
# 2. Restructure "annual or perennial" option by moving germination and plantlet options outside annual choice
# 3. Move tcmin and tcmax from "leaf dynamics" option to "leaves" formalisme (after laicomp)
# 4. Move bdilmax from "calculation nitrogen requirements" option to nitrogen formalisme (after inngrain2)
# 5. Change tv node name attribute from "les différentes variétés" to "genotypes"
#
# @param file_path Path to the plant XML file to upgrade (will be modified in-place)
# @return NULL (invisibly)
upgrade_plant_v85_to_v9 <- function(file_path) {
  # Read the XML file
  xml_doc <- xmlParse(file_path)
  root <- xmlRoot(xml_doc)

  # 1. Move tgmin parameter: from inside germination option to "emergence and starting" formalisme
  # Find the "emergence and starting" formalisme
  emergence_node <- getNodeSet(root, "//formalisme[@nom='emergence and starting']")[[1]]

  # Find tgmin inside the germination option
  tgmin_node <- getNodeSet(root, "//formalisme[@nom='emergence and starting']//option[@nomParam='codegermin']//param[@nom='tgmin']")

  if (length(tgmin_node) > 0) {
    tgmin_node <- tgmin_node[[1]]
    # Clone the tgmin node
    tgmin_clone <- xmlClone(tgmin_node)
    # Find the codeperenne option node to insert tgmin before it
    codeperenne_option <- getNodeSet(emergence_node, "./option[@nomParam='codeperenne']")[[1]]
    addSibling(codeperenne_option, tgmin_clone, after = FALSE)
    # Remove the old tgmin node from the germination option
    removeNodes(tgmin_node)
  }

  # 2. Restructure the "annual or perennial" option: move germination and plantlet options outside of annual choice
  codeperenne_option <- getNodeSet(root, "//formalisme[@nom='emergence and starting']/option[@nomParam='codeperenne']")[[1]]
  annual_choice <- getNodeSet(codeperenne_option, "./choix[@code='1']")[[1]]

  # Get the codegermin and codehypo options from inside the annual choice
  codegermin_option <- getNodeSet(annual_choice, "./option[@nomParam='codegermin']")
  codehypo_option <- getNodeSet(annual_choice, "./option[@nomParam='codehypo']")

  if (length(codegermin_option) > 0 && length(codehypo_option) > 0) {
    codegermin_option <- codegermin_option[[1]]
    codehypo_option <- codehypo_option[[1]]

    # Clone these options
    codegermin_clone <- xmlClone(codegermin_option)
    codehypo_clone <- xmlClone(codehypo_option)

    # Remove them from the annual choice
    removeNodes(codegermin_option)
    removeNodes(codehypo_option)

    # Add them after the codeperenne option in the emergence formalisme
    addSibling(codeperenne_option, codegermin_clone, after = TRUE)
    addSibling(codegermin_clone, codehypo_clone, after = TRUE)
  }

  # 3. Move tcmin and tcmax: from inside "leaf dynamics" option to "leaves" formalisme
  leaves_formalisme <- getNodeSet(root, "//formalisme[@nom='leaves']")[[1]]

  # Find tcmin and tcmax inside the LAI choice
  tcmin_node <- getNodeSet(root, "//formalisme[@nom='leaves']//option[@nomParam='codelaitr']/choix[@code='1']/param[@nom='tcmin']")
  tcmax_node <- getNodeSet(root, "//formalisme[@nom='leaves']//option[@nomParam='codelaitr']/choix[@code='1']/param[@nom='tcmax']")

  if (length(tcmin_node) > 0 && length(tcmax_node) > 0) {
    tcmin_node <- tcmin_node[[1]]
    tcmax_node <- tcmax_node[[1]]

    # Clone these nodes
    tcmin_clone <- xmlClone(tcmin_node)
    tcmax_clone <- xmlClone(tcmax_node)

    # Remove from their current location
    removeNodes(tcmin_node)
    removeNodes(tcmax_node)

    # Insert after laicomp parameter
    laicomp_node <- getNodeSet(leaves_formalisme, "./param[@nom='laicomp']")[[1]]
    addSibling(laicomp_node, tcmin_clone, after = TRUE)
    addSibling(tcmin_clone, tcmax_clone, after = TRUE)
  }

  # 4. Move bdilmax: from inside "calculation nitrogen requirements" option to nitrogen formalisme
  nitrogen_formalisme <- getNodeSet(root, "//formalisme[@nom='nitrogen']")[[1]]

  # Find bdilmax inside the codeplisoleN option
  bdilmax_node <- getNodeSet(root, "//formalisme[@nom='nitrogen']//option[@nomParam='codeplisoleN']/choix[@code='1']/param[@nom='bdilmax']")

  if (length(bdilmax_node) > 0) {
    bdilmax_node <- bdilmax_node[[1]]

    # Clone the node
    bdilmax_clone <- xmlClone(bdilmax_node)

    # Remove from current location
    removeNodes(bdilmax_node)

    # Insert after inngrain2 parameter
    inngrain2_node <- getNodeSet(nitrogen_formalisme, "./param[@nom='inngrain2']")[[1]]
    addSibling(inngrain2_node, bdilmax_clone, after = TRUE)
  }

  # 5. Change the tv node name attribute from "les différentes variétés" to "genotypes"
  tv_node <- getNodeSet(root, "//formalisme[@nom='cultivar parameters']/tv")
  if (length(tv_node) > 0) {
    tv_node <- tv_node[[1]]
    xmlAttrs(tv_node)["nom"] <- "genotypes"
  }

  # Save the modified XML
  saveXML(xml_doc, file = file_path)
  XML::free(xml_doc)

  return(invisible(NULL))
}
