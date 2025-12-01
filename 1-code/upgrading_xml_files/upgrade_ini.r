# Function to reorder ini file parameters (ensure correct order: stade0, lai0, magrain0, zrac0)
fix_ini_parameter_order <- function(file) {
  xml_doc <- xmlParse(file)
  root <- xmlRoot(xml_doc)

  # Find all plante nodes
  plante_nodes <- getNodeSet(root, "//plante")

  for (plante_node in plante_nodes) {
    # Find the parameters that need to be ordered
    stade0_node <- getNodeSet(plante_node, "./stade0")
    lai0_node <- getNodeSet(plante_node, "./lai0")
    magrain0_node <- getNodeSet(plante_node, "./magrain0")
    zrac0_node <- getNodeSet(plante_node, "./zrac0")

    # Get all children to check current order
    children <- xmlChildren(plante_node)
    child_names <- names(children)

    # Find indices of our parameters
    indices <- list(
      stade0 = if (length(stade0_node) > 0) which(sapply(children, identical, stade0_node[[1]])) else NULL,
      lai0 = if (length(lai0_node) > 0) which(sapply(children, identical, lai0_node[[1]])) else NULL,
      magrain0 = if (length(magrain0_node) > 0) which(sapply(children, identical, magrain0_node[[1]])) else NULL,
      zrac0 = if (length(zrac0_node) > 0) which(sapply(children, identical, zrac0_node[[1]])) else NULL
    )

    # Check if magrain0 is not directly after lai0
    if (!is.null(indices$lai0) && !is.null(indices$magrain0)) {
      if (indices$magrain0 != indices$lai0 + 1) {
        # Remove magrain0 and insert it after lai0
        magrain0_clone <- xmlClone(magrain0_node[[1]])
        removeNodes(magrain0_node[[1]])
        addSibling(lai0_node[[1]], magrain0_clone, after = TRUE)
      }
    }
  }

  # Save the modified XML
  saveXML(xml_doc, file = file)
  XML::free(xml_doc)
}
