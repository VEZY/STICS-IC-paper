source("1-code/upgrading_xml_files/upgrade_plant_v85_to_v9.R")
dir_path_9_2 <- get_examples_path(file_type = "xml", stics_version = "V9.2")

source_file <- "0-data/usms-optim-radiative_v10/test/DurumWheat_ACALOU_plt_v8.5.xml"
upgrade_plt_xml(
  source_file,
  "0-data/usms-optim-radiative_v10/test/tmp",
  param_newform_file = file.path(dir_path_9_2, "param_newform.xml"),
  param_gen_file = file.path(dir_path_9_2, "param_gen.xml"),
  stics_version = "V9.2",
  check_version = TRUE,
  overwrite = TRUE,
)

upgrade_plant_v85_to_v9(file.path("0-data/usms-optim-radiative_v10/test/tmp", basename(source_file)))

file.copy(
  file.path("0-data/usms-optim-radiative_v10/test/tmp", basename(source_file)),
  "0-data/usms-optim-radiative_v10/test/DurumWheat_ACALOU_plt_v10.4.1_auto.xml",
  overwrite = TRUE
)

# Now compare the auto-generated DurumWheat_ACALOU_plt_v10.4.1_auto.xml file with the reference DurumWheat_ACALOU_plt_v10.4.1.xml file
