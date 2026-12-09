p <- fz_create_project(tempfile(fileext = ".fuzzle"))
fz_import_csv(p, system.file("extdata", "clinic.csv", package = "fuzzler"), name = "clinic")
fz_import_csv(p, system.file("extdata", "registry.csv", package = "fuzzler"), name = "registry")
