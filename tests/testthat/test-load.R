test_that("Load area data", {
  database_info$conn <- list(
    driver = "Microsoft Access Driver (*.mdb, *.accdb)",
    location = system.file("extdata", package = "SpawnIndex"),
    name = "HerringSpawn.mdb"
  )
  areas <- load_area_data(db = database_info, reg = "WCVI")
  secs <- c(231:233, 241, 245)
  grps <- tibble::tibble(
    Section = c(231, 232, 233, 241, 245),
    Group = c("Alberni Int", "Barkley", "Barkley", "Tofino Int", "Tofino Int")
  )
  areas_sec_grp <- load_area_data(
    db = database_info, reg = "WCVI", groups = grps, sec_sub = secs
  )
  # TODO: More tests!
  expect_type(areas, "list")
  expect_type(areas_sec_grp, "list")
})

test_that("Load all spawn", {
  database_info$conn <- list(
    driver = "Microsoft Access Driver (*.mdb, *.accdb)",
    location = system.file("extdata", package = "SpawnIndex"),
    name = "HerringSpawn.mdb"
  )
  areas <- load_area_data(db = database_info, reg = "WCVI")
  all_spawn <- load_all_spawn(
    db = database_info, areas = areas, years = 2010:2015
  )
  # TODO: More tests!
  expect_type(all_spawn, "list")
})

test_that("Load width", {
  database_info$conn <- list(
    driver = "Microsoft Access Driver (*.mdb, *.accdb)",
    location = system.file("extdata", package = "SpawnIndex"),
    name = "HerringSpawn.mdb"
  )
  areas <- load_area_data(db = database_info, reg = "WCVI")
  width_bar <- load_width(db = database_info, areas = areas)
  # TODO: More tests!
  expect_type(width_bar, "list")
})

test_that("Load sections", {
  database_info$conn <- list(
    driver = "Microsoft Access Driver (*.mdb, *.accdb)",
    location = system.file("extdata", package = "SpawnIndex"),
    name = "HerringSpawn.mdb"
  )
  areas <- load_area_data(db = database_info, reg = "WCVI")
  polys <- load_sections(sections = sections, areas = areas)
  expect_type(polys, "list")
  expect_named(
    polys, c("sections", "stat_areas", "groups", "regions")
  )
  expect_true(all(st_is_valid(polys$sections)))
  expect_true(all(st_is_valid(polys$groups)))
  expect_true(all(st_is_valid(polys$stat_areas)))
  expect_true(all(st_is_valid(polys$regions)))
  expect_silent(load_sections(sections = sections, areas = areas))
})
