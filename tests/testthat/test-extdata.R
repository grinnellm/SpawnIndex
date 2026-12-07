test_that("Herring spawn database", {
  library(odbc)
  library(DBI)
  herring_db <- dbConnect(
    odbc::odbc(), Driver = "Microsoft Access Driver (*.mdb, *.accdb)",
    Dbq = file.path(
      system.file("extdata", package = "SpawnIndex"), "HerringSpawn.mdb"
    )
  )
  db_tables <- dbListTables(conn = herring_db)
  expect_type(db_tables, "character")
  expect_true(
    all(c(
      "Location", "PoolStd", "RegionStd", "Sections", "SectionStd", "AllSpawn",
      "MacPlant", "MacTrans", "Stations", "Surface", "Vegetation", "VegTrans"
    ) %in% db_tables)
  )
  dbDisconnect(conn = herring_db)
})
