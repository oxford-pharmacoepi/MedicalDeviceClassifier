test_that("buildEudamedDb builds in-memory and on-disk databases cleanly", {
  mockDir <- make_mock_eudamed_dir()
  on.exit(unlink(mockDir, recursive = TRUE), add = TRUE)

  con <- buildEudamedDb(path = mockDir)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  expect_true(DBI::dbIsValid(con))
  expect_setequal(
    DBI::dbListTables(con),
    c("device_families", "identifiers", "reference", "eudamed_metadata")
  )

  eudamed <- eudamedFromCon(con)
  expect_s3_class(eudamed, "eudamed_ref")
  expect_invisible(print(eudamed))

  fams <- dplyr::collect(eudamed$device_families)
  ids <- dplyr::collect(eudamed$identifiers)
  meta <- dplyr::collect(eudamed$eudamed_metadata)

  # 8 raw lines -> 1 skipped (LATEST_VERSION = 0) -> 7 records -> 6 deduplicated families
  expect_equal(meta$n_records[[1L]], 7)
  expect_equal(meta$n_families[[1L]], 6)
  expect_equal(nrow(fams), 6L)
  expect_equal(nrow(ids), 7L)

  # Pacemaker family collapsed 2 SKUs into 1 family while keeping both primary_di rows
  micraFam <- fams[fams$basic_udi == "00884521MICRAAV", , drop = FALSE]
  expect_equal(nrow(micraFam), 1L)
  expect_equal(micraFam$manufacturer_srn, "US-MF-000001")
  expect_equal(micraFam$manufacturer_name, "Medtronic, Inc.")
  expect_equal(micraFam$sku_count, 2L)
  expect_equal(micraFam$device_class, "Class III")
  expect_equal(micraFam$emdn_category, "J - Active-Implantable Devices")
  expect_true(micraFam$is_implantable)
  expect_true(micraFam$is_active)
  expect_false(micraFam$is_software)

  # Software SaMD flag decoded correctly
  samdFam <- fams[fams$basic_udi == "4048223SAMDAI", , drop = FALSE]
  expect_equal(samdFam$device_class, "Class IIa")
  expect_true(samdFam$is_software)
  expect_false(samdFam$is_implantable)

  # Legacy IVDD keeps raw risk_class but leaves device_class NA
  ivddFam <- fams[fams$basic_udi == "B-IVDD-LEGACY", , drop = FALSE]
  expect_equal(ivddFam$risk_class, "IVD General")
  expect_true(is.na(ivddFam$device_class))

  # Persistent on-disk build & overwrite guard
  dbFile <- tempfile(fileext = ".duckdb")
  on.exit(unlink(dbFile), add = TRUE)
  outPath <- buildEudamedDb(path = mockDir, dbPath = dbFile, overwrite = TRUE)
  expect_equal(outPath, dbFile)
  expect_true(file.exists(dbFile))
  expect_error(buildEudamedDb(path = mockDir, dbPath = dbFile, overwrite = FALSE))
})

test_that("eudamedFromCon and downloadEudamed validate arguments", {
  expect_error(downloadEudamed(destDir = ""))
  expect_error(downloadEudamed(destDir = tempdir(), overwrite = NA))
  expect_error(buildEudamedDb(path = tempfile("does_not_exist_")))
  expect_error(eudamedFromCon("not_a_connection"))

  emptyCon <- DBI::dbConnect(duckdb::duckdb(), dbdir = ":memory:")
  on.exit(DBI::dbDisconnect(emptyCon, shutdown = TRUE), add = TRUE)
  expect_error(eudamedFromCon(emptyCon), "missing expected EUDAMED")
})
