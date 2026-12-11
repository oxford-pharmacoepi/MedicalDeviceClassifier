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

test_that("buildEudamedDb preserves existing database when rebuild fails", {
  goodDir <- make_mock_eudamed_dir()
  on.exit(unlink(goodDir, recursive = TRUE), add = TRUE)

  dbFile <- tempfile(fileext = ".duckdb")
  on.exit(unlink(c(dbFile, paste0(dbFile, ".wal"))), add = TRUE)

  buildEudamedDb(path = goodDir, dbPath = dbFile, overwrite = TRUE)

  # 1. Failed rebuild due to malformed reference_en.json keeps old DB intact
  badRefDir <- make_mock_eudamed_dir()
  on.exit(unlink(badRefDir, recursive = TRUE), add = TRUE)
  writeLines("{malformed json", file.path(badRefDir, "reference_en.json"))

  expect_error(buildEudamedDb(path = badRefDir, dbPath = dbFile, overwrite = TRUE))

  con1 <- DBI::dbConnect(duckdb::duckdb(), dbdir = dbFile, read_only = TRUE)
  on.exit(if (DBI::dbIsValid(con1)) DBI::dbDisconnect(con1, shutdown = TRUE), add = TRUE)
  eud1 <- eudamedFromCon(con1)
  expect_equal(dplyr::collect(eud1$eudamed_metadata)$n_records[[1L]], 7)
  expect_equal(lookupEudamedDevice("00884521062852", eud1)$trade_name, "Micra AV")
  DBI::dbDisconnect(con1, shutdown = TRUE)

  # 2. Failed rebuild due to malformed JSONL keeps old DB intact
  badJsonDir <- make_mock_eudamed_dir()
  on.exit(unlink(badJsonDir, recursive = TRUE), add = TRUE)
  unlink(file.path(badJsonDir, "eudamed-udi-full.json.gz"))
  writeLines(
    c('{"PRIMARY_DI":"123456","TRADE_NAME":"Ok"}', "{not valid json"),
    file.path(badJsonDir, "eudamed-udi-full.jsonl")
  )

  expect_error(
    buildEudamedDb(path = badJsonDir, dbPath = dbFile, overwrite = TRUE),
    "Failed to parse EUDAMED"
  )

  con2 <- DBI::dbConnect(duckdb::duckdb(), dbdir = dbFile, read_only = TRUE)
  on.exit(DBI::dbDisconnect(con2, shutdown = TRUE), add = TRUE)
  eud2 <- eudamedFromCon(con2)
  expect_equal(dplyr::collect(eud2$eudamed_metadata)$n_records[[1L]], 7)
  expect_equal(lookupEudamedDevice("00884521062852", eud2)$trade_name, "Micra AV")
})

test_that("downloadEudamed preserves previous snapshot when refresh fails", {
  snapDir <- tempfile("eudamed_snap_")
  dir.create(snapDir, recursive = TRUE)
  on.exit(unlink(snapDir, recursive = TRUE), add = TRUE)

  oldData <- file.path(snapDir, "eudamed-udi-full.json.gz")
  oldMeta <- file.path(snapDir, "eudamed-udi-full.meta.json")
  oldRef <- file.path(snapDir, "reference_en.json")

  writeLines("OLD_ARCHIVE", oldData)
  writeLines('{"version":"old"}', oldMeta)
  writeLines('{"by_code":{"RISK_CLASS_ID":{"1":"Class I"}}}', oldRef)

  # overwrite = FALSE still aborts without touching existing files
  expect_error(downloadEudamed(destDir = snapDir, overwrite = FALSE), "already exists")
  expect_equal(readLines(oldData), "OLD_ARCHIVE")
  expect_equal(readLines(oldRef), '{"by_code":{"RISK_CLASS_ID":{"1":"Class I"}}}')

  # Stage a valid local bulk source, then fail reference fetch after bulk download
  srcDir <- tempfile("eudamed_src_")
  dir.create(srcDir, recursive = TRUE)
  on.exit(unlink(srcDir, recursive = TRUE), add = TRUE)
  srcBulk <- file.path(srcDir, "new-bulk.json.gz")
  writeLines("NEW_ARCHIVE", srcBulk)
  srcRef <- file.path(srcDir, "new-ref.json")
  writeLines(
    '{"value":[{"ID":4,"CODE":"RISK_CLASS_ID","VALUE":"Class III"}]}',
    srcRef
  )

  toFileUrl <- function(p) {
    paste0("file:///", gsub("^/+", "", normalizePath(p, winslash = "/", mustWork = FALSE)))
  }

  expect_error(
    downloadEudamed(
      destDir = snapDir,
      url = toFileUrl(srcBulk),
      refUrl = toFileUrl(file.path(srcDir, "missing-ref.json")),
      overwrite = TRUE
    ),
    "Failed to fetch EUDAMED reference"
  )

  # Previous archive, provenance metadata, and reference table are all intact
  expect_equal(readLines(oldData), "OLD_ARCHIVE")
  expect_equal(readLines(oldMeta), '{"version":"old"}')
  expect_equal(readLines(oldRef), '{"by_code":{"RISK_CLASS_ID":{"1":"Class I"}}}')
  expect_equal(length(list.files(snapDir, pattern = "^\\.eudamed-", all.files = TRUE)), 0L)

  # When both bulk and reference succeed, the replacement snapshot is published
  downloadEudamed(
    destDir = snapDir,
    url = toFileUrl(srcBulk),
    refUrl = toFileUrl(srcRef),
    overwrite = TRUE
  )
  expect_equal(readLines(oldData), "NEW_ARCHIVE")
  expect_true(grepl("Class III", paste(readLines(oldRef), collapse = "")))
  expect_true(file.exists(oldMeta))
  expect_false(identical(readLines(oldMeta), '{"version":"old"}'))
})

test_that("buildEudamedDb rejects malformed JSONL and excludes empty JSON objects", {
  # 1. One valid line + one malformed line must fail with a clear error
  badDir <- tempfile("eudamed_malformed_")
  dir.create(badDir, recursive = TRUE)
  on.exit(unlink(badDir, recursive = TRUE), add = TRUE)

  writeLines('{"by_code":{}}', file.path(badDir, "reference_en.json"))
  writeLines(
    c(
      '{"PRIMARY_DI":"00884521062852","BASIC_UDI":"B1","TRADE_NAME":"Valid Device"}',
      "{not valid json"
    ),
    file.path(badDir, "eudamed-udi-full.jsonl")
  )

  expect_error(buildEudamedDb(path = badDir), "Failed to parse EUDAMED")

  # 2. Empty JSON objects ({}) are excluded from device tables and record counts
  emptyObjDir <- tempfile("eudamed_empty_obj_")
  dir.create(emptyObjDir, recursive = TRUE)
  on.exit(unlink(emptyObjDir, recursive = TRUE), add = TRUE)

  writeLines('{"by_code":{}}', file.path(emptyObjDir, "reference_en.json"))
  writeLines(
    c(
      '{"PRIMARY_DI":"00884521062852","BASIC_UDI":"B1","TRADE_NAME":"Valid Device"}',
      "{}"
    ),
    file.path(emptyObjDir, "eudamed-udi-full.jsonl")
  )

  con <- buildEudamedDb(path = emptyObjDir)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  eud <- eudamedFromCon(con)
  meta <- dplyr::collect(eud$eudamed_metadata)
  fams <- dplyr::collect(eud$device_families)

  expect_equal(meta$n_records[[1L]], 1)
  expect_equal(meta$n_families[[1L]], 1)
  expect_equal(nrow(fams), 1L)
  expect_equal(fams$trade_name[[1L]], "Valid Device")
})
