test_that("lookupEudamedDevice resolves UDIs, bare DIs, Basic UDIs, and MDR precedence", {
  mockDir <- make_mock_eudamed_dir()
  on.exit(unlink(mockDir, recursive = TRUE), add = TRUE)

  con <- buildEudamedDb(path = mockDir)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  eudamed <- eudamedFromCon(con)

  queryIds <- c(
    "(01)00884521062852(17)260101(10)LOT1", # GS1 UDI -> primary_di
    "05021791000011",                       # bare DI -> IVDR Class C
    "+H123SAMD01/$$260101",                 # HIBCC UDI -> SaMD software
    "B-IVDD-LEGACY",                        # hyphenated Basic UDI -> legacy IVDD
    "00705031000015",                       # dual MDD/MDR -> prefers MDR Class III
    "(01)00884521062852(17)260101(10)LOT1", # duplicate row preserved
    "NOT_IN_EUDAMED",                       # unmatched
    "",                                     # empty
    NA_character_                           # NA
  )

  res <- lookupEudamedDevice(queryIds, eudamed = eudamed)

  expect_s3_class(res, "tbl_df")
  expect_equal(nrow(res), length(queryIds))
  expect_equal(res$ids, queryIds)

  # Row 1 & 6: GS1 UDI pacemaker
  expect_equal(res$manufacturer_name[[1L]], "Medtronic, Inc.")
  expect_equal(res$trade_name[[1L]], "Micra AV")
  expect_equal(res$device_class[[1L]], "Class III")
  expect_equal(res$emdn_category[[1L]], "J - Active-Implantable Devices")
  expect_true(res$is_implantable[[1L]])
  expect_true(res$is_active[[1L]])
  expect_false(res$is_software[[1L]])
  expect_equal(res$trade_name[[6L]], "Micra AV")

  # Row 2: IVDR Class C strips
  expect_equal(res$device_class[[2L]], "IVD (Class C)")
  expect_equal(res$emdn_category[[2L]], "W - In Vitro Diagnostic Medical Devices")
  expect_true(is.na(res$is_implantable[[2L]]))
  expect_true(is.na(res$is_active[[2L]]))

  # Row 3: HIBCC SaMD
  expect_equal(res$trade_name[[3L]], "StrokeTriage AI")
  expect_true(res$is_software[[3L]])

  # Row 4: Basic UDI legacy IVDD
  expect_equal(res$trade_name[[4L]], "Flowflex")
  expect_equal(res$risk_class[[4L]], "IVD General")
  expect_true(is.na(res$device_class[[4L]]))

  # Row 5: Dual MDD (Class IIb) + MDR (Class III) -> prefers current MDR Class III
  expect_equal(res$device_class[[5L]], "Class III")
  expect_match(res$legislation[[5L]], "MDR")

  # Rows 7-9: Unmatched / empty / NA return NA metadata cleanly
  expect_true(all(is.na(res$device_class[7:9])))
  expect_true(all(is.na(res$trade_name[7:9])))
})

test_that("lookupEudamedDevice handles empty, all-invalid, and bad eudamed args", {
  mockDir <- make_mock_eudamed_dir()
  on.exit(unlink(mockDir, recursive = TRUE), add = TRUE)

  con <- buildEudamedDb(path = mockDir)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  eudamed <- eudamedFromCon(con)

  expect_error(lookupEudamedDevice("00884521062852", list()), "eudamed_ref")

  emptyRes <- lookupEudamedDevice(character(0L), eudamed = eudamed)
  expect_equal(nrow(emptyRes), 0L)
  expect_true(all(c("ids", "device_class", "emdn_category", "is_software") %in% names(emptyRes)))

  badRes <- lookupEudamedDevice(c("", NA_character_, "!!!"), eudamed = eudamed)
  expect_equal(nrow(badRes), 3L)
  expect_true(all(is.na(badRes$device_class)))
})

test_that("lookupEudamedDevice matches literal primary_di before UDI parsing and returns per-DI attributes", {
  tmpDir <- tempfile("eudamed_per_di_")
  dir.create(tmpDir, recursive = TRUE)
  on.exit(unlink(tmpDir, recursive = TRUE), add = TRUE)

  refPayload <- list(
    by_code = list(
      RISK_CLASS_ID = list("2" = "Class IIa", "4" = "Class III"),
      APPLICABLE_LEGISLATION_ID = list(
        "10" = "MDR (REGULATION (EU) 2017/745 on medical devices)",
        "12" = "MDD (Directive 93/42/EEC on Medical Devices)"
      )
    )
  )
  jsonlite::write_json(
    refPayload,
    path = file.path(tmpDir, "reference_en.json"),
    auto_unbox = TRUE
  )

  records <- list(
    # 5-character DI (below detectIdType 6-char minimum)
    list(
      BASIC_UDI = "B-SHORT",
      PRIMARY_DI = "D1234",
      MF_SRN = "DE-MF-000010",
      MF_NAME = "ShortDI GmbH",
      TRADE_NAME = "ShortDI Probe",
      DEVICE_NAME = "Surgical Probe",
      NOMENCLATURE_CODE = "L0101",
      RISK_CLASS_ID = 2,
      APPLICABLE_LEGISLATION_ID = 10,
      LATEST_VERSION = 1,
      STERILE = 0,
      REUSABLE = 1,
      MEDICINAL_PRODUCT = 0
    ),
    # Hyphenated DI (rejected by alphanumeric-only detectIdType)
    list(
      BASIC_UDI = "B-HYPHEN",
      PRIMARY_DI = "D-12345",
      MF_SRN = "DE-MF-000011",
      MF_NAME = "HyphenDI GmbH",
      TRADE_NAME = "HyphenDI Guide",
      DEVICE_NAME = "Guidewire",
      NOMENCLATURE_CODE = "C0402",
      RISK_CLASS_ID = 4,
      APPLICABLE_LEGISLATION_ID = 10,
      LATEST_VERSION = 1,
      STERILE = 1,
      REUSABLE = 0,
      MEDICINAL_PRODUCT = 0
    ),
    # Literal '+' primary_di vs stripped HIBCC DI to confirm literal wins over UDI parsing
    list(
      BASIC_UDI = "B-LITPLUS",
      PRIMARY_DI = "+LIT01",
      MF_SRN = "DE-MF-000012",
      MF_NAME = "Literal Corp",
      TRADE_NAME = "Literal Plus Device",
      DEVICE_NAME = "Literal Device",
      NOMENCLATURE_CODE = "Z1101",
      RISK_CLASS_ID = 2,
      APPLICABLE_LEGISLATION_ID = 10,
      LATEST_VERSION = 1,
      STERILE = 1,
      REUSABLE = 0,
      MEDICINAL_PRODUCT = 0
    ),
    list(
      BASIC_UDI = "B-STRIPPED",
      PRIMARY_DI = "LIT01",
      MF_SRN = "DE-MF-000013",
      MF_NAME = "Stripped Corp",
      TRADE_NAME = "Stripped HIBCC Device",
      DEVICE_NAME = "Stripped Device",
      NOMENCLATURE_CODE = "Z1101",
      RISK_CLASS_ID = 2,
      APPLICABLE_LEGISLATION_ID = 10,
      LATEST_VERSION = 1,
      STERILE = 0,
      REUSABLE = 1,
      MEDICINAL_PRODUCT = 0
    ),
    # Three SKUs under one Basic UDI-DI with differing sterile/reusable/medicinal flags
    list(
      BASIC_UDI = "B-MIXED-SKU",
      PRIMARY_DI = "00999999000001",
      MF_SRN = "US-MF-000020",
      MF_NAME = "Mixed SKU Medical",
      TRADE_NAME = "FlexCath",
      DEVICE_NAME = "Catheter",
      NOMENCLATURE_CODE = "C0101",
      RISK_CLASS_ID = 4,
      APPLICABLE_LEGISLATION_ID = 10,
      LATEST_VERSION = 1,
      STERILE = 1,
      REUSABLE = 0,
      MEDICINAL_PRODUCT = 0
    ),
    list(
      BASIC_UDI = "B-MIXED-SKU",
      PRIMARY_DI = "00999999000002",
      MF_SRN = "US-MF-000020",
      MF_NAME = "Mixed SKU Medical",
      TRADE_NAME = "FlexCath",
      DEVICE_NAME = "Catheter",
      NOMENCLATURE_CODE = "C0101",
      RISK_CLASS_ID = 4,
      APPLICABLE_LEGISLATION_ID = 10,
      LATEST_VERSION = 1,
      STERILE = 0,
      REUSABLE = 1,
      MEDICINAL_PRODUCT = 0
    ),
    list(
      BASIC_UDI = "B-MIXED-SKU",
      PRIMARY_DI = "00999999000003",
      MF_SRN = "US-MF-000020",
      MF_NAME = "Mixed SKU Medical",
      TRADE_NAME = "FlexCath",
      DEVICE_NAME = "Catheter",
      NOMENCLATURE_CODE = "C0101",
      RISK_CLASS_ID = 4,
      APPLICABLE_LEGISLATION_ID = 10,
      LATEST_VERSION = 1
    )
  )

  writeLines(
    vapply(records, \(r) jsonlite::toJSON(r, auto_unbox = TRUE), character(1L)),
    file.path(tmpDir, "eudamed-udi-full.jsonl")
  )

  con <- buildEudamedDb(path = tmpDir)
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  eudamed <- eudamedFromCon(con)

  # Mixed-SKU family collapsed into 1 family row with sku_count = 3
  fams <- dplyr::collect(eudamed$device_families)
  mixedFam <- fams[fams$basic_udi == "B-MIXED-SKU", , drop = FALSE]
  expect_equal(nrow(mixedFam), 1L)
  expect_equal(mixedFam$sku_count, 3L)

  queryIds <- c(
    "D1234",                               # 1: 5-char literal primary_di
    "  D-12345  ",                         # 2: padded hyphenated literal primary_di
    "+LIT01",                              # 3: literal primary_di beats HIBCC strip
    "+LIT01/$$260101",                     # 4: full HIBCC UDI parses to LIT01
    "00999999000001",                      # 5: sterile=TRUE, reusable=FALSE
    "00999999000002",                      # 6: sterile=FALSE, reusable=TRUE
    "(01)00999999000002(17)260101",        # 7: parsed GS1 UDI keeps DI-2's own flags
    "00999999000003",                      # 8: NA flags stay NA (not sibling TRUE)
    "B-MIXED-SKU",                         # 9: Basic UDI fallback uses bool_or()
    "D-12345"                              # 10: duplicate order preserved
  )

  res <- lookupEudamedDevice(queryIds, eudamed = eudamed)

  expect_equal(nrow(res), length(queryIds))
  expect_equal(res$ids, queryIds)

  # 5-char & hyphenated DIs match
  expect_equal(res$trade_name[[1L]], "ShortDI Probe")
  expect_equal(res$device_class[[1L]], "Class IIa")
  expect_equal(res$trade_name[[2L]], "HyphenDI Guide")
  expect_equal(res$device_class[[2L]], "Class III")
  expect_equal(res$trade_name[[10L]], "HyphenDI Guide")

  # Literal primary_di takes precedence over UDI parsing
  expect_equal(res$trade_name[[3L]], "Literal Plus Device")
  expect_equal(res$trade_name[[4L]], "Stripped HIBCC Device")

  # Each DI returns its own source sterile/reusable/medicinal attributes
  expect_true(res$sterile[[5L]])
  expect_false(res$reusable[[5L]])
  expect_false(res$medicinal[[5L]])

  expect_false(res$sterile[[6L]])
  expect_true(res$reusable[[6L]])
  expect_false(res$medicinal[[6L]])

  expect_false(res$sterile[[7L]])
  expect_true(res$reusable[[7L]])
  expect_false(res$medicinal[[7L]])

  expect_true(is.na(res$sterile[[8L]]))
  expect_true(is.na(res$reusable[[8L]]))
  expect_true(is.na(res$medicinal[[8L]]))

  # Basic UDI-DI fallback uses documented bool_or() aggregation across family SKUs
  expect_true(res$sterile[[9L]])
  expect_true(res$reusable[[9L]])
  expect_false(res$medicinal[[9L]])
})
