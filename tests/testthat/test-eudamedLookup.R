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
