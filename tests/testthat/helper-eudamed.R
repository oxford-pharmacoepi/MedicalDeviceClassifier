make_mock_eudamed_dir <- function() {
  tmpDir <- tempfile("eudamed_mock_")
  dir.create(tmpDir, recursive = TRUE)

  refPayload <- list(
    fetched_utc = "2026-12-04T05:30:00Z",
    total_rows = 12L,
    by_code = list(
      RISK_CLASS_ID = list(
        "1" = "Class I",
        "2" = "Class IIa",
        "3" = "Class IIb",
        "4" = "Class III",
        "5" = "Class C",
        "6" = "IVD General",
        "7" = "AIMDD"
      ),
      APPLICABLE_LEGISLATION_ID = list(
        "10" = "MDR (REGULATION (EU) 2017/745 on medical devices)",
        "11" = "IVDR (REGULATION (EU) 2017/746 on in vitro diagnostic medical devices)",
        "12" = "MDD (Directive 93/42/EEC on Medical Devices)",
        "13" = "IVDD (Directive 98/79/EC on in vitro Diagnostic Medical Devices)",
        "14" = "AIMDD (Directive 90/385/EEC - Active Implantable Medical Devices)"
      ),
      SPECIAL_DEVICE_TYPE_ID = list(
        "20" = "Software"
      ),
      STATUS_ID = list(
        "30" = "Registered"
      )
    )
  )
  jsonlite::write_json(
    refPayload,
    path = file.path(tmpDir, "reference_en.json"),
    auto_unbox = TRUE,
    pretty = TRUE
  )

  metaPayload <- list(
    url = "https://api.datalake.sante.service.ec.europa.eu/eudamed-udi-full/?format=json&api-version=v1.0",
    etag = "\"abc123\"",
    last_modified = "Fri, 04 Dec 2026 05:28:13 GMT",
    downloaded_at = "2026-12-04T05:30:00Z"
  )
  jsonlite::write_json(
    metaPayload,
    path = file.path(tmpDir, "eudamed-udi-full.meta.json"),
    auto_unbox = TRUE,
    pretty = TRUE
  )

  records <- list(
    # 1 & 2: Two SKUs of the same MDR Class III pacemaker family
    list(
      BASIC_UDI = "00884521MICRAAV",
      PRIMARY_DI = "00884521062852",
      MF_SRN = "US-MF-000001",
      MF_NAME = "Medtronic, Inc.",
      TRADE_NAME = "Micra AV",
      DEVICE_NAME = "Leadless Pacemaker",
      DEVICE_MODEL = "MC1AVR1",
      REFERENCE = "MC1AVR1-01",
      NOMENCLATURE_CODE = "J01010302",
      RISK_CLASS_ID = 4,
      APPLICABLE_LEGISLATION_ID = 10,
      STATUS_ID = 30,
      LATEST_VERSION = 1,
      ACTIVE = 1,
      IMPLANTABLE = 1,
      STERILE = 1,
      REUSABLE = 0,
      MEDICINAL_PRODUCT = 0
    ),
    list(
      BASIC_UDI = "00884521MICRAAV",
      PRIMARY_DI = "00884521062853",
      MF_SRN = "US-MF-000001",
      MF_NAME = "Medtronic, Inc.",
      TRADE_NAME = "Micra AV",
      DEVICE_NAME = "Leadless Pacemaker",
      DEVICE_MODEL = "MC1AVR2",
      REFERENCE = "MC1AVR2-01",
      NOMENCLATURE_CODE = "J01010302",
      RISK_CLASS_ID = 4,
      APPLICABLE_LEGISLATION_ID = 10,
      STATUS_ID = 30,
      LATEST_VERSION = 1,
      ACTIVE = 1,
      IMPLANTABLE = 1,
      STERILE = 1,
      REUSABLE = 0,
      MEDICINAL_PRODUCT = 0
    ),
    # 3: Superseded old version (LATEST_VERSION = 0) — must be skipped
    list(
      BASIC_UDI = "00884521MICRAAV",
      PRIMARY_DI = "00884521062899",
      MF_SRN = "US-MF-000001",
      MF_NAME = "Medtronic, Inc.",
      TRADE_NAME = "Micra AV Old",
      DEVICE_NAME = "Leadless Pacemaker",
      NOMENCLATURE_CODE = "J01010302",
      RISK_CLASS_ID = 4,
      APPLICABLE_LEGISLATION_ID = 10,
      LATEST_VERSION = 0,
      ACTIVE = 1,
      IMPLANTABLE = 1
    ),
    # 4: IVDR Class C glucose test strips (ACTIVE & IMPLANTABLE null)
    list(
      BASIC_UDI = "5021791GLUCOSE",
      PRIMARY_DI = "05021791000011",
      MF_SRN = "GB-MF-000002",
      MF_NAME = "Abbott Diabetes Care Ltd",
      TRADE_NAME = "FreeStyle Optium",
      DEVICE_NAME = "Blood Glucose Test Strips",
      NOMENCLATURE_CODE = "W0101060101",
      RISK_CLASS_ID = 5,
      APPLICABLE_LEGISLATION_ID = 11,
      STATUS_ID = 30,
      LATEST_VERSION = 1
    ),
    # 5: Standalone SaMD software (MDR Class IIa)
    list(
      BASIC_UDI = "4048223SAMDAI",
      PRIMARY_DI = "H123SAMD01",
      MF_SRN = "DE-MF-000003",
      MF_NAME = "BrainAI GmbH",
      TRADE_NAME = "StrokeTriage AI",
      DEVICE_NAME = "CT Triage Software",
      NOMENCLATURE_CODE = "Z110692",
      RISK_CLASS_ID = 2,
      APPLICABLE_LEGISLATION_ID = 10,
      SPECIAL_DEVICE_TYPE_ID = 20,
      STATUS_ID = 30,
      LATEST_VERSION = 1,
      ACTIVE = 1,
      IMPLANTABLE = 0
    ),
    # 6: Legacy IVDD record — risk_class preserved, device_class stays NA
    list(
      BASIC_UDI = "B-IVDD-LEGACY",
      PRIMARY_DI = "06912345000019",
      MF_SRN = "CN-MF-000004",
      MF_NAME = "Acon Biotech",
      TRADE_NAME = "Flowflex",
      DEVICE_NAME = "SARS-CoV-2 Antigen Rapid Test",
      NOMENCLATURE_CODE = "W0105090501",
      RISK_CLASS_ID = 6,
      APPLICABLE_LEGISLATION_ID = 13,
      STATUS_ID = 30,
      LATEST_VERSION = 1
    ),
    # 7 & 8: Same primary_di registered under both legacy MDD and current MDR
    list(
      BASIC_UDI = "00705031MESH",
      PRIMARY_DI = "00705031000015",
      MF_SRN = "US-MF-000005",
      MF_NAME = "Ethicon, LLC",
      TRADE_NAME = "PROLENE Mesh",
      DEVICE_NAME = "Surgical Mesh",
      NOMENCLATURE_CODE = "P900202",
      RISK_CLASS_ID = 3,
      APPLICABLE_LEGISLATION_ID = 12,
      STATUS_ID = 30,
      LATEST_VERSION = 1,
      ACTIVE = 0,
      IMPLANTABLE = 1
    ),
    list(
      BASIC_UDI = "00705031MESH",
      PRIMARY_DI = "00705031000015",
      MF_SRN = "US-MF-000005",
      MF_NAME = "Ethicon, LLC",
      TRADE_NAME = "PROLENE Mesh",
      DEVICE_NAME = "Surgical Mesh",
      NOMENCLATURE_CODE = "P900202",
      RISK_CLASS_ID = 4,
      APPLICABLE_LEGISLATION_ID = 10,
      STATUS_ID = 30,
      LATEST_VERSION = 1,
      ACTIVE = 0,
      IMPLANTABLE = 1
    )
  )

  lines <- vapply(
    records,
    \(r) jsonlite::toJSON(r, auto_unbox = TRUE),
    character(1L)
  )
  gzCon <- gzfile(file.path(tmpDir, "eudamed-udi-full.json.gz"), open = "wt")
  writeLines(lines, gzCon)
  close(gzCon)

  tmpDir
}
