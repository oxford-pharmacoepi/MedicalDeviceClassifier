# Package index

### AccessGUDID

- [`buildGudidDb()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/buildGudidDb.md)
  : Create a DuckDB database from AccessGUDID text files
- [`createGudidBenchmark()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/createGudidBenchmark.md)
  : Create a benchmark dataset from an AccessGUDID database
- [`downloadGudid()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/downloadGudid.md)
  : Download the latest AccessGUDID release, SNOMED CT mappings, and FDA
  device classifications
- [`gudidFromCon()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/gudidFromCon.md)
  : Create single reference to tables in an AccessGUDID database
- [`lookupGudidDevice()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/lookupGudidDevice.md)
  : Look up device metadata from a local AccessGUDID database
- [`lookupGudidGmdn()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/lookupGudidGmdn.md)
  : Look up GMDN terms from a local AccessGUDID database
- [`lookupGudidSnomed()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/lookupGudidSnomed.md)
  : Look up SNOMED CT mappings from a local AccessGUDID database

### DM+D

- [`buildDmdDb()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/buildDmdDb.md)
  : Create a DuckDB database from NHS dm+d XML files
- [`dmdFromCon()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/dmdFromCon.md)
  : Create single reference to tables in an NHS dm+d database
- [`downloadDmd()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/downloadDmd.md)
  : Download the latest NHS dm+d release (and optional dm+d bonus
  mappings)
- [`lookupDmdDevice()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/lookupDmdDevice.md)
  : Look up device and product metadata from a local NHS dm+d database

### Classifying mecidal devices

- [`classifyMedicalDevices()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/classifyMedicalDevices.md)
  : Classify medical devices
- [`device_test_set`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/device_test_set.md)
  : Example medical devices and non-device clinical products
- [`evaluateDeviceClassifier()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/evaluateDeviceClassifier.md)
  : Evaluate an LLM on the medical device classification benchmark

### Mapping medical devices

- [`buildDeviceConceptStore()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/buildDeviceConceptStore.md)
  : Build a Ragnar Embedding Store for Standard OMOP Device Concepts
- [`evaluateDeviceConceptMapper()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/evaluateDeviceConceptMapper.md)
  : Evaluate concept mapping on a labelled medical device benchmark
- [`mapDeviceConcepts()`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/mapDeviceConcepts.md)
  : Map free-text medical device names to standard OMOP concept IDs
- [`mapping_test_set`](https://oxford-pharmacoepi.github.io/MedicalDeviceClassifier/reference/mapping_test_set.md)
  : Example mappings of medical devices to SNOMED concepts
