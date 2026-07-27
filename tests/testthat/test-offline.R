# Offline-safe tests (no network): constants and pure helpers.

test_that("file map is complete and named", {
  expect_true(all(c("core_min", "core", "linked", "base",
                    "issues", "summary", "layers", "parties",
                    "manifest") %in% names(tbmmR:::.tbmm_files)))
})

test_that("cache dir is version-scoped and creatable", {
  withr_root <- file.path(tempdir(), "tbmmR-test-cache")
  old <- options(tbmmR.cache = withr_root); on.exit(options(old))
  d1 <- tbmm_cache_dir()
  d2 <- tbmm_cache_dir("12345")
  expect_true(dir.exists(d1))
  expect_true(dir.exists(d2))
  expect_equal(basename(d2), "12345")
})

test_that("record resolution honours option and argument", {
  old <- options(tbmmR.record = "999"); on.exit(options(old))
  expect_equal(tbmmR:::.tbmm_resolve_record(), "999")
  expect_equal(tbmmR:::.tbmm_resolve_record("111"), "111")
})

test_that("unconfigured record gives an informative error", {
  old <- options(tbmmR.record = NULL); on.exit(options(old))
  if (grepl("^FILL", tbmmR:::.tbmm_default_record))
    expect_error(tbmm_download("core_min"), "no Zenodo record configured")
  else
    succeed("package is configured with a real record id")
})

test_that("manifest lookup matches on basename", {
  man <- data.frame(file = c("data/x.parquet", "metadata/y.csv"),
                    sha256 = c("aaa", "bbb"))
  expect_equal(tbmmR:::.tbmm_manifest_sha(man, "x.parquet"), "aaa")
  expect_true(is.na(tbmmR:::.tbmm_manifest_sha(man, "z.parquet")))
  expect_true(is.na(tbmmR:::.tbmm_manifest_sha(NULL, "x.parquet")))
})

test_that("tbmm_clean filters and messages", {
  df <- data.frame(
    flagged = c(TRUE, FALSE, FALSE),
    meclis_turu = c("TBMM", "SENATO", "MILLET"),
    final_confidence = c("HIGH", "HIGH", "MEDIUM"))
  expect_message(out <- tbmm_clean(df))
  expect_equal(nrow(out), 1)
})
