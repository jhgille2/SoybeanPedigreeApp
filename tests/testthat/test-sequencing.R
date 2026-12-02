for (f in list.files(test_path("..", "..", "R"), pattern = "\\.R$", full.names = TRUE)) source(f)

lines <- tibble::tribble(
  ~id,           ~pi_number,  ~synonyms,
  "Williams 82", "PI548585",  "PI 548585; Winchester",
  "Winchester",  "PI548610",  "PI 548610",
  "Lee",         "PI559369",  "R64-501; PI 559369",
  "Lee 68",      NA,          "Lee",
  "149",         NA,          NA,
  "Essex",       "PI548667",  NA
)
keys <- line_keys(lines)

test_that("names are compared ignoring case, spaces and punctuation", {
  expect_equal(name_key(c("PI 518671", "Williams-82", "wm82")), c("PI518671", "WILLIAMS82", "WM82"))
})

test_that("a line's own name beats another line's synonym", {
  expect_equal(keys$line[keys$key == "LEE"], "Lee")
  expect_equal(keys$line[keys$key == "WINCHESTER"], "Winchester")
  expect_equal(keys$line[keys$key == "WM82"], "Williams 82")
})

test_that("records match by name before PI, and short or numeric labels are ignored", {
  rec <- tibble::tibble(
    label = c("Williams 82", "Essex", "149", "Lee"),
    pi_label = c("PI548610", NA, NA, NA),
    category = "short_read", source = "test", dataset = "d", detail = "x",
    accession = c("a", "b", "c", "d"), url = "u", citation = NA_character_
  )
  m <- match_sequencing(rec, keys)
  expect_equal(m$line, c("Williams 82", "Essex", "Lee"))
  expect_match(m$matched_on[1], "^name: Williams 82")
})

test_that("a record found only by PI number says so", {
  rec <- tibble::tibble(label = "7193", pi_label = "PI 548667", category = "genotyping",
                        source = "test", dataset = "d", detail = "x", accession = "a",
                        url = "u", citation = NA_character_)
  m <- match_sequencing(rec, keys)
  expect_equal(m$line, "Essex")
  expect_equal(m$matched_on, "PI number: PI 548667 (listed as 7193)")
})

test_that("ENA runs are sorted into long reads, short reads, genotyping and other", {
  expect_equal(
    ena_category(c("PACBIO_SMRT", "OXFORD_NANOPORE", "ILLUMINA", "ILLUMINA", "ILLUMINA", "ILLUMINA"),
                 c("WGS", "WGS", "WGS", "RAD-Seq", "RNA-Seq", "OTHER"),
                 c("GENOMIC", "GENOMIC", "GENOMIC", "GENOMIC", "TRANSCRIPTOMIC", "GENOMIC")),
    c("long_read", "long_read", "short_read", "genotyping", "other", "short_read")
  )
})

test_that("ENA records match through any name field, preferring cultivar", {
  runs <- tibble::tibble(
    sample_accession = c("SAMN1", "SAMN2"), secondary_sample_accession = NA_character_,
    study_accession = "PRJNA1", study_title = "Resequencing",
    instrument_platform = "ILLUMINA", instrument_model = "Illumina HiSeq 2500",
    library_strategy = "WGS", library_source = "GENOMIC", n_runs = c("2", "1"),
    bases = c("3000000000", "1"), cultivar = c("Williams 82", NA),
    sample_title = c("Lee", "Essex"), sample_alias = c("x", "PI 548667 rep1")
  )
  r <- ena_run_records(runs)
  m <- match_sequencing(r, keys)
  expect_equal(m$line, c("Williams 82", "Essex"))
  expect_match(m$detail[1], "Illumina HiSeq 2500, WGS, 2 runs, 3.0 Gb")
  expect_equal(m$url[1], "https://www.ncbi.nlm.nih.gov/sra/?term=SAMN1")
})

test_that("PI numbers inside progeny or cross descriptions are not matched", {
  runs <- tibble::tibble(
    sample_accession = c("SAMN3", "SAMN4"), secondary_sample_accession = NA_character_,
    study_accession = "PRJNA2", study_title = NA_character_,
    instrument_platform = "ILLUMINA", instrument_model = NA_character_,
    library_strategy = "WGS", library_source = "GENOMIC", n_runs = "1", bases = "1",
    cultivar = c("Glycine max", NA), sample_title = c("RIL 10783 (Costaud x PI 548667)", "PI 548667 rep1")
  )
  m <- match_sequencing(ena_run_records(runs), keys)
  expect_equal(m$accession, "SAMN4")
})

test_that("assembly descriptions reveal long-read technology", {
  expect_equal(long_read_tech(c("47x of CCS PACBIO coverage", "Oxford Nanopore and Hi-C", "Illumina only")),
               c("PacBio", "Oxford Nanopore", NA))
})

test_that("summary counts lines with each kind of data", {
  seq <- tibble::tibble(line = c("A", "A", "B"), category = c("assembly", "short_read", "short_read"))
  s <- sequencing_summary(seq, c("A", "B", "C"))
  expect_equal(s$lines[s$category == "short_read"], 2)
  expect_equal(s$n[s$category == "long_read"], 0)
})
