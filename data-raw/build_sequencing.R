##################################################
## Build data/sequencing.csv: sequencing data available for each line
##
## Run from the repository root, after data-raw/build_data.R:
##   Rscript data-raw/build_sequencing.R          # refresh SoyBase lists
##   Rscript data-raw/build_sequencing.R offline  # reuse data-raw/sequencing/
##
## Inputs (data-raw/sequencing/):
##   soybase_genomes.tsv, soybase_panels.tsv  SoyBase Data Store genome
##       READMEs and resequencing/genotyping panel sample lists, written
##       by fetch_soybase_sequencing()
##   ena_runs_by_sample.tsv.gz, ena_assemblies.tsv.gz  NCBI SRA/Assembly
##       records via ENA, written by fetch_ena.py. The GitHub workflow
##       .github/workflows/fetch-sequencing.yml refreshes these monthly;
##       run `python3 data-raw/sequencing/fetch_ena.py` to do it by hand.
##
## Output: data/sequencing.csv, one row per line x record with columns
##   line, category (assembly, long_read, short_read, genotyping, other),
##   source, dataset, detail, accession, url, citation, matched_on
##################################################

for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f)

args <- commandArgs(trailingOnly = TRUE)
src <- "data-raw/sequencing"

if (!"offline" %in% args) fetch_soybase_sequencing(src)
if (!file.exists(file.path(src, "ena_runs_by_sample.tsv.gz"))) {
  message("No ENA download in ", src, "; building from SoyBase sources only.")
}

lines <- readr::read_csv("data/lines.csv", col_types = readr::cols(.default = "c"), na = "") |>
  transmute(id = individual, pi_number, synonyms)

seq <- build_sequencing_table(lines, src)
readr::write_csv(seq, "data/sequencing.csv", na = "")

summary <- seq |>
  group_by(category) |>
  summarise(records = n(), lines = n_distinct(line), .groups = "drop")
capture.output({
  for (f in c("SOYBASE_SOURCE.txt", "ENA_SOURCE.txt")) {
    p <- file.path(src, f)
    if (file.exists(p)) cat(readLines(p), sep = "\n")
  }
  cat("\nLines with any sequencing data:", n_distinct(seq$line), "\n")
  print(as.data.frame(summary))
}, file = "data/sequencing_profile.txt")

message("Wrote ", nrow(seq), " sequencing records for ", n_distinct(seq$line), " lines.")
