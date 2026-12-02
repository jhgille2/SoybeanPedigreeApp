##################################################
## Sequencing data available for each line
##
## Collects genome assemblies, long reads, short reads and SNP
## genotyping for the lines in the pedigree from:
##   - SoyBase Data Store (data.soybase.org): genome assemblies and the
##     resequencing / genotyping panels in Glycine/max/diversity
##   - ENA, which mirrors every INSDC record (NCBI SRA, BioSample and
##     Assembly), downloaded by data-raw/sequencing/fetch_ena.py
## and matches them to lines by PI number, name and synonym.
##################################################

library(dplyr)
library(stringr)
library(purrr)

soybase_datastore <- "https://data.soybase.org/Glycine/max"

# Kinds of sequencing data, in the order the app shows them.
sequencing_categories <- c(
  assembly   = "Genome assembly",
  long_read  = "Long reads",
  short_read = "Short reads (whole genome)",
  genotyping = "SNP genotyping (array or GBS)",
  other      = "Other sequencing (RNA-seq etc.)"
)

# SoyBase diversity collections whose sample lists name the lines they
# hold. `reader` turns the downloaded list into sample_id, name,
# pi_number and detail columns.
soybase_panels <- tibble::tribble(
  ~dataset,                                   ~category,    ~method,                              ~file,
  "Wm82.gnm2.div.Valliyodan_Brown_2021",       "short_read", "Whole-genome resequencing (USB 481)", "USB481_list.txt.gz",
  "Wm82.gnm2.div.Zhang_Jiang_2020",            "short_read", "Whole-genome resequencing (1,556 accessions)", "info_accessions.txt.gz",
  "Wm82.gnm2.div.Torkamaneh_Laroche_2019",     "short_read", "Whole-genome resequencing (GmHapMap)", "AccessionTable.txt.gz",
  "Wm82.gnm2.div.Torkamaneh_Laroche_2017",     "short_read", "Whole-genome resequencing (102 Canadian lines)", "SNPdata.vcf.gz",
  "Wm82.gnm2.div.dosSantos_Valliyodan_2016",   "short_read", "Whole-genome resequencing (28 Brazilian cultivars)", "CultivarList.txt.gz",
  "Wm82.gnm2.div.Song_Hyten_2015",             "genotyping", "SoySNP50K array (USDA collection)", "PIconversion.txt.gz",
  "Wm82.gnm2.div.Wei_Mesquita_2017",           "genotyping", "Genotyping by sequencing (374 lines)", "CultivarList.txt.gz",
  "Wm82.gnm2.div.Song_Yan_2017",               "genotyping", "SoyNAM6K array (NAM parents)", "SNPdata.parents.vcf.gz"
)

soybase_panel_url <- function(dataset) {
  sprintf("%s/diversity/%s/", soybase_datastore, dataset)
}

# Sample names from a VCF header. Only the first few MB are downloaded:
# the header is at the top, and gzfile() reads a truncated (b)gzip file.
vcf_samples <- function(url, bytes = 8e6) {
  tmp <- tempfile(fileext = ".vcf.gz")
  on.exit(unlink(tmp))
  h <- curl::new_handle()
  curl::handle_setheaders(h, Range = sprintf("bytes=0-%d", as.integer(bytes)))
  curl::curl_download(url, tmp, handle = h, quiet = TRUE)
  con <- gzfile(tmp, "r")
  on.exit(close(con), add = TRUE)
  repeat {
    l <- suppressWarnings(readLines(con, n = 1, warn = FALSE))
    if (!length(l)) return(character())
    if (startsWith(l, "#CHROM")) return(str_remove(str_split(l, "\t")[[1]][-(1:9)], "^Parent-"))
  }
}

read_tab <- function(path, skip = 0) {
  readr::read_tsv(path, skip = skip, col_types = readr::cols(.default = "c"),
                  na = c("", "NA"), progress = FALSE, show_col_types = FALSE,
                  name_repair = "unique_quiet")
}

# One reader per panel list layout: returns sample_id, name, pi_number, detail.
read_panel_list <- function(dataset, path) {
  is_pi <- function(x) str_detect(coalesce(x, ""), "^PI ?\\d")
  if (str_ends(path, "vcf.gz")) {
    s <- vcf_samples(path)
    return(tibble(sample_id = s, name = s, pi_number = NA_character_, detail = NA_character_))
  }
  switch(
    dataset,
    "Wm82.gnm2.div.Valliyodan_Brown_2021" = {
      raw <- readLines(gzfile(path), warn = FALSE)
      start <- which(str_detect(raw, "^Sequence Identifier"))[1]
      f <- str_split_fixed(raw[(start + 1):length(raw)], "\t", 5)[, 1:4, drop = FALSE]
      x <- tibble(sample_id = str_squish(f[, 1]), pi_number = na_if(str_squish(f[, 2]), ""),
                  name = na_if(str_squish(f[, 3]), ""), coverage = str_squish(f[, 4]))
      x |> filter(!is.na(sample_id), str_detect(sample_id, "^[A-Z]+-?\\d")) |>
        transmute(sample_id, name, pi_number, detail = paste0(coverage, " coverage"))
    },
    "Wm82.gnm2.div.Zhang_Jiang_2020" = {
      x <- read_tab(path)
      names(x)[1:3] <- c("sample_id", "pi_number", "name")
      x |> transmute(sample_id, name, pi_number = if_else(is_pi(pi_number), pi_number, NA_character_),
                     detail = NA_character_)
    },
    "Wm82.gnm2.div.Torkamaneh_Laroche_2019" = {
      x <- read_tab(path)
      names(x)[c(1, 2, 4)] <- c("sample_id", "label", "coverage")
      x |> transmute(sample_id,
                     name = if_else(is_pi(label), NA_character_, label),
                     pi_number = if_else(is_pi(label), label, NA_character_),
                     detail = paste0(coverage, "x coverage"))
    },
    "Wm82.gnm2.div.Song_Hyten_2015" = {
      x <- read_tab(path)
      names(x)[1:2] <- c("pi_number", "name")
      x |> transmute(sample_id = pi_number, name, pi_number, detail = NA_character_)
    },
    {
      # Two columns: code, name (the name may itself be a PI number).
      x <- read_tab(path)
      names(x)[1:2] <- c("sample_id", "label")
      x |> distinct(sample_id, label) |>
        transmute(sample_id,
                  name = if_else(is_pi(label), NA_character_, label),
                  pi_number = if_else(is_pi(label), label, NA_character_),
                  detail = NA_character_)
    }
  )
}

# Download the SoyBase sample lists and genome READMEs into `dest`.
fetch_soybase_sequencing <- function(dest = "data-raw/sequencing") {
  dir.create(dest, recursive = TRUE, showWarnings = FALSE)

  panels <- pmap_dfr(soybase_panels, function(dataset, category, method, file) {
    url <- paste0(soybase_panel_url(dataset), "glyma.", dataset, ".", file)
    path <- url
    if (!str_ends(file, "vcf.gz")) {
      path <- tempfile(fileext = ".gz")
      utils::download.file(url, path, quiet = TRUE, mode = "wb")
    }
    read_panel_list(dataset, path) |>
      mutate(dataset = dataset, category = category, method = method, .before = 1)
  })
  readr::write_tsv(panels, file.path(dest, "soybase_panels.tsv.gz"), na = "")

  # Every genome assembly directory has a README with the genotype name
  # and how it was sequenced.
  listing <- paste(readLines(paste0(soybase_datastore, "/genomes/"), warn = FALSE), collapse = "\n")
  dirs <- unique(str_match_all(listing, 'href="/Glycine/max/genomes/([^/"]+)/"')[[1]][, 2])
  dirs <- dirs[!is.na(dirs)]
  genomes <- map_dfr(dirs, function(d) {
    y <- tryCatch(
      yaml::read_yaml(sprintf("%s/genomes/%s/README.%s.yml", soybase_datastore, d, d)),
      error = function(e) NULL
    )
    if (is.null(y)) return(NULL)
    tibble(dataset = d,
           genotype = paste(unlist(y$genotype), collapse = "; "),
           synopsis = y$synopsis %||% NA_character_,
           description = y$description %||% NA_character_,
           publication_doi = as.character(y$publication_doi %||% NA_character_),
           dataset_doi = as.character(y$dataset_doi %||% NA_character_))
  })
  readr::write_tsv(genomes, file.path(dest, "soybase_genomes.tsv"), na = "")

  writeLines(c(
    paste("source:", soybase_datastore, "(genomes/ and diversity/)"),
    paste("fetched:", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"))
  ), file.path(dest, "SOYBASE_SOURCE.txt"))
  invisible(list(panels = panels, genomes = genomes))
}

`%||%` <- function(a, b) if (is.null(a)) b else a

# ---- Turning source tables into one record table ----------------------

# How a genome was sequenced, from free-text README descriptions.
long_read_tech <- function(text) {
  t <- str_to_lower(coalesce(text, ""))
  case_when(
    str_detect(t, "nanopore|\\bont\\b|promethion|minion") & str_detect(t, "pacbio|smrt|hifi|ccs") ~ "PacBio and Nanopore",
    str_detect(t, "nanopore|\\bont\\b|promethion|minion") ~ "Oxford Nanopore",
    str_detect(t, "pacbio|smrt|hifi|\\bccs\\b|single.molecule real.time") ~ "PacBio",
    TRUE ~ NA_character_
  )
}

soybase_genome_records <- function(genomes) {
  if (is.null(genomes) || !nrow(genomes)) return(empty_records())
  base <- genomes |>
    mutate(
      label = coalesce(na_if(genotype, ""), str_remove(dataset, "\\..*$")),
      url = sprintf("%s/genomes/%s/", soybase_datastore, dataset),
      tech = long_read_tech(description),
      citation = if_else(is.na(publication_doi), NA_character_,
                         paste0("https://doi.org/", publication_doi))
    )
  asm <- base |>
    transmute(label, category = "assembly", source = "SoyBase Data Store",
              dataset, detail = coalesce(synopsis, dataset),
              accession = dataset, url, citation)
  lr <- base |>
    filter(!is.na(tech)) |>
    transmute(label, category = "long_read", source = "SoyBase Data Store",
              dataset, detail = paste0(tech, " reads used for assembly ", dataset),
              accession = dataset, url = coalesce(citation, url), citation)
  bind_rows(asm, lr)
}

soybase_panel_records <- function(panels) {
  if (is.null(panels) || !nrow(panels)) return(empty_records())
  panels |>
    transmute(label = coalesce(name, pi_number), pi_label = pi_number,
              category, source = "SoyBase Data Store", dataset,
              detail = if_else(is.na(detail), method, paste0(method, ", ", detail)),
              accession = sample_id, url = soybase_panel_url(dataset),
              citation = NA_character_)
}

ena_name_fields <- c("cultivar", "variety", "strain", "isolate", "ecotype",
                     "sub_strain", "cultivar_name", "sample_title", "sample_alias")

# ENA platform + library strategy -> category.
ena_category <- function(platform, strategy, source) {
  platform <- str_to_upper(coalesce(platform, ""))
  strategy <- str_to_upper(coalesce(strategy, ""))
  source <- str_to_upper(coalesce(source, ""))
  genomic <- strategy %in% c("WGS", "WGA", "WCS", "WXS", "HI-C", "SYNTHETIC-LONG-READ",
                             "CLONE", "POOLCLONE", "FINISHING", "TARGETED-CAPTURE") |
    (strategy == "OTHER" & source == "GENOMIC")
  case_when(
    strategy %in% c("RAD-SEQ", "GBS") ~ "genotyping",
    genomic & platform %in% c("PACBIO_SMRT", "OXFORD_NANOPORE") ~ "long_read",
    genomic ~ "short_read",
    TRUE ~ "other"
  )
}

ncbi_sra_url <- function(acc) sprintf("https://www.ncbi.nlm.nih.gov/sra/?term=%s", acc)
ncbi_assembly_url <- function(acc) sprintf("https://www.ncbi.nlm.nih.gov/datasets/genome/%s/", acc)

format_bases <- function(b) {
  b <- suppressWarnings(as.numeric(b))
  case_when(is.na(b) | b == 0 ~ "",
            b >= 1e9 ~ sprintf("%.1f Gb", b / 1e9),
            TRUE ~ sprintf("%.0f Mb", b / 1e6))
}

# ENA runs aggregated by sample (see fetch_ena.py). Returns one record per
# candidate name field so matching can try each.
ena_run_records <- function(runs) {
  if (is.null(runs) || !nrow(runs)) return(empty_records())
  runs |>
    mutate(
      category = ena_category(instrument_platform, library_strategy, library_source),
      platform = str_replace_all(coalesce(instrument_model, instrument_platform), "_", " "),
      n = as.integer(n_runs),
      detail = str_squish(paste0(
        platform, ", ", library_strategy, ", ", n, if_else(n == 1, " run", " runs"),
        if_else(format_bases(bases) == "", "", paste0(", ", format_bases(bases))),
        if_else(is.na(study_title), "", paste0(" (", study_title, ")"))
      )),
      accession = coalesce(sample_accession, secondary_sample_accession),
      url = ncbi_sra_url(accession),
      dataset = study_accession,
      source = "INSDC (NCBI SRA / ENA)",
      citation = NA_character_
    ) |>
    ena_labels()
}

ena_assembly_records <- function(asm) {
  if (is.null(asm) || !nrow(asm)) return(empty_records())
  asm |>
    mutate(
      category = "assembly",
      detail = str_squish(paste0(coalesce(assembly_name, accession), " (",
                                 coalesce(assembly_level, ""), ") ",
                                 coalesce(assembly_title, ""))),
      url = ncbi_assembly_url(accession),
      dataset = coalesce(study_accession, accession),
      source = "INSDC (NCBI Assembly / ENA)",
      citation = NA_character_
    ) |>
    ena_labels()
}

# Give an ENA table one label per name field, plus any PI number written
# anywhere in those fields or the description.
ena_labels <- function(x) {
  x <- x |> mutate(.row = row_number())
  fields <- intersect(ena_name_fields, names(x))
  # Text about progeny or crosses ("RIL 10783 (Costaud x PI 494182)")
  # names a parent, not the plant sequenced, so no PI is taken from it.
  txt <- do.call(paste, c(x[c(fields, intersect("description", names(x)))], sep = " "))
  progeny <- str_detect(coalesce(txt, ""), regex("\\sx\\s|\u00d7|/|\\bRIL|\\bF[2-9]\\b|\\bcross|\\bprogeny|\\bpopulation|\\bmutant|\\bderived", ignore_case = TRUE))
  pis <- if_else(progeny, NA_character_, str_extract(txt, "\\bPI[ _-]?\\d{5,6}[A-Z]?\\b"))
  long <- tidyr::pivot_longer(x[c(".row", fields)], -".row",
                              names_to = "field", values_to = "label") |>
    filter(!is.na(label), label != "")
  keep <- c("category", "source", "dataset", "detail", "accession", "url", "citation")
  bind_rows(
    long,
    tibble(.row = seq_along(pis), field = "pi", label = pis) |> filter(!is.na(label))
  ) |>
    left_join(x[c(".row", keep)], by = ".row")
}

empty_records <- function() {
  tibble(label = character(), category = character(), source = character(),
         dataset = character(), detail = character(), accession = character(),
         url = character(), citation = character())
}

# ---- Matching records to lines -----------------------------------------

# Upper case, letters and digits only: "PI 518671" == "PI518671",
# "Williams-82" == "Williams 82".
name_key <- function(x) str_remove_all(str_to_upper(coalesce(x, "")), "[^A-Z0-9]")

# Short names used for assemblies that SoyBase lists under another name.
sequencing_aliases <- c(
  WM82 = "Williams 82", WM82ISU01 = "Williams 82", WM82NJAU = "Williams 82",
  WM82IGA1008 = "Williams 82", ZH13 = "Zhonghuang 13", ZH13IGA1005 = "Zhonghuang 13"
)

# Every key a line can be found by: its name, synonyms, PI number. Keys
# shared by more than one line are dropped as ambiguous.
line_keys <- function(lines) {
  nm <- tibble(line = lines$id, key = name_key(lines$id), how = "name")
  syn <- lines |>
    filter(!is.na(synonyms)) |>
    transmute(line = id, s = str_split(synonyms, ";\\s*")) |>
    tidyr::unnest(s) |>
    transmute(line, key = name_key(s), how = "synonym")
  pi <- lines |>
    filter(!is.na(pi_number)) |>
    transmute(line = id, key = name_key(pi_number), how = "PI number")
  al <- tibble(line = unname(sequencing_aliases), key = names(sequencing_aliases),
               how = "name") |>
    filter(line %in% lines$id)
  # A line's own name beats another line's synonym or PI number; keys
  # still shared at the same level are dropped as ambiguous.
  rank <- c(name = 1, `PI number` = 2, synonym = 3)
  bind_rows(nm, al, pi, syn) |>
    filter(nchar(key) >= 3) |>
    distinct(line, key, .keep_all = TRUE) |>
    group_by(key) |>
    filter(rank[how] == min(rank[how])) |>
    filter(n_distinct(line) == 1) |>
    slice(1) |>
    ungroup()
}

# Labels that are just a number, or one or two characters, are too easy
# to match by accident ("149", "C1"), so they are not used.
# Species names and placeholders are not line names, even where SoyBase
# has a line called "Glycine max".
not_line_names <- c("GLYCINEMAX", "GLYCINESOJA", "GMAX", "GSOJA", "SOYBEAN", "SOY", "WILD",
                    "CULTIVATED", "UNKNOWN", "MISSING", "NOTAPPLICABLE", "NOTCOLLECTED",
                    "NONE", "NULL", "LANDRACE", "CULTIVAR", "WILDTYPE", "CONTROL", "MOCK")
usable_label <- function(key) {
  nchar(key) >= 3 & str_detect(key, "[A-Z]") & !key %in% not_line_names
}

# Match records (with a `label` and optional `field`/`pi_label`) to lines.
# A record can be given as several rows, one per label, sharing a `.row`
# id (see ena_labels()); otherwise each row is its own record.
# A record matched through several fields keeps the most specific match:
# cultivar/variety names first, then PI numbers, then strain/isolate and
# sample titles. Names go first because SoyBase's PI synonyms are not
# always right (it lists Williams 82 as PI 548585; GRIN has PI 518671).
match_sequencing <- function(records, keys) {
  if (!"field" %in% names(records)) records$field <- "name"
  records <- records |> mutate(.rec = if (".row" %in% names(records)) .row else row_number())
  # The label shown when a record matched through another field.
  shown <- records |> group_by(.rec) |> summarise(shown = first(label), .groups = "drop")
  long <- bind_rows(
    records |> transmute(.rec, field, text = label, key = name_key(label)),
    if ("pi_label" %in% names(records))
      records |> filter(!is.na(pi_label)) |> transmute(.rec, field = "pi", text = pi_label, key = name_key(pi_label))
  ) |>
    filter(usable_label(key))
  rank <- c(name = 1, cultivar = 1, cultivar_name = 1, variety = 2, pi = 3, strain = 4,
            isolate = 5, ecotype = 6, sub_strain = 7, sample_title = 8, sample_alias = 9)
  hits <- long |>
    inner_join(keys, by = "key", relationship = "many-to-many") |>
    mutate(r = coalesce(rank[field], 10))
  info <- records |>
    select(-any_of(c("label", "field", "pi_label", ".row"))) |>
    distinct(.rec, .keep_all = TRUE)
  hits |>
    group_by(.rec) |>
    filter(r == min(r)) |>
    slice(1) |>
    ungroup() |>
    left_join(shown, by = ".rec") |>
    left_join(info, by = ".rec") |>
    transmute(line, category, source, dataset, detail, accession, url, citation,
              matched_on = paste0(how, ": ", text,
                                  if_else(is.na(shown) | name_key(shown) == key, "",
                                          paste0(" (listed as ", shown, ")"))))
}

# Read whatever source tables are in `dir` and build the app's table.
build_sequencing_table <- function(lines, dir = "data-raw/sequencing") {
  rd <- function(f) {
    p <- file.path(dir, f)
    if (file.exists(p)) read_tab(p) else NULL
  }
  keys <- line_keys(lines)

  sb <- bind_rows(
    soybase_genome_records(rd("soybase_genomes.tsv")),
    soybase_panel_records(rd("soybase_panels.tsv.gz"))
  )
  sb_hits <- match_sequencing(sb, keys)

  # ENA records carry several labels each; match per (record, label) and
  # keep the best label per record.
  ena_runs <- ena_run_records(rd("ena_runs_by_sample.tsv.gz"))
  ena_asm <- ena_assembly_records(rd("ena_assemblies.tsv.gz"))
  ena_hits <- bind_rows(
    if (nrow(ena_runs)) match_sequencing(ena_runs, keys),
    if (nrow(ena_asm)) match_sequencing(ena_asm, keys)
  )

  bind_rows(sb_hits, ena_hits) |>
    distinct(line, category, source, accession, detail, .keep_all = TRUE) |>
    mutate(category = factor(category, levels = names(sequencing_categories))) |>
    arrange(line, category, source, dataset) |>
    mutate(category = as.character(category))
}

# Yes/no summary of each kind of data for a set of lines.
sequencing_summary <- function(seq, ids) {
  s <- seq[seq$line %in% ids, ]
  tibble(category = names(sequencing_categories),
         label = unname(sequencing_categories)) |>
    mutate(n = map_int(category, ~ sum(s$category == .x)),
           lines = map_int(category, ~ n_distinct(s$line[s$category == .x])))
}
