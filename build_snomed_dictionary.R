# Run from the repository root with Rscript build_snomed_dictionary.R.
library(data.table)

release_date <- "20261118"
snomed_dir <- "snomed"
release_dir <- file.path(snomed_dir, "uk_sct2cl_43.2.0_20261118000001Z")
packages <- c(
  "SnomedCT_InternationalRF2_PRODUCTION_20260801T120000Z",
  "SnomedCT_UKEditionRF2_PRODUCTION_20261118T000001Z",
  "SnomedCT_UKClinicalRF2_PRODUCTION_20261118T000001Z",
  "SnomedCT_UKClinicalRefsetsRF2_PRODUCTION_20261118T000001Z"
)
snapshot_dirs <- file.path(release_dir, packages, "Snapshot")

read_snapshot <- function(pattern, columns) {
  parts <- lapply(snapshot_dirs, function(directory) {
    files <- list.files(directory, pattern, recursive = TRUE, full.names = TRUE)
    if (length(files) != 1L) {
      stop("Expected exactly one ", pattern, " file under ", directory)
    }

    fread(
      files, sep = "\t", quote = "", encoding = "UTF-8",
      colClasses = "character", select = columns, na.strings = NULL
    )
  })
  records <- rbindlist(parts)

  # A newer version can supersede a record from another bundled Snapshot.
  setorder(records, -effectiveTime)
  unique(records, by = "id")
}

message("Reading RF2 Snapshots")
concepts <- read_snapshot("^sct2_Concept_.*Snapshot.*\\.txt$", c("id", "effectiveTime", "active"))
setnames(concepts, c("id", "active"), c("conceptId", "concept_active"))
descriptions <- read_snapshot(
  "^sct2_Description_.*Snapshot.*\\.txt$",
  c("id", "effectiveTime", "active", "conceptId", "typeId", "term")
)
language <- read_snapshot(
  "^der2_cRefset_Language.*Snapshot.*\\.txt$",
  c("id", "effectiveTime", "active", "refsetId", "referencedComponentId", "acceptabilityId")
)

if (!setequal(descriptions$conceptId, concepts$conceptId)) {
  stop("The Snapshot concepts and descriptions do not cover the same concept IDs.")
}
if (!all(concepts$concept_active %chin% c("0", "1")) ||
    anyNA(descriptions$term) || any(!nzchar(descriptions$term)) ||
    any(grepl("[\t\r\n]", descriptions$term))) {
  stop("Unexpected concept activity flags or description text in the Snapshots.")
}

# GB English takes precedence, followed by the NHS clinical and pharmacy refsets.
uk_language_refsets <- c("900000000000508004", "999001261000000100", "999000691000001104")
preferred_acceptability <- "900000000000548007"
synonym_type <- "900000000000013009"
fsn_type <- "900000000000003001"
preferred <- language[
  active == "1" & acceptabilityId == preferred_acceptability & refsetId %chin% uk_language_refsets,
  .(descriptionId = referencedComponentId, priority = match(refsetId, uk_language_refsets))
]
setorder(preferred, priority)
preferred <- unique(preferred, by = "descriptionId")

preferred_terms <- descriptions[
  active == "1" & typeId == synonym_type
][preferred, on = .(id = descriptionId), nomatch = NULL]
setorder(preferred_terms, priority, -effectiveTime, id)
preferred_terms <- unique(preferred_terms, by = "conceptId")

unlabelled <- concepts[!preferred_terms, on = "conceptId"]
if (any(unlabelled$concept_active == "1")) {
  stop("Some active concepts have no preferred synonym in the UK language refsets.")
}

# For inactive concepts without a preferred synonym, rank FSNs by description
# activity, UK language preference, and then the most recent effective time.
fallback_ids <- unlabelled$conceptId
fsns <- descriptions[typeId == fsn_type & conceptId %chin% fallback_ids]
fsns[, priority := length(uk_language_refsets) + 1L]
fsns[preferred, on = .(id = descriptionId), priority := i.priority]
setorder(fsns, -active, priority, -effectiveTime, id)
fsns <- unique(fsns, by = "conceptId")
if (!setequal(fsns$conceptId, fallback_ids)) {
  stop("Some inactive concepts have neither a UK preferred synonym nor a fully specified name.")
}

labels <- rbindlist(list(preferred_terms[, .(conceptId, term)], fsns[, .(conceptId, term)]))
concept_dictionary <- concepts[
  labels, on = "conceptId",
  .(SnomedCTConceptId = conceptId, term = i.term, active = concept_active)
]
description_dictionary <- concepts[
  descriptions, on = "conceptId",
  .(SnomedCTConceptId = conceptId, term = i.term, active = concept_active, descriptionId = i.id)
]
setorder(concept_dictionary, SnomedCTConceptId)
setorder(description_dictionary, SnomedCTConceptId, descriptionId)
description_dictionary[, descriptionId := NULL]

write_dictionary <- function(dictionary, path) {
  temporary <- tempfile(tmpdir = dirname(path), fileext = ".txt")
  on.exit(unlink(temporary), add = TRUE)
  fwrite(dictionary, temporary, sep = "\t", quote = FALSE)
  if (!file.rename(temporary, path)) {
    stop("Could not save ", path)
  }
  message("Wrote ", nrow(dictionary), " rows to ", path)
}

write_dictionary(
  concept_dictionary,
  file.path(snomed_dir, paste0("snomed_dictionary_", release_date, ".txt"))
)
write_dictionary(
  description_dictionary,
  file.path(snomed_dir, paste0("snomed_dictionary_descriptions_", release_date, ".txt"))
)
message("Inactive concepts labelled with a fully specified name: ", nrow(fsns))
