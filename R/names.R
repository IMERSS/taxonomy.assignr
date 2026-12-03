# Normalisation of names and phyla - ports of taxonAPICommon.js and dumpResolver.js in imerss-bioinfo, which must be
# kept in step with them. tests/testthat/test-names.R checks them against cases taken from the JavaScript.

#' Phyla renamed onto those iNaturalist uses
#'
#' Obsolete or alternative phylum names, each mapped onto the name iNaturalist uses - as `common.iNatPhyla` in
#' imerss-bioinfo's taxonAPICommon.js.
#' @export
#' @examples
#' inat_phyla[["Anthophyta"]]
inat_phyla <- c(
  "Bacillariophyta" = "Ochrophyta",
  "Anthophyta" = "Tracheophyta",
  "Filicinophyta" = "Tracheophyta",
  "Lycophyta" = "Tracheophyta",
  "Sphenophyta" = "Tracheophyta",
  "Coniferophyta" = "Tracheophyta",
  "Craniata" = "Chordata",
  "Hepatophyta" = "Marchantiophyta",
  "Zygomycota" = "Mucoromycota",
  "Amoebozoa" = "Mycetozoa"
)

# The ranks which may be assigned to rows, from the highest - data/ranks.json of imerss-bioinfo
ranks <- c("kingdom", "phylum", "subphylum", "superclass", "class", "subclass", "superorder", "order", "suborder",
           "infraorder", "superfamily", "family", "subfamily", "tribe", "genus", "species", "subspecies", "variety")

# The ranks of the ancestors held in a taxa table - common.storeRanks
store_ranks <- c("stateofmatter", "kingdom", "phylum", "subphylum", "class", "order", "epifamily", "family", "genus")

# The id of the root taxon "Life", which alone has no parent
life_id <- "48460"

#' Map phylum names onto those iNaturalist uses
#'
#' @param phylum Character vector of phylum names, possibly obsolete.
#' @return The names iNaturalist uses, or the names as supplied where they have no other.
#' @export
#' @examples
#' adapt_phylum(c("Anthophyta", "Coniferophyta", "Arthropoda"))
adapt_phylum <- function(phylum) {
  mapped <- unname(inat_phyla[phylum])
  ifelse(is.na(mapped), phylum, mapped)
}

# Sanitize one name - see sanitize_species_name
sanitize_one <- function(name) {
  name <- trimws(name, whitespace = "[\\h\\v]")
  for (to_remove in c(" sp.", " spp.", "?", " / ", " x ")) {
    index <- regexpr(to_remove, name, fixed = TRUE)
    # Special exception to allow us to process Myxicola sp.A and sp.B, as well as Haliclona sp.1 and sp.2 etc.
    if (index != -1 && !grepl("sp\\.[A-Z0-9]", name)) {
      name <- substr(name, 1, index - 1)
    }
  }
  name <- sub("\ufffd", "ue", name, fixed = TRUE) # normalise mangled umlauts
  name <- gsub(" (\\(.*\\))", "", name) # remove subgenus names
  name <- gsub(" ('.*')", "", name)
  for (to_remove in c(" ssp.", " subs.", " subsp.", " grp.", " grp", " group")) {
    name <- sub(to_remove, "", name, fixed = TRUE)
  }
  name <- sub(" nr ", " ", name, fixed = TRUE)
  for (to_remove in c(" var.", " ined.", " etc.", " aff.", " agg.", " s.lat.", " s. lat.", " f.", " species complex",
                      " complex")) {
    name <- sub(to_remove, "", name, fixed = TRUE)
  }
  for (to_space in c(" cf. ", " cfr. ", " cf ", " ?")) {
    name <- sub(to_space, " ", name, fixed = TRUE)
  }
  name <- sub(" x ", " \u00d7 ", name, fixed = TRUE)
  sub("^x ", "\u00d7 ", name)
}

#' Normalise names for lookup in the iNaturalist taxonomy
#'
#' Removes qualifiers such as "sp.", "var." or "cf." and subgenus names, and normalises hybrid signs, exactly as
#' `common.sanitizeSpeciesName` in imerss-bioinfo's taxonAPICommon.js.
#' @param name Character vector of names as supplied.
#' @return The sanitized names.
#' @export
#' @examples
#' sanitize_species_name(c("Carex cf. obnupta", "Rosa nutkana var. hispida", "Typha x glauca",
#'                         "Galium (Galium) aparine", "Myxicola sp.A"))
sanitize_species_name <- function(name) {
  vapply(enc2utf8(as.character(name)), sanitize_one, character(1), USE.NAMES = FALSE)
}

# The key under which names are indexed, tolerant of the spacing of the hybrid sign - dumpResolver.nameKey
name_key <- function(name) {
  key <- gsub("\u00d7 ?", "\u00d7 ", name)
  trimws(gsub(" +", " ", key), whitespace = "[\\h\\v]")
}

# Remove the connecting terms of a COL infraspecific name, giving the trinomial form iNaturalist uses -
# dumpResolver.normaliseColName
normalise_col_name <- function(name) {
  gsub(" (subsp\\.|var\\.|f\\.|forma|subvar\\.|nothosubsp\\.|nothovar\\.) ", " ", name)
}

# Whether a COL status is one whose parentID is the accepted usage rather than the parent - dumpResolver.isSynonymStatus
is_synonym_status <- function(status) {
  grepl("synonym", status, fixed = TRUE) | status == "misapplied"
}
