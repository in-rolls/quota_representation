# Shared person-name normalization and approximate matching helpers.

normalize_person <- function(x, compact = FALSE) {
  x <- stringi::stri_trans_tolower(stringi::stri_trans_nfc(x))
  x <- stringi::stri_replace_all_regex(x, "[\\p{P}\\p{Cf}]", "")
  x <- stringi::stri_trim_both(stringi::stri_replace_all_regex(x, "\\s+", " "))
  if (compact) x <- stringi::stri_replace_all_fixed(x, " ", "")
  x[x %in% c("", "na", "n/a", "null", "--")] <- NA_character_
  x
}

latin_person <- function(x) {
  normalize_person(
    stringi::stri_trans_general(normalize_person(x), "Any-Latin; Latin-ASCII"),
    compact = TRUE
  )
}

close_person <- function(x, y, max_distance = 2L, max_fraction = 0.20) {
  x        <- latin_person(x)
  y        <- latin_person(y)
  distance <- stringdist::stringdist(x, y, method = "lv")
  size     <- pmax(nchar(x), nchar(y))

  dplyr::coalesce(
    distance == 0 |
      (pmin(nchar(x), nchar(y)) >= 5 &
        distance <= max_distance &
        distance / size <= max_fraction),
    FALSE
  )
}
