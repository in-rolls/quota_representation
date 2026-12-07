library(here)
source(here("scripts/lib/config.R"))

## Runs after every table and number file is written; applying it twice changes nothing.
for (path in list.files(c(here("tabs"), here("data/results")), pattern = "[.]tex$", full.names = TRUE)) {
  lines <- readLines(path)
  typeset <- tex_minus(lines)
  if (!identical(typeset, lines)) writeLines(typeset, path)
}
