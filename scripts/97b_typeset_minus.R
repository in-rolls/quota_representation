library(here)
source(here("scripts/00_config.R"))

## Runs after every table and number file is written; applying it twice changes nothing.
for (path in list.files(here("tabs"), pattern = "[.]tex$", full.names = TRUE)) {
  lines <- readLines(path)
  typeset <- tex_minus(lines)
  if (!identical(typeset, lines)) writeLines(typeset, path)
}
