# Guide helpers -------------------------------------------------------------
# Functions that write markdown into the guide chapters.
# Use in a chunk with `#| results: asis`.

# Graft and procedure considerations for this athlete, plus a collapsed box
# with the full list. Reads the CSV through get_graft_considerations().
show_graft_considerations <- function(graft = graft_type,
                                      procedures = additional_procedures,
                                      name = athlete_name) {
  considerations <- get_graft_considerations()

  athlete_keys <- c(graft, procedures)
  athlete_keys <- athlete_keys[!is.na(athlete_keys) & athlete_keys != ""]

  md_table <- function(df) {
    c("::: ak-table",
      "",
      "| Graft or procedure | Programming considerations |",
      "|--------------------|----------------------------|",
      paste0("| ", df$label, " | ", df$considerations, " |"),
      "",
      ":::")
  }

  # Match ignoring capitalisation, in the order entered in the intake form
  mine <- considerations[tolower(considerations$key) %in% tolower(athlete_keys), ]
  mine <- mine[order(match(tolower(mine$key), tolower(athlete_keys))), ]

  unknown <- athlete_keys[!tolower(athlete_keys) %in% tolower(considerations$key)]

  out <- if (nrow(mine) > 0) {
    c(paste0("Based on the intake form, the following considerations apply to **",
             name, "'s** surgery:"),
      "",
      md_table(mine))
  } else {
    "No graft type or additional procedures have been recorded in the intake form yet."
  }

  if (length(unknown) > 0) {
    out <- c(out, "",
             paste0("*Not recognised in the intake form: ", paste(unknown, collapse = ", "),
                    ". Check the spelling against the options in the intake form.*"))
  }

  out <- c(out, "",
           '::: {.callout-note .ak-refs collapse="true" icon="false" title="All graft and procedure considerations"}',
           "",
           md_table(considerations),
           "",
           ":::")

  cat(out, sep = "\n")
}
