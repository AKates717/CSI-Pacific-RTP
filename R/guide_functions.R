# Guide helpers -------------------------------------------------------------
# Functions that write markdown into the guide chapters.
# Use in a chunk with `#| results: asis`.

# Graft and procedure considerations for one phase.
# Shows the athlete's rows (from the intake form), then a collapsed box with
# every graft and procedure for that phase. Rows marked "all" in the CSV's
# phase column appear in every phase, before the phase-specific text.
show_graft_considerations <- function(phase,
                                      graft = graft_type,
                                      procedures = additional_procedures,
                                      name = athlete_name) {
  considerations <- get_graft_considerations()
  
  # This phase's rows, with "all" rows first, merged into one row per key
  this_phase <- considerations[considerations$phase %in% c("all", as.character(phase)), ]
  this_phase <- this_phase[order(match(this_phase$key, unique(considerations$key)),
                                 this_phase$phase != "all"), ]
  this_phase <- do.call(rbind, lapply(split(this_phase, factor(this_phase$key, unique(this_phase$key))),
                                      function(d) data.frame(key = d$key[1],
                                                             label = d$label[1],
                                                             considerations = paste(d$considerations, collapse = " "))))
  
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
  mine <- this_phase[tolower(this_phase$key) %in% tolower(athlete_keys), ]
  mine <- mine[order(match(tolower(mine$key), tolower(athlete_keys))), ]
  
  # Entries that don't match any key in the CSV (checked across all phases)
  unknown <- athlete_keys[!tolower(athlete_keys) %in% tolower(considerations$key)]
  
  out <- if (length(athlete_keys) == 0) {
    "No graft type or additional procedures have been recorded in the intake form yet."
  } else if (nrow(mine) > 0) {
    c(paste0("Based on the intake form, the following considerations apply to **",
             name, "'s** surgery in this phase:"),
      "",
      md_table(mine))
  } else {
    paste0("No specific considerations for **", name, "'s** surgery in this phase.")
  }
  
  if (length(unknown) > 0) {
    out <- c(out, "",
             paste0("*Not recognised in the intake form: ", paste(unknown, collapse = ", "),
                    ". Check the spelling against the options in the intake form.*"))
  }
  
  out <- c(out, "",
           '::: {.callout-note .ak-refs collapse="true" icon="false" title="All graft and procedure considerations for this phase"}',
           "",
           md_table(this_phase),
           "",
           ":::")
  
  cat(out, sep = "\n")
}