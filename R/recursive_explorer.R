library(DBI)
library(duckdb)
library(purrr)
library(dplyr)
library(tibble)
library(stringr)

# --- CONFIG ---
base_path <- "../../Data/openalex-snapshot/data"
entities <- list.dirs(base_path, recursive = FALSE, full.names = TRUE)
con <- dbConnect(duckdb::duckdb())

# -------------------------------------------------------------------
# Helper: pick a representative complex element from a polymorphic column
# -------------------------------------------------------------------
pick_complex_example <- function(col) {
  # If the column itself is a data.frame, use it directly
  if (is.data.frame(col)) {
    return(col)
  }

  # If it's not a list, nothing to explore
  if (!is.list(col)) {
    return(NULL)
  }

  # Walk the list to find the first complex example
  for (i in seq_len(length(col))) {
    elt <- col[[i]]
    if (is.null(elt)) {
      next
    }

    # 1) A data.frame element
    if (is.data.frame(elt)) {
      return(elt)
    }

    # 2) A list whose first element is a data.frame
    if (
      is.list(elt) &&
        length(elt) > 0 &&
        !is.null(elt[[1]]) &&
        is.data.frame(elt[[1]])
    ) {
      return(elt[[1]])
    }

    # 3) A named list (object) — recurse into it
    if (is.list(elt) && !is.null(names(elt))) return(elt)
  }
  NULL
}

# -------------------------------------------------------------------
# Recursive extractor (keeps full parent path)
# -------------------------------------------------------------------
extract_fields <- function(x, prefix = NULL, depth = 0, max_depth = 6) {
  if (depth > max_depth || is.null(x)) {
    return(tibble(field = character(), type = character(), depth = integer()))
  }

  # Case A: data.frame
  if (is.data.frame(x)) {
    out <- tibble(
      field = if (is.null(prefix)) {
        names(x)
      } else {
        paste(prefix, names(x), sep = ".")
      },
      type = vapply(x, function(col) class(col)[1], character(1)),
      depth = depth
    )

    nested <- map2_dfr(x, names(x), function(col, nm) {
      if (is.data.frame(col) || is.list(col)) {
        subx <- suppressWarnings(tryCatch(
          pick_complex_example(col),
          error = function(e) NULL
        ))
        if (!is.null(subx)) {
          extract_fields(
            subx,
            paste(prefix, nm, sep = "."),
            depth + 1,
            max_depth
          )
        } else {
          tibble(
            field = paste(prefix, nm, sep = "."),
            type = "list(empty)",
            depth = depth + 1
          )
        }
      } else {
        tibble(field = character(), type = character(), depth = integer())
      }
    })

    return(bind_rows(out, nested))
  }

  # Case B: list
  if (is.list(x)) {
    if (length(x) == 0) {
      return(tibble(field = prefix, type = "list(empty)", depth = depth))
    }

    # If the first element is a data.frame, descend into it under SAME prefix
    first <- suppressWarnings(tryCatch(x[[1]], error = function(e) NULL))
    if (is.data.frame(first)) {
      return(extract_fields(first, prefix, depth + 1, max_depth))
    }

    # Named list — treat names as subfields and recurse
    if (!is.null(names(x))) {
      out <- tibble(
        field = if (is.null(prefix)) {
          names(x)
        } else {
          paste(prefix, names(x), sep = ".")
        },
        type = vapply(x, function(col) class(col)[1], character(1)),
        depth = depth
      )
      nested <- map2_dfr(x, names(x), function(subx, nm) {
        extract_fields(subx, paste(prefix, nm, sep = "."), depth + 1, max_depth)
      })
      return(bind_rows(out, nested))
    }

    # Unnamed list — try the first complex element
    subx <- suppressWarnings(tryCatch(
      pick_complex_example(x),
      error = function(e) NULL
    ))
    if (!is.null(subx)) {
      return(extract_fields(subx, prefix, depth + 1, max_depth))
    } else {
      return(tibble(field = prefix, type = "list(empty)", depth = depth))
    }
  }

  # Case C: atomic
  tibble(field = prefix, type = class(x)[1], depth = depth)
}

# -------------------------------------------------------------------
# Per-entity wrapper
# -------------------------------------------------------------------
get_entity_schema <- function(entity_path, limit = 10) {
  entity_name <- basename(entity_path)
  message("Inspecting ", entity_name, " ...")

  query <- sprintf(
    "SELECT * FROM read_json_auto('%s/*/*.gz') LIMIT %d",
    entity_path,
    limit
  )
  df <- tryCatch(dbGetQuery(con, query), error = function(e) NULL)
  if (is.null(df)) {
    return(NULL)
  }

  # Top-level types
  top <- tibble(
    field = paste(entity_name, names(df), sep = "."),
    type = vapply(df, function(col) class(col)[1], character(1)),
    depth = 0L
  )

  # Explore nested structures using a representative complex example per column
  nested <- map2_dfr(df, names(df), function(col, nm) {
    if (is.data.frame(col) || is.list(col)) {
      subx <- suppressWarnings(tryCatch(
        pick_complex_example(col),
        error = function(e) NULL
      ))
      if (!is.null(subx)) {
        extract_fields(subx, paste(entity_name, nm, sep = "."), depth = 1L)
      } else {
        tibble(
          field = paste(entity_name, nm, sep = "."),
          type = "list(empty)",
          depth = 1L
        )
      }
    } else {
      tibble(field = character(), type = character(), depth = integer())
    }
  })

  bind_rows(top, nested)
}

# -------------------------------------------------------------------
# Run across all entities
# -------------------------------------------------------------------
schemas <- map_dfr(entities, get_entity_schema) %>%
  distinct() %>%
  arrange(field, depth)

# Narrow print
schemas %>%
  print(n = 120, width = Inf)

# save as text
schemas_tree <- schemas |>
  mutate(
    indent = strrep("  ", depth),
    line = paste0(indent, field, " : ", type)
  ) |>
  pull(line)

writeLines(schemas_tree, "output/openalex_schema_recursive_representative.txt")

# save as .csv
write.csv(
  schemas,
  "output/openalex_schema_recursive_representative.csv",
  row.names = FALSE
)
