get_script_dir <- function() {
  frame_files <- vapply(
    sys.frames(),
    function(frame) {
      if (!is.null(frame$ofile)) {
        frame$ofile
      } else {
        NA_character_
      }
    },
    character(1)
  )

  frame_files <- frame_files[!is.na(frame_files)]

  if (length(frame_files) > 0) {
    dirname(normalizePath(tail(frame_files, 1), mustWork = TRUE))
  } else {
    getwd()
  }
}

strip_quotes <- function(x) {
  sub('^"(.*)"$', "\\1", x)
}

plain_heading <- function(x) {
  x <- sub("^#{1,6}\\s+", "", x)
  x <- sub("\\s+\\{[^}]*\\}\\s*$", "", x)
  x <- gsub("`", "", x, fixed = TRUE)
  x <- gsub("\\*\\*", "", x, fixed = TRUE)
  x <- gsub("__", "", x, fixed = TRUE)
  trimws(x)
}

extract_yaml_value <- function(lines, key) {
  yaml_end <- which(lines == "---")
  if (length(yaml_end) < 2) {
    return(NA_character_)
  }

  yaml <- lines[(yaml_end[1] + 1):(yaml_end[2] - 1)]
  match <- grep(paste0("^", key, ":\\s*"), yaml, value = TRUE)

  if (length(match) == 0) {
    return(NA_character_)
  }

  strip_quotes(trimws(sub(paste0("^", key, ":\\s*"), "", match[1])))
}

rtf_escape_line <- function(x) {
  code_points <- utf8ToInt(enc2utf8(x))

  escaped <- vapply(
    code_points,
    function(code_point) {
      char <- intToUtf8(code_point)

      if (char == "\\") {
        "\\\\"
      } else if (char == "{") {
        "\\{"
      } else if (char == "}") {
        "\\}"
      } else if (code_point > 127) {
        paste0("\\u", code_point, "?")
      } else {
        char
      }
    },
    character(1)
  )

  paste0(escaped, collapse = "")
}

rtf_paragraph <- function(x) {
  if (length(x) == 0) {
    return("\\par")
  }

  escaped_lines <- vapply(x, rtf_escape_line, character(1))
  paste0(escaped_lines, "\\par", collapse = "\n")
}

extract_notes <- function(lines) {
  notes <- list()
  current_title <- NA_character_
  current_note <- character(0)
  note_fence <- NA_character_
  in_yaml <- FALSE
  in_code <- FALSE
  in_notes <- FALSE

  for (line in lines) {
    if (line == "---" && !in_code && !in_notes) {
      in_yaml <- !in_yaml
      next
    }

    if (grepl("^```", line) && !in_yaml && !in_notes) {
      in_code <- !in_code
      next
    }

    if (in_yaml || in_code) {
      next
    }

    if (in_notes) {
      if (line == note_fence) {
        notes[[length(notes) + 1]] <- list(
          title = ifelse(is.na(current_title), "(Untitled slide)", current_title),
          notes = trimws(paste(current_note, collapse = "\n"))
        )
        current_note <- character(0)
        note_fence <- NA_character_
        in_notes <- FALSE
      } else {
        current_note <- c(current_note, line)
      }

      next
    }

    if (grepl("^-{5,}\\s*$", line)) {
      current_title <- NA_character_
      next
    }

    if (grepl("^#{1,6}\\s+", line)) {
      current_title <- plain_heading(line)
      next
    }

    note_start <- regmatches(line, regexec("^(:{3,})\\s+notes\\s*$", line))[[1]]
    if (length(note_start) > 0) {
      note_fence <- note_start[2]
      in_notes <- TRUE
    }
  }

  notes
}

script_dir <- get_script_dir()
qmd_path <- file.path(script_dir, "Bayesian Multidimensional CJ.qmd")
rtf_path <- file.path(script_dir, "Bayesian Multidimensional CJ notes.rtf")

if (!file.exists(qmd_path)) {
  stop("Could not find the Quarto file: ", qmd_path)
}

qmd_lines <- readLines(qmd_path, warn = FALSE, encoding = "UTF-8")
deck_title <- extract_yaml_value(qmd_lines, "title")
title_notes <- sub(
  '^\\s*data-notes:\\s*"(.*)"\\s*$',
  "\\1",
  grep("^\\s*data-notes:\\s*", qmd_lines, value = TRUE)[1]
)

slide_notes <- extract_notes(qmd_lines)

if (!is.na(title_notes) && length(title_notes) == 1) {
  slide_notes <- c(
    list(list(
      title = ifelse(is.na(deck_title), "Title slide", deck_title),
      notes = title_notes
    )),
    slide_notes
  )
}

rtf_lines <- c(
  "{\\rtf1\\ansi\\deff0",
  "{\\fonttbl{\\f0 Arial;}}",
  "\\fs24",
  "\\b Slide Notes\\b0\\par",
  "\\par"
)

for (i in seq_along(slide_notes)) {
  entry <- slide_notes[[i]]
  note_lines <- strsplit(entry$notes, "\n", fixed = TRUE)[[1]]

  rtf_lines <- c(
    rtf_lines,
    paste0("\\b ", rtf_escape_line(paste0(i, ". ", entry$title)), "\\b0\\par"),
    rtf_paragraph(note_lines),
    "\\par"
  )
}

rtf_lines <- c(rtf_lines, "}")
writeLines(rtf_lines, rtf_path, useBytes = TRUE)

message("Wrote ", length(slide_notes), " notes blocks to: ", rtf_path)
