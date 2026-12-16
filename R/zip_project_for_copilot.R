#' Export an R Project for Copilot
#'
#' Exports an RStudio project as consolidated Markdown files and/or a ZIP
#' archive for sharing with Copilot. Preserves the original folder structure,
#' file paths, and source code without modifying the project.
#'
#' @param project_dir Path to the project directory. Defaults to the active
#'   RStudio project, or the working directory if unavailable.
#' @param output_dir Directory for exported files. Defaults to the parent
#'   directory of the project.
#' @param format Output format: `"md"` (default), `"zip"`, or `"both"`.
#' @param split_by How to split Markdown output: `"none"` (default) combines
#'   all files into one document; `"directory"` creates separate documents
#'   for each top-level directory. Does not affect ZIP output.
#' @param include_all Logical. If `TRUE`, includes additional file types.
#'   Binary files are included only in ZIP output. Default is `FALSE`.
#' @param open_folder Logical. Open the output directory after exporting.
#'   Default is `TRUE`.
#'
#' @return Invisibly returns a list containing `markdown` (output paths),
#'   `zip` (ZIP path or `NULL`), `manifest` (file mapping), and `project`
#'   (original project path).
#'
#' @examples
#' \dontrun{
#' zip_project_for_copilot()
#' zip_project_for_copilot(split_by = "directory")
#' zip_project_for_copilot(format = "both")
#' }
#'
#' @export

zip_project_for_copilot <- function(
    project_dir = NULL,
    output_dir = NULL,
    format = c("md", "zip", "both"),
    split_by = c("none", "directory"),
    include_all = FALSE,
    open_folder = TRUE
) {

  format <- match.arg(format)
  split_by <- match.arg(split_by)

  # --------------------------------------------------
  # 1. Identify project and output directory
  # --------------------------------------------------

  if (is.null(project_dir)) {

    project_dir <- if (
      requireNamespace("rstudioapi", quietly = TRUE) &&
      rstudioapi::isAvailable() &&
      !is.null(rstudioapi::getActiveProject())
    ) {
      rstudioapi::getActiveProject()
    } else {
      getwd()
    }
  }

  project_dir <- normalizePath(
    project_dir,
    winslash = "/",
    mustWork = TRUE
  )

  project_name <- basename(project_dir)

  if (is.null(output_dir)) {
    output_dir <- dirname(project_dir)
  }

  dir.create(
    output_dir,
    recursive = TRUE,
    showWarnings = FALSE
  )

  output_dir <- normalizePath(
    output_dir,
    winslash = "/",
    mustWork = TRUE
  )

  timestamp <- base::format(
    Sys.time(),
    "%Y%m%d_%H%M%S"
  )

  # --------------------------------------------------
  # 2. Define exclusions and supported files
  # --------------------------------------------------

  exclude_dirs <- c(
    ".git",
    ".Rproj.user",
    ".quarto",
    "_freeze",
    "renv/library",
    "renv/staging",
    "packrat/lib",
    "packrat/src",
    "node_modules",
    "__pycache__",
    ".cache"
  )

  exclude_files <- c(
    ".Rhistory",
    ".RData",
    ".Renviron",
    ".Ruserdata",
    ".DS_Store"
  )

  source_ext <- c(
    "r", "qmd", "rmd"
  )

  text_ext <- c(
    "md", "txt",
    "yml", "yaml",
    "json", "toml",
    "csv", "tsv",
    "bib", "bst",
    "css", "scss",
    "html", "tex",
    "rproj"
  )

  text_names <- c(
    "DESCRIPTION",
    "NAMESPACE",
    "LICENSE",
    "NEWS",
    "README",
    "Makefile",
    ".gitignore",
    ".Rbuildignore",
    ".lintr"
  )

  # --------------------------------------------------
  # 3. Discover project files
  # --------------------------------------------------

  paths <- list.files(
    project_dir,
    recursive = TRUE,
    all.files = TRUE,
    include.dirs = TRUE,
    no.. = TRUE
  )

  paths <- gsub("\\\\", "/", paths)

  # Identify excluded directories and their contents
  is_excluded <- function(path) {

    parts <- strsplit(
      path,
      "/",
      fixed = TRUE
    )[[1]]

    dir_match <- vapply(
      exclude_dirs,
      function(x) {

        x_parts <- strsplit(
          x,
          "/",
          fixed = TRUE
        )[[1]]

        if (length(parts) < length(x_parts)) {
          return(FALSE)
        }

        any(vapply(
          seq_len(
            length(parts) - length(x_parts) + 1L
          ),
          function(i) {

            identical(
              parts[i:(i + length(x_parts) - 1L)],
              x_parts
            )

          },
          logical(1)
        ))
      },
      logical(1)
    )

    any(dir_match) ||
      basename(path) %in% exclude_files
  }

  paths <- paths[
    !vapply(
      paths,
      is_excluded,
      logical(1)
    )
  ]

  # Exclude previous Copilot exports
  paths <- paths[
    !grepl(
      "_copilot_[0-9]{8}_[0-9]{6}\\.(md|zip)$",
      paths,
      ignore.case = TRUE
    )
  ]

  full_paths <- file.path(
    project_dir,
    paths
  )

  is_dir <- dir.exists(full_paths)

  files <- paths[!is_dir]
  dirs <- paths[is_dir]

  # --------------------------------------------------
  # 4. Select eligible files
  # --------------------------------------------------

  ext <- tolower(
    tools::file_ext(files)
  )

  is_source <- ext %in% source_ext

  is_text <- ext %in% text_ext |
    basename(files) %in% text_names

  keep <- if (include_all) {
    rep(TRUE, length(files))
  } else {
    is_source | is_text
  }

  files <- sort(files[keep])

  if (length(files) == 0L) {
    stop("No eligible project files found.")
  }

  # --------------------------------------------------
  # 5. Build original project folder tree
  # --------------------------------------------------

  tree_paths <- sort(
    unique(c(dirs, files))
  )

  tree_lines <- vapply(
    tree_paths,
    function(path) {

      depth <- length(
        strsplit(
          path,
          "/",
          fixed = TRUE
        )[[1]]
      ) - 1L

      paste0(
        strrep("  ", depth),
        "- ",
        basename(path),
        if (path %in% dirs) "/" else ""
      )
    },
    character(1)
  )

  structure_md <- c(
    paste0("# Project: ", project_name),
    "",
    "## Original project structure",
    "",
    "```text",
    paste0(project_name, "/"),
    tree_lines,
    "```"
  )

  # --------------------------------------------------
  # 6. Create file manifest
  # --------------------------------------------------

  manifest <- tibble::tibble(
    original_path = files,
    extension = tools::file_ext(files)
  ) |>
    dplyr::mutate(
      is_source = tolower(extension) %in% source_ext,

      is_text = tolower(extension) %in% text_ext |
        basename(original_path) %in% text_names,

      flat_name = paste0(
        sprintf("%04d", dplyr::row_number()),
        "__",
        basename(original_path),
        dplyr::if_else(is_source, ".txt", "")
      ),

      md_group = dplyr::case_when(
        split_by == "none" ~ "PROJECT",
        !stringr::str_detect(original_path, "/") ~ "ROOT",
        TRUE ~ stringr::str_extract(
          original_path,
          "^[^/]+"
        )
      )
    )

  # --------------------------------------------------
  # 7. Helper: Read project file
  # --------------------------------------------------

  read_project_file <- function(path) {

    readLines(
      file.path(project_dir, path),
      warn = FALSE,
      encoding = "UTF-8"
    )
  }

  # --------------------------------------------------
  # 8. Helper: Determine Markdown code language
  # --------------------------------------------------

  get_language <- function(extension) {

    dplyr::case_when(
      extension == "r" ~ "r",
      extension %in% c("qmd", "rmd", "md") ~ "markdown",
      extension %in% c("yml", "yaml") ~ "yaml",
      extension == "json" ~ "json",
      extension == "css" ~ "css",
      extension == "html" ~ "html",
      extension == "tex" ~ "latex",
      TRUE ~ "text"
    )
  }

  # --------------------------------------------------
  # 9. Helper: Generate safe Markdown code fence
  # --------------------------------------------------

  get_fence <- function(content) {

    backtick_runs <- stringr::str_extract_all(
      content,
      "`+"
    ) |>
      unlist()

    max_ticks <- if (length(backtick_runs)) {
      max(nchar(backtick_runs))
    } else {
      0L
    }

    strrep(
      "`",
      max(3L, max_ticks + 1L)
    )
  }

  # --------------------------------------------------
  # 10. Copilot instructions
  # --------------------------------------------------

  instructions <- c(
    "## Instructions for Copilot",
    "",
    "This document contains source files from an R project.",
    "",
    "Each file is presented in its own section.",
    "",
    "Important:",
    "",
    "1. Use original relative paths to understand project organization.",
    "2. Treat R files as executable R source code.",
    "3. Treat QMD files as Quarto documents.",
    "4. Treat RMD files as R Markdown documents.",
    "5. Identify dependencies between functions and documents.",
    "6. When suggesting modifications, identify the original file path.",
    "7. Preserve existing package structure and function names.",
    "8. Prefer tidyverse conventions and explicit pkg::fun syntax.",
    "9. Do not assume excluded files are available.",
    "10. Do not infer code from filenames alone.",
    "",
    "---",
    ""
  )

  # --------------------------------------------------
  # 11. Create Markdown output
  # --------------------------------------------------

  md_paths <- NULL
  zip_path <- NULL

  if (format %in% c("md", "both")) {

    groups <- unique(
      manifest$md_group
    )

    md_paths <- purrr::map_chr(
      groups,
      function(group) {

        group_manifest <- manifest |>
          dplyr::filter(
            md_group == group,
            is_text | is_source
          )

        # Skip groups without readable text files
        if (nrow(group_manifest) == 0L) {
          return(NA_character_)
        }

        group_name <- if (split_by == "none") {
          project_name
        } else {
          paste0(
            project_name,
            "_",
            group
          )
        }

        group_name <- stringr::str_replace_all(
          group_name,
          "[^[:alnum:]_-]",
          "_"
        )

        output_path <- file.path(
          output_dir,
          paste0(
            group_name,
            "_copilot_",
            timestamp,
            ".md"
          )
        )

        md_lines <- c(
          structure_md,
          "",
          if (split_by == "directory") {
            paste0(
              "**Project component:** ",
              group
            )
          },
          "",
          instructions,
          "# Project source files",
          ""
        )

        # Add each source file
        for (i in seq_len(nrow(group_manifest))) {

          path <- group_manifest$original_path[i]

          extension <- tolower(
            group_manifest$extension[i]
          )

          content <- read_project_file(path)

          language <- get_language(extension)

          fence <- get_fence(content)

          file_section <- c(
            paste0("## File: `", path, "`"),
            "",
            paste0(
              "**Original path:** `",
              path,
              "`"
            ),
            "",
            paste0(
              "**Original extension:** `.",
              group_manifest$extension[i],
              "`"
            ),
            "",
            paste0(fence, language),
            content,
            fence,
            "",
            "---",
            ""
          )

          md_lines <- c(
            md_lines,
            file_section
          )
        }

        writeLines(
          md_lines,
          output_path,
          useBytes = TRUE
        )

        output_path
      }
    )

    md_paths <- stats::na.omit(
      md_paths
    ) |>
      as.character()
  }

  # --------------------------------------------------
  # 12. Create flattened ZIP
  # --------------------------------------------------

  if (format %in% c("zip", "both")) {

    if (!requireNamespace("zip", quietly = TRUE)) {
      stop(
        "Install the zip package using ",
        "install.packages('zip')"
      )
    }

    staging <- tempfile(
      pattern = "copilot_project_"
    )

    dir.create(staging)

    on.exit(
      unlink(staging, recursive = TRUE),
      add = TRUE
    )

    # Project structure
    writeLines(
      structure_md,
      file.path(
        staging,
        "PROJECT_STRUCTURE.md"
      ),
      useBytes = TRUE
    )

    # Manifest
    utils::write.csv(
      manifest,
      file.path(
        staging,
        "FILE_MANIFEST.csv"
      ),
      row.names = FALSE
    )

    # Instructions
    writeLines(
      c(
        paste0("# Project: ", project_name),
        "",
        "This archive contains a flattened R project.",
        "",
        "Read PROJECT_STRUCTURE.md first.",
        "Use FILE_MANIFEST.csv to recover original paths.",
        "",
        "Converted source files contain their original paths.",
        "",
        "Preserve original function names and package structure.",
        "Prefer tidyverse and explicit pkg::fun syntax."
      ),
      file.path(
        staging,
        "COPILOT_README.md"
      ),
      useBytes = TRUE
    )

    # Copy or convert source files
    for (i in seq_len(nrow(manifest))) {

      original <- manifest$original_path[i]

      destination <- file.path(
        staging,
        manifest$flat_name[i]
      )

      if (manifest$is_source[i]) {

        content <- read_project_file(original)

        header <- c(
          paste0(
            "# Original path: ",
            original
          ),
          paste0(
            "# Original extension: .",
            manifest$extension[i]
          ),
          ""
        )

        writeLines(
          c(header, content),
          destination,
          useBytes = TRUE
        )

      } else {

        file.copy(
          file.path(project_dir, original),
          destination,
          overwrite = TRUE
        )
      }
    }

    zip_path <- file.path(
      output_dir,
      paste0(
        project_name,
        "_copilot_",
        timestamp,
        ".zip"
      )
    )

    zip::zipr(
      zipfile = zip_path,
      files = list.files(
        staging,
        all.files = TRUE,
        no.. = TRUE
      ),
      root = staging,
      recurse = FALSE
    )
  }

  # --------------------------------------------------
  # 13. Open output folder
  # --------------------------------------------------

  if (open_folder) {

    system <- Sys.info()[["sysname"]]

    if (system == "Windows") {

      shell.exec(output_dir)

    } else if (system == "Darwin") {

      system2(
        "open",
        output_dir
      )

    } else {

      system2(
        "xdg-open",
        output_dir
      )
    }
  }

  # --------------------------------------------------
  # 14. Return results
  # --------------------------------------------------

  message(
    "Copilot project export complete.\n",
    "Project: ",
    project_name,
    "\nFiles included: ",
    nrow(manifest),
    "\n",
    if (length(md_paths)) {
      paste0(
        "Markdown files:\n",
        paste(md_paths, collapse = "\n"),
        "\n"
      )
    },
    if (!is.null(zip_path)) {
      paste0(
        "ZIP: ",
        zip_path,
        "\n"
      )
    }
  )

  invisible(
    list(
      markdown = md_paths,
      zip = zip_path,
      manifest = manifest,
      project = project_dir
    )
  )
}
