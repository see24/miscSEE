# Script to replace function names with new names across an entire folder/package


# Copy a table of function names and new names
function_map <- clipr::read_clip_tbl()

function_map <- filter(function_map, !is.na(NewFunctionName))

function_map <- setNames(function_map$NewFunctionName, function_map$FunctionName)

# 2. Get a list of all R files in the package's R directory
r_files <- list.files(".", pattern = "\\.R$|\\.Rmd", full.names = TRUE, recursive = TRUE)
r_files <- str_subset(r_files, "app_files/R/", negate = TRUE)
# 3. Iterate through each file and perform replacements
for (file_path in r_files) {
  # Read the file content
  content <- readLines(file_path, warn = FALSE)
  n_matches <- 0

  # Perform replacement for each function name in the map
  for (i in seq_along(function_map)) {
    old_name <- names(function_map)[i]
    new_name <- function_map[i]

    # Use regular expressions with word boundaries (\\b) to ensure only
    # the full function name is matched, not substrings of other words.
    # The pattern looks for the old name surrounded by word boundaries.
    pattern <- paste0("\\b", old_name, "\\b")

    if(any(grepl(pattern, x = content))){
      n_matches <- n_matches + 1
      # Replace the old name with the new name
      content <- gsub(pattern, new_name, content, perl = TRUE)
    }
  }

  if(n_matches > 0){
    # Write the modified content back to the file
    writeLines(content, file_path)
  }
}
