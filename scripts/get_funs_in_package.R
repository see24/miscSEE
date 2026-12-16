funs_used <- funspotr::list_files_wd() %>%
  rowwise() %>%
  mutate(funs = list(try(funspotr::spot_funs_custom(pkgs = tidyverse::tidyverse_packages(),
                                           file_path = relative_paths))))

funs_used2 <- funs_used %>% filter(!is(funs, "try-error")) %>% unnest(funs) %>%
  filter(!pkgs %in% c("base", "(unknown)", NA_character_)) %>%
  select(-absolute_paths) %>%
  arrange(pkgs) %>%
  distinct(pkgs, funs) %>%
  mutate(pkgs = ifelse(pkgs == "ggplot", "ggplot2", pkgs)) %>%
  # filter(pkgs == "stringr") %>%
  mutate(import_text = paste("@importFrom", pkgs, funs))

funs_used2 %>%
  pull(import_text) %>% paste0(collapse = "\n#' ") %>% cat()


pull(funs_used2, pkgs) %>% unique() %>% purrr::walk(usethis::use_package)
