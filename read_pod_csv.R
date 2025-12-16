
library(readr)
library(dplyr)
library(tidyr)

read_pod_csv <- function(file, gene) {
  
  raw <- read_csv(
    file,
    col_names = FALSE,
    show_col_types = FALSE
  )
  
  # ヘッダー取得
  pod <- raw %>%
    slice(1) %>% # PODは1列目にある
    select(-1) %>%
    unlist(use.names = FALSE) %>%
    as.character()
  
  condition <- raw %>%
    slice(2) %>% # コンディションは2列目
    select(-1) %>%
    unlist(use.names = FALSE) %>%
    as.character()
  
  dat <- raw %>%
    slice(-(1:2)) %>%
    rename(sample = X1) %>%
    mutate(across(-sample, as.numeric))
  
  tidy <- dat %>%
    pivot_longer(
      cols = -sample,
      names_to = "col_name",
      values_to = "value"
    ) %>%
    mutate(
      col_index = match(col_name, names(dat)),
      POD = pod[col_index - 1],
      condition = condition[col_index - 1],
      gene = gene
    ) %>%
    select(gene, sample, POD, condition, value)
  
  return(tidy)
}