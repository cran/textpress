## ----setup, include=FALSE-----------------------------------------------------
knitr::opts_chunk$set(
  message = FALSE,
  warning = FALSE,
  comment = "#>"
)
source("cache-hook.R")

## ----libs, message=FALSE, warning=FALSE---------------------------------------
library(textpress)
library(dplyr)

## ----fetch-wiki-urls, cache_rds = "wiki_urls"---------------------------------
# wiki_urls <- textpress::fetch_wiki_urls("January 6 Capitol attack", limit = 5)

## ----show-wiki-urls-----------------------------------------------------------
wiki_urls

## ----fetch-wiki-refs, cache_rds = "refs"--------------------------------------
# refs <- textpress::fetch_wiki_refs(wiki_urls[1:3], n = 15)

## ----show-wiki-refs-----------------------------------------------------------
refs |>
  slice(1:5) |>
  select(-source_url) |> 
  DT::datatable(rownames = F)

## ----read-urls, cache_rds = "wiki_text_list"----------------------------------
# # Article body only (no References / See also); wiki_text_list$text, wiki_text_list$meta
# wiki_text_list <- textpress::read_urls(wiki_urls, exclude_wiki_refs = TRUE)

## ----show-wiki-text-----------------------------------------------------------
wiki_text_list$text |>
  select(-url) |>
  slice(1:5) |>
  mutate(text = {
    words <- strsplit(text, "\\s+")
    sapply(words, function(w) paste(paste(w[seq_len(min(15, length(w)))], collapse = " "), "..."))
  }) |>
  DT::datatable(rownames = F)

