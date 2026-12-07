library(tidyverse)
library(testthat)

test_that("Двойные слеши в поле `Name_RU`.", {
  
  read_csv("../data/data.csv", show_col_types = FALSE, progress = FALSE) |> 
    mutate(Name_RU = str_split(Name_RU, "\\+")) |>
    unnest_longer(Name_RU) |> 
    filter(str_count(Name_RU, "\\/\\/") > 1) |> 
    distinct(Number) |> 
    arrange(Number) |> 
    str_glue_data(str_c(str_pad("{Number}", 20, side = "right"), 
                        "двойных слэшей в поле `Name_RU` больше одного")) ->
    observed
  
  expected <- character(length = length(observed))
  
  write_lines(observed, "../test_logs.txt", append = TRUE)
  expect_equal(observed, expected)
})

test_that("Двойные слеши в поле `Name_EN`.", {
  
  read_csv("../data/data.csv", show_col_types = FALSE, progress = FALSE) |> 
    mutate(Name_EN = str_split(Name_EN, "\\+")) |>
    unnest_longer(Name_EN) |> 
    filter(str_count(Name_EN, "\\/\\/") > 1) |> 
    distinct(Number) |> 
    arrange(Number) |> 
    str_glue_data(str_c(str_pad("{Number}", 20, side = "right"), 
                        "двойных слэшей в поле `Name_EN` больше одного")) ->
    observed
  
  expected <- character(length = length(observed))
  
  write_lines(observed, "../test_logs.txt", append = TRUE)
  expect_equal(observed, expected)
})

test_that("Двойные слеши в поле `Name_HE`.", {
  
  read_csv("../data/data.csv", show_col_types = FALSE, progress = FALSE) |> 
    mutate(Name_HE = str_split(Name_HE, "\\+")) |>
    unnest_longer(Name_HE) |> 
    filter(str_count(Name_HE, "\\/\\/") > 1) |> 
    distinct(Number) |> 
    arrange(Number) |> 
    str_glue_data(str_c(str_pad("{Number}", 20, side = "right"), 
                        "двойных слэшей в поле `Name_HE` больше одного")) ->
    observed
  
  expected <- character(length = length(observed))
  
  write_lines(observed, "../test_logs.txt", append = TRUE)
  expect_equal(observed, expected)
})

test_that("Одинарные слеши в поле `Name_RU`.", {
  
  read_csv("../data/data.csv", show_col_types = FALSE, progress = FALSE) |> 
    mutate(Name_RU = str_split(Name_RU, "\\+")) |>
    unnest_longer(Name_RU) |> 
    filter(str_count(Name_RU, "[^\\/]\\/[^\\/]") > 1) |> 
    distinct(Number) |> 
    arrange(Number) |> 
    str_glue_data(str_c(str_pad("{Number}", 20, side = "right"), 
                        "одинарных слэшей в поле `Name_RU` больше одного")) ->
    observed
  
  expected <- character(length = length(observed))
  
  write_lines(observed, "../test_logs.txt", append = TRUE)
  expect_equal(observed, expected)
})

test_that("Одинарные слеши в поле `Name_EN`.", {
  
  read_csv("../data/data.csv", show_col_types = FALSE, progress = FALSE) |> 
    mutate(Name_EN = str_split(Name_EN, "\\+")) |>
    unnest_longer(Name_EN) |> 
    filter(str_count(Name_EN, "[^\\/]\\/[^\\/]") > 1) |> 
    distinct(Number) |> 
    arrange(Number) |> 
    str_glue_data(str_c(str_pad("{Number}", 20, side = "right"), 
                        "одинарных слэшей в поле `Name_EN` больше одного")) ->
    observed
  
  expected <- character(length = length(observed))
  
  write_lines(observed, "../test_logs.txt", append = TRUE)
  expect_equal(observed, expected)
})

test_that("Одинарные слеши в поле `Name_HE`.", {
  
  read_csv("../data/data.csv", show_col_types = FALSE, progress = FALSE) |> 
    mutate(Name_HE = str_split(Name_HE, "\\+")) |>
    unnest_longer(Name_HE) |> 
    filter(str_count(Name_HE, "[^\\/]\\/[^\\/]") > 1) |> 
    distinct(Number) |> 
    arrange(Number) |> 
    str_glue_data(str_c(str_pad("{Number}", 20, side = "right"), 
                        "одинарных слэшей в поле `Name_HE` больше одного")) ->
    observed
  
  expected <- character(length = length(observed))
  
  write_lines(observed, "../test_logs.txt", append = TRUE)
  expect_equal(observed, expected)
})
