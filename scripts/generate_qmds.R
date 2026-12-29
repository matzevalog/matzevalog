suppressPackageStartupMessages(library(tidyverse))
library(reticulate)
py_require("pyluach")
pyluach <- import("pyluach")

hebrew2greg <- function(hebrew_date) {
  
  is_hebrew_date <- str_detect(hebrew_date, "^\\d{1,2}\\.((Ni)|(Iy)|(Si)|(Ta)|(Av)|(El)|(Ti)|(Ch)|(Ki)|(Te)|(Sh)|(Ad)|(Ad2))\\.\\d{4}$")
  is_hebrew_date <- ifelse(is.na(is_hebrew_date), FALSE, is_hebrew_date)
  is_hebrew_date <- ifelse(length(is_hebrew_date) > 0, is_hebrew_date, FALSE)
  
  if(is_hebrew_date){
    
    hebrew_date |> 
      str_split("\\.") |> 
      unlist() ->
      split_hebrew_date
    
    case_when(split_hebrew_date[2] == "Ni" ~ 1,
              split_hebrew_date[2] == "Iy" ~ 2,
              split_hebrew_date[2] == "Si" ~ 3,
              split_hebrew_date[2] == "Ta" ~ 4,
              split_hebrew_date[2] == "Av" ~ 5,
              split_hebrew_date[2] == "El" ~ 6,
              split_hebrew_date[2] == "Ti" ~ 7,
              split_hebrew_date[2] == "Ch" ~ 8,
              split_hebrew_date[2] == "Ki" ~ 9,
              split_hebrew_date[2] == "Te" ~ 10,
              split_hebrew_date[2] == "Sh" ~ 11,
              split_hebrew_date[2] == "Ad" ~ 12,
              split_hebrew_date[2] == "Ad2" ~ 13) ->
      split_hebrew_date[2]
    
    split_hebrew_date <- as.double(split_hebrew_date)  
    
    tryCatch(
      pyluach$dates$HebrewDate(split_hebrew_date[3], 
                               split_hebrew_date[2], 
                               split_hebrew_date[1])$to_greg(),
      error = function(e){e}) |> 
      as.character() ->
      result
    
    result <- ifelse(str_length(result) > 10,
                     result,
                     result |>
                       as.character() |>
                       as.Date() |>
                       format("%d.%m.%Y"))
    
    result
    
  } else {
    
    NA
    
  }
}

read_csv("data/data.csv", show_col_types = FALSE) |> 
  mutate(ep_n = str_count(Epitaph, "\n"),
         trans_n = str_count(Trans_RU, "\n"),
         diff = ep_n - trans_n) |>
  rowwise() |>
  mutate(Trans_RU = str_c(Trans_RU, str_dup("\n", times = abs(diff)), collapse = "")) |>
  ungroup() |>
  select(-ep_n, -trans_n, -diff) |>
  mutate(place_tag = case_when(str_detect(Number, "QBA") ~ "QBA",
                        str_detect(Number, "SDB") ~ "SDB",
                        str_detect(Number, "NVL") ~ "NVL",
                        TRUE ~ NA)) |> 
  group_by(place_tag) |> 
  mutate(previous_tomb = lag(Number),
         next_tomb = lead(Number),
         status_for_previous = if_else(is.na(previous_tomb), ".disabled", ""),
         status_for_next = if_else(is.na(next_tomb), ".disabled", ""),
         previous_tomb = if_else(is.na(previous_tomb), "QBA0001", previous_tomb),
         next_tomb = if_else(is.na(next_tomb), "QBA0001", next_tomb)) |> 
  ungroup() |> 
  mutate(number_of_lines_epitaph = str_count(Epitaph, "\n"),
         number_of_lines_trans_ru = str_count(Trans_RU, "\n")) |> 
  ungroup() |> 
  # select(Number, Epitaph, number_of_lines_epitaph, Trans_RU, number_of_lines_trans_ru) |> 
  # filter(number_of_lines_epitaph != number_of_lines_trans_ru) |>
  # View()
  filter(number_of_lines_epitaph == number_of_lines_trans_ru) |>
  mutate(images = if_else(is.na(images), "No_photo.png", images),
         image = str_replace_all(images, "; ", '")\nknitr::include_graphics("../images/'),
         image = str_c('knitr::include_graphics("../images/', image, '")'),
         across(c(Name_RU, Name_EN, Name_HE), function(x) ifelse(is.na(x), "", x))) |> 
  mutate(ru_plus_n = str_count(Name_RU, "\\+"),
         en_plus_n = str_count(Name_EN, "\\+"),
         he_plus_n = str_count(Name_HE, "\\+")) |>
  filter(ru_plus_n == en_plus_n, 
         en_plus_n == he_plus_n) |> 
  mutate(across(.cols = c("Name_RU", "Name_EN", "Name_HE", "Sex", "BDate_GR",
                          "BDate_HE", "DDate_GR", "DDate_HE"),
                function(i) str_split(i, "\\+"))) |>
  unnest_longer(c(Name_RU, Name_EN, Name_HE, Sex, BDate_GR, BDate_HE, DDate_GR, DDate_HE)) |>
  mutate(across(.cols = c("Name_RU", "Name_EN", "Name_HE", "Sex", "BDate_GR",
                          "BDate_HE", "DDate_GR", "DDate_HE"),
                function(i) str_squish(i))) |> 
  mutate(DDate_HE_for_luach = DDate_HE) |> 
  group_by(Number) |> 
  mutate(person_id = 1:n() |> as.roman()) |> 
  ungroup() |> 
  mutate(ru_last_name = str_extract(Name_RU, "^.*(?=//)") |> str_to_upper(),
         he_last_name = str_extract(Name_HE, "^.*(?=//)"),
         ru_last_name = str_squish(ru_last_name),
         he_last_name = str_squish(he_last_name),
         Name_RU = str_replace(Name_RU, "Неизвестный\\(-ая\\)", "НЕИЗВЕСТНЫЙ"),
         Name_RU = str_remove(Name_RU, "^.*//"),
         Name_HE = str_remove(Name_HE, "^.*//"),
         patronim_ru = str_extract(Name_RU, "(?<=/).*$"),
         patronim_he = str_extract(Name_HE, "(?<=/).*$"),
         Name_RU = str_remove(Name_RU, "/.*$"),
         Name_HE = str_remove(Name_HE, "/.*$"),
         alt_name = str_extract(Name_RU, "\\(.*?\\)"),
         alt_name = str_remove_all(alt_name, "[\\(\\)]"),
         Name_RU = str_remove(Name_RU, "\\(.*?\\)"),
         Name_RU = str_squish(Name_RU),
         patronim_ru_alt = str_extract(patronim_ru, "\\[.*?\\]"),
         patronim_ru_alt = str_remove_all(patronim_ru_alt, "[\\[\\]]"),
         patronim_ru = str_remove(patronim_ru, "\\[.*?\\]"),
         patronim_ru = str_remove(patronim_ru, "\\(.*?\\)"),
         patronim_ru = str_squish(patronim_ru),
         patronim_he = str_squish(patronim_he),
         patronim_he_first_part = str_extract(patronim_he, "^[\\u0590-\\u05FF-]*"),
         patronim_he = str_remove(patronim_he, "^[\\u0590-\\u05FF-]*")) |> 
  separate_wider_delim(patronim_ru, delim = " ", names = c("patronim_ru_1", "patronim_ru_2", "patronim_ru_3", "patronim_ru_4"), too_few = "align_start") |> 
  mutate(patronim_ru_1 = case_when(patronim_ru_1 == "Лев" ~ "Льва",
                                   patronim_ru_1 == "Неизвестный" ~ "Неизвестного",
                                   str_detect(patronim_ru_1, "[бвгджзклмнпрстфхцчшщ]$") ~ str_c(patronim_ru_1, "а"),
                                   str_detect(patronim_ru_1, "[ьй]$") ~ str_replace(patronim_ru_1, "[ьй]$", "я"),
                                   str_detect(patronim_ru_1, "[жшгкх]а$") ~ str_replace(patronim_ru_1, "(?<=[жшгкх])а$", "и"),
                                   str_detect(patronim_ru_1, "[^жшгёуеэоаыяию]а$") ~ str_replace(patronim_ru_1, "(?<=[^жшгёуеэоаыяию])а$", "ы"),
                                   str_detect(patronim_ru_1, "я$") ~ str_replace(patronim_ru_1, "я$", "и"),
                                   TRUE ~ patronim_ru_1),
         patronim_ru_2 = case_when(patronim_ru_2 == "Лев" ~ "Льва",
                                   patronim_ru_2 == "Неизвестный" ~ "Неизвестного",
                                   str_detect(patronim_ru_2, "[бвгджзклмнпрстфхцчшщ]$") ~ str_c(patronim_ru_2, "а"),
                                   str_detect(patronim_ru_2, "[ьй]$") ~ str_replace(patronim_ru_2, "[ьй]$", "я"),
                                   str_detect(patronim_ru_2, "[жшгкх]а$") ~ str_replace(patronim_ru_2, "(?<=[жшгкх])а$", "и"),
                                   str_detect(patronim_ru_2, "[^жшгёуеэоаыяию]а$") ~ str_replace(patronim_ru_2, "(?<=[^жшгёуеэоаыяию])а$", "ы"),
                                   str_detect(patronim_ru_2, "я$") ~ str_replace(patronim_ru_2, "я$", "и"),
                                   TRUE ~ patronim_ru_2),
         patronim_ru_3 = case_when(patronim_ru_3 == "Лев" ~ "Льва",
                                   patronim_ru_3 == "Неизвестный" ~ "Неизвестного",
                                   str_detect(patronim_ru_3, "[бвгджзклмнпрстфхцчшщ]$") ~ str_c(patronim_ru_3, "а"),
                                   str_detect(patronim_ru_3, "[ьй]$") ~ str_replace(patronim_ru_3, "[ьй]$", "я"),
                                   str_detect(patronim_ru_3, "[жшгкх]а$") ~ str_replace(patronim_ru_3, "(?<=[жшгкх])а$", "и"),
                                   str_detect(patronim_ru_3, "[^жшгёуеэоаыяию]а$") ~ str_replace(patronim_ru_3, "(?<=[^жшгёуеэоаыяию])а$", "ы"),
                                   str_detect(patronim_ru_3, "я$") ~ str_replace(patronim_ru_3, "я$", "и"),
                                   TRUE ~ patronim_ru_3),
         patronim_ru_4 = case_when(patronim_ru_4 == "Лев" ~ "Льва",
                                   patronim_ru_4 == "Неизвестный" ~ "Неизвестного",
                                   str_detect(patronim_ru_4, "[бвгджзклмнпрстфхцчшщ]$") ~ str_c(patronim_ru_4, "а"),
                                   str_detect(patronim_ru_4, "[ьй]$") ~ str_replace(patronim_ru_4, "[ьй]$", "я"),
                                   str_detect(patronim_ru_4, "[жшгкх]а$") ~ str_replace(patronim_ru_4, "(?<=[жшгкх])а$", "и"),
                                   str_detect(patronim_ru_4, "[^жшгёуеэоаыяию]а$") ~ str_replace(patronim_ru_4, "(?<=[^жшгёуеэоаыяию])а$", "ы"),
                                   str_detect(patronim_ru_4, "я$") ~ str_replace(patronim_ru_4, "я$", "и"),
                                   TRUE ~ patronim_ru_4),
         patronim_ru_1 = str_squish(patronim_ru_1),
         patronim_ru_2 = str_squish(patronim_ru_2),
         patronim_ru_3 = str_squish(patronim_ru_3),
         patronim_ru_4 = str_squish(patronim_ru_4),
         patronim_he_first_part = str_squish(patronim_he_first_part),
         patronim_he = str_squish(patronim_he),
         ru_last_name = str_squish(ru_last_name),
         child_type_ru = case_when(Sex == "женский" & patronim_ru_1 != "" ~ ", дочь",
                                   Sex == "мужской" & patronim_ru_1 != "" ~ ", сын",
                                   Sex == "неизвестный" & patronim_ru_1 != "" ~ ", сын/дочь"),
         child_type_he = case_when(Sex == "женский" & patronim_he_first_part != "" ~ "בת",
                                   Sex == "мужской" & patronim_he_first_part != "" ~ "בן",
                                   Sex == "неизвестный" & patronim_he_first_part != "" ~ "בן/בת"),
         across(c(ru_last_name, Name_RU, child_type_ru, patronim_ru_1, patronim_ru_2, patronim_ru_3, patronim_ru_4, alt_name, patronim_ru_alt,
                  he_last_name, Name_HE, child_type_he, patronim_he_first_part, patronim_he), function(x) ifelse(is.na(x), "", x)),
         alt_name_full = str_c(alt_name, " ", patronim_ru_alt),
         alt_name_full = str_squish(alt_name_full),
         alt_name_full = if_else(alt_name_full != "", str_c("(", alt_name_full, ")"), ""),
         alt_name_full = if_else(patronim_ru_1 == "", str_remove_all(alt_name_full, "[\\)\\(]"), alt_name_full),
         alt_name_full = if_else((patronim_ru_1 == "" & patronim_ru_alt == "" & alt_name_full != ""), str_c("(", alt_name_full, ")"), alt_name_full),
         Name_RU = str_c(ru_last_name, " ", Name_RU, child_type_ru, " ", patronim_ru_1, " ", patronim_ru_2, " ", patronim_ru_3, " ", patronim_ru_4, alt_name_full),
         Name_HE = str_c(he_last_name, " ", Name_HE, " ", child_type_he, " ", patronim_he_first_part, " ", patronim_he),
         Name_RU = str_squish(Name_RU),
         Name_RU = str_remove(Name_RU, ",$"),
         Name_HE = str_squish(Name_HE),
         Name_HE = str_remove(Name_HE, ",$"),
         Name_RU = str_replace(Name_RU, "НЕИЗВЕСТНЫЙ", "Неизвестный\\(-ая\\)"),
         Name_RU = if_else(Name_RU == "АБРАМОВ Ханука, сын Нисана и Тамара (Хануко Нисанович)",
                           "АБРАМОВ Ханука, сын Нисана и Тамар (Хануко Нисанович)",
                           Name_RU),
         BDate_HE = if_else(BDate_HE == "-.-.-", NA, BDate_HE),
         BDate_GR = if_else(BDate_GR == "-.-.-", NA, BDate_GR),
         DDate_HE = if_else(DDate_HE == "-.-.-", NA, DDate_HE),
         DDate_GR = if_else(DDate_GR == "-.-.-", NA, DDate_GR)) ->
  for_qmd_generation

for_qmd_generation |>
  filter(is.na(DDate_GR) & !is.na(DDate_HE)) |>
  select(Number, DDate_HE) |>
  mutate(DDate_HE_new = str_replace_all(DDate_HE, "Ad1", "Ad")) |> 
  rowwise() |>
  mutate(DDate_GR_suggestion2 = hebrew2greg(DDate_HE_new),
         month = str_extract(DDate_HE_new, "(?<=\\.).*?(?=\\.)"),
         year = str_extract(DDate_HE_new, "(?<=\\.)\\d{4}$") |> as.double(),
         result = case_when(month %in% c("-", "Ki", "Te", "Sh") ~ str_c("-.-.", year-3761, "/", year-3760),
                            month %in% c("Ti", "Ch") ~ str_c("-.-.", year-3761),
                            TRUE ~ str_c("-.-.", year-3760)),
         DDate_GR_suggestion2 = if_else(is.na(DDate_GR_suggestion2), result, as.character(DDate_GR_suggestion2))) |> 
  select(-year, -month, -result) |> 
  ungroup() |>
  na.omit() |>
  mutate(DDate_HE_comment = if_else(str_detect(DDate_GR_suggestion2, "is not a leap year"), DDate_GR_suggestion2, NA),
         DDate_GR_suggestion2 = if_else(str_detect(DDate_GR_suggestion2, "is not a leap year"), NA, DDate_GR_suggestion2),
         across(everything(), as.character)) |> 
  select(-DDate_HE_new)->
  DDate_GR_suggestions

for_qmd_generation |>
  filter(is.na(BDate_GR) & !is.na(BDate_HE)) |>
  select(Number, BDate_HE) |> 
  mutate(BDate_HE_new = str_replace_all(BDate_HE, "Ad1", "Ad")) |> 
  rowwise() |>
  mutate(BDate_GR_suggestion2 = hebrew2greg(BDate_HE_new),
         month = str_extract(BDate_HE_new, "(?<=\\.).*?(?=\\.)"),
         year = str_extract(BDate_HE_new, "(?<=\\.)\\d{4}$") |> as.double(),
         result = case_when(month %in% c("-", "Ki", "Te", "Sh") ~ str_c("-.-.", year-3761, "/", year-3760),
                            month %in% c("Ti", "Ch") ~ str_c("-.-.", year-3761),
                            TRUE ~ str_c("-.-.", year-3760)),
         BDate_GR_suggestion2 = if_else(is.na(BDate_GR_suggestion2), result, as.character(BDate_GR_suggestion2))) |> 
  select(-year, -month, -result) |> 
  ungroup() |>
  na.omit() |>
  mutate(BDate_HE_comment = if_else(str_detect(BDate_GR_suggestion2, "is not a leap year"), BDate_GR_suggestion2, NA),
         BDate_GR_suggestion2 = if_else(str_detect(BDate_GR_suggestion2, "is not a leap year"), NA, BDate_GR_suggestion2),
         across(everything(), as.character)) |> 
  select(-BDate_HE_new)->
  BDate_GR_suggestions

for_qmd_generation |>
  left_join(DDate_GR_suggestions, by = c("Number", "DDate_HE")) |>
  left_join(BDate_GR_suggestions, by = c("Number", "BDate_HE")) |>
  mutate(DDate_GR = if_else(is.na(DDate_GR), str_c(DDate_GR_suggestion2, "*"), DDate_GR),
         BDate_GR = if_else(is.na(BDate_GR), str_c(BDate_GR_suggestion2, "*"), BDate_GR),
         geography = str_extract(Tags, "\\%.*?\\%"),
         geography = str_remove_all(geography, "\\%"),
         Source_Code = as.character(Source_Code)) |>
  mutate(across(where(is.character), function(x) ifelse(is.na(x), " ", x))) |>
  rowwise() |>
  mutate(year = str_extract(DDate_GR, "(?<=[\\./])[\\d-]{1,4}(\\*)?$"),
         year = str_remove(year, "\\*"),
         year = str_replace_all(year, " ", "0"),
         year = case_when(year == "20" ~ "2000",
                          year == "200" ~ "2000",
                          year == "190" ~ "1900",
                          year == "180" ~ "1800",
                          year == "170" ~ "1700",
                          is.na(year) ~ "0",
                          TRUE~year),
         year_he = str_extract(DDate_HE, "(?<=[\\./])[\\d-]{1,4}$"),
         year_he = str_replace(year_he, "-", "0"),
         year = str_replace(year, "-", "0") |> as.double(),
         year_he = if_else(is.na(year_he), "0", year_he),
         Tags = str_squish(Tags),
         Material_code_new = str_split(Material_code, ", ") |> unlist() |> str_c("  - m:", ... = _, collapse = "\n") |> str_remove_all("  - m: "),
         Tag_code_new = str_split(Tags, ", ") |> unlist() |> str_c("  - t:", ... = _, collapse = "\n") |> str_remove_all("  - t:$"),
         Tomb_type_new = Tomb_type |> str_c("  - tt:", ... = _, collapse = "\n") |> str_remove_all("  - tt: "),
         Lang_new = str_split(Lang, ", ") |> unlist() |> str_c("  - la:", ... = _, collapse = "\n") |> str_remove_all("  - la: "),
         Decor_code_new = str_split(Decor_code, ", ") |> unlist() |> str_c("  - d:", ... = _, collapse = "\n") |> str_remove_all("  - d: "),
         geography_new = geography |> str_c("  - ge:", ... = _, collapse = "\n") |> str_remove_all("  - ge: "),
         Lang_new = str_split(Lang, ", ") |> unlist() |> str_c("  - l:", ... = _, collapse = "\n") |> str_remove_all("  - l: "),
         Decor_code_new = str_split(Decor_code, ", ") |> unlist() |> str_c("  - d:", ... = _, collapse = "\n") |> str_remove_all("  - d: ")) |>
  ungroup() |>
  mutate(for_cite = case_when(str_detect(Number, "QBA") ~ str_glue("Каталог центрального еврейского кладбища Куба. Памятник {Number} / Архив полевых исследований Центра «Сэфер» // Мацевалог: корпус еврейской надгробной эпиграфики (v1.0.0) / ред.-сост. М.Е. Васильев, Г.А. Мороз. – DOI: 10.5281/zenodo.21841442. – URL: http://matzevalog.github.io/matzevalog/сеmeteries/{Number}-I (дата обращения: ДД.ММ.ГГГГ)."),
                              str_detect(Number, "SDB") ~ str_glue("Каталог еврейского кладбища г. Стародуба. Памятник {Number} / Архив полевых исследований Центра «Сэфер» // Мацевалог: корпус еврейской надгробной эпиграфики (v1.0.0) / ред.-сост. М.Е. Васильев, Г.А. Мороз. – DOI: 10.5281/zenodo.21841442. – URL: http://matzevalog.github.io/matzevalog/сеmeteries/{Number}-I (дата обращения: ДД.ММ.ГГГГ)."),
                              str_detect(Number, "NVL") ~ str_glue("Каталог еврейского кладбища г. Невеля. Памятник {Number} / Архив полевых исследований Центра «Сэфер» // Мацевалог: корпус еврейской надгробной эпиграфики (v1.0.0) / ред.-сост. М.Е. Васильев, Г.А. Мороз. – DOI: 10.5281/zenodo.21841442. – URL: http://matzevalog.github.io/matzevalog/сеmeteries/{Number}-I (дата обращения: ДД.ММ.ГГГГ)."),
                              TRUE ~ NA),
         Contributor = case_when(str_detect(Number, "QBA") ~ "АНО научно-гуманитарный центр «Сэфер»",
                                 str_detect(Number, "SDB") ~ "АНО научно-гуманитарный центр «Сэфер»",
                                 str_detect(Number, "NVL") ~ "АНО научно-гуманитарный центр «Сэфер»",
                                 TRUE ~ NA)) |> 
  distinct() ->
  for_qmd_generation_second_step

for_qmd_generation_second_step |>
  mutate(gender_new = str_c("  - g:", Sex),
         place_tag_new = place_tag |> str_c("  - c:", ... = _),
         BDate_GR = str_squish(BDate_GR),
         BDate_GR = if_else(BDate_GR == "", "--", BDate_GR),
         DDate_GR = str_squish(DDate_GR),
         DDate_GR = if_else(DDate_GR == "", "--", DDate_GR),
         BDate_HE = str_squish(BDate_HE),
         BDate_HE = if_else(BDate_HE == "", "--", BDate_HE),
         DDate_HE = str_squish(DDate_HE),
         DDate_HE = if_else(DDate_HE == "", "--", DDate_HE),
         name_dates = str_glue(
'
::: {{.name-ru-style}}
**{Name_RU}**
:::

::: {{.name-he-style}}
{Name_HE}
:::

:::: {{.date-panel}}
::: {{.d-flex .align-items-start .gap-2}}
![](../additional_images/Cradle-bn.svg "Дата рождения"){{.nolightbox style="width: 1.4em; min-width: 1.2em; cursor: help;"}}

::: {{style="min-width: 6.5em"}}
{BDate_GR} 

[{BDate_HE}]{{.text-muted}}
:::
:::

::: {{.d-flex .align-items-start .gap-2}}
![](../additional_images/Tombstone-bn.svg "Дата смерти"){{.nolightbox style="width: 1.4em; min-width: 1.2em; cursor: help;"}}

::: {{}}
{DDate_GR} 

[{DDate_HE}]{{.text-muted}}
:::
:::
::::

')) |>
  group_by(Number) |>
  mutate(name_dates = str_c(name_dates, collapse = "\n---\n\n"),
         Place2 = case_when(place == "Куба (центр.)" ~ "Куба (центральное)",
                            place == "Стародуб" ~ "Стародуб",
                            place == "Невель" ~ "Невель")) |>
  str_glue_data(
'
---
title: "{Number}"
place: |
    [{place}](./cemeteries/{place_tag}.html "Перейти на страницу кладбища")

    [{country}]{{.text-muted}}
country-code: {country_code}
name-ru: "{Name_RU}"
name-he: "{Name_HE}"
year-gr: {year}
year-he: {year_he}
categories:
{place_tag_new}
{gender_new}
{Tomb_type_new}
{geography_new}
{Lang_new}
{Decor_code_new}
{Material_code_new}
{Tag_code_new}
lightbox: true
format:
  html:
    df-print: kable
include-in-header:
  - text: |
      <style>
         .quarto-title {{ display: none; }}

         #quarto-content>* {{
            padding-top: 0.4em;
         }}

         .custom-frame,
         .tab-content {{
            padding-bottom: 0.6em;
         }}

         .panel-tabset {{ margin-top: 1em; }}
         table tbody tr:nth-of-type(odd) {{
            background-color: rgba(0, 0, 0, 0.04) !important;
         }}

         .nav-link {{
            font-size: small;
         }}

         table, table tr, table th, table td {{
            border: none !important;
            border-bottom: none !important;
            border-top: none !important;
         }}

          .name-ru-style p {{ font-size: 1.2em; margin-bottom: 0.1em; }}
          .name-he-style p {{ font-size: 1.25em; margin-bottom: 0; color: #929292; }}

          #title-block-header {{ margin-block-end: 0em; }}

          .reduced-intervals p {{ margin-bottom: 0; }}
          
          .date-panel p {{
              margin-top: 0;
              margin-bottom: 0;
          }}

          .date-panel {{
              display: flex;
              flex-wrap: wrap;
              align-items: flex-start;
              gap: 0.6rem 2rem;
              margin-top: 0.8em;
          }}
                
         .figure p {{
              overflow: hidden;
              border-radius: 0.25rem;
              margin-bottom: 1.2em !important;
          }}
          
          .figure img {{
              transition: transform 0.2s ease-in-out, filter 0.2s ease-in-out;
              margin-bottom: 0em;
              display: block;
          }}
        
          .figure img:hover {{
              transform: scale(1.05);
              filter: brightness(100%);
          }}

          .custom-table td:nth-child(1) {{
              color: #929292;
          }}

          table.caption-top.table-sm th:first-child,
          table.caption-top.table-sm td:first-child {{
            width: 28%;
          }}

          table.caption-top.table-sm td:nth-child(2) {{
              color: #929292;
              font-size: 0.92em;
              padding-right: 0.8em;
              padding-left: 0.8em;
          }}

          .table-striped tr {{
            --bs-table-accent-bg: #fff;
            vertical-align: middle;
          }}

          pre > code.sourceCode > span {{
            color: var(--bs-body-color);
            font-size: var(--bs-body-font-size);
            padding-right: 26px;
          }}

          div.sourceCode {{ 
          background-color: #f9f9f9;
          }}

          div.sourceCode pre, 
          div.sourceCode pre code {{
            border: none !important;
            background-color: transparent !important;
          }}

      </style>
---



::: {{.reduced-intervals style="display: flex; flex-wrap: wrap; justify-content: space-between; align-items: center; width: 100%; gap: 0.6rem 1rem; margin-top: 0; margin-bottom: 1em;"}}

::: {{style="flex: 0 1 auto; min-width: 0; font-size: 1em;"}}
[{Place2}](../cemeteries/{place_tag}.html) > {Number}
:::

::: {{.d-flex .gap-2 style="flex: 0 0 auto;"}}
[[{{{{< fa solid arrow-left size=1x >}}}}]{{style="vertical-align: baseline;"}} {previous_tomb}](../tombstones/{previous_tomb}-I.qmd "Предыдущий памятник"){{.btn {status_for_previous} .btn-outline-info .btn-sm role="button"}}

[{next_tomb} [{{{{< fa solid arrow-right size=1x >}}}}]{{style="vertical-align: baseline;"}}](../tombstones/{next_tomb}-I.qmd "Следующий памятник"){{.btn {status_for_next} .btn-outline-info .btn-sm role="button"}}
:::

:::



```{{r}}
suppressPackageStartupMessages(library(tidyverse))
```


:::: {{style="display: flex; width: 100%; gap: clamp(0.6em, 1.5vw, 1.2em);"}}

::: {{style="flex: 0 0 20%; min-width: 0;"}}

```{{r}}
#| lightbox:
#|   group: photos

{image}

```

:::

::: {{style="flex: 1 1 auto; min-width: 0;"}}

::: {{.custom-frame}}
::: {{.table-responsive}}
{name_dates}
:::
:::

::: {{.panel-tabset .shrunk-tabs}}

#### [{{{{< fa solid align-center size=sm title="Эпитафия" >}}}}]{{style="vertical-align: middle;"}} [Эпитафия]{{.d-none .d-md-inline .extra-left-margin}}

```{{r}}
tibble(`Оригинал` = "{Epitaph}",
       `Перевод` = "{Trans_RU}") |>
  mutate(`Оригинал` = str_split(`Оригинал`, "\n"),
         `Перевод` = str_split(`Перевод`, "\n")) |>
  unnest_longer(c(`Оригинал`, `Перевод`)) |> 
  mutate(id = 1:n()) |> 
  relocate(id, .before = Перевод) |> 
  rename(` ` = id) |> 
  knitr::kable(align = c("r", "c", "l"))
```

---

:::: {{.custom-table-wrap .table-responsive}}
::: {{.list-table .borderless header-rows=0 aligns="l,l" tbl-colwidths="[21,79]"}}
- - Примечания
  - {Notes_RU}

- - Язык
  - {Lang}

- - Метки
  - {Tags}

:::
::::

#### [{{{{< fa solid monument size=sm title="Памятник" >}}}}]{{style="vertical-align: middle;"}} [Памятник]{{.d-none .d-md-inline .extra-left-margin}}

:::: {{.custom-table-wrap .table-responsive}}
::: {{.list-table .borderless header-rows=0 aligns="l,l" tbl-colwidths="[21,79]"}}
- - Тип памятника
  - {Tomb_type}

- - Материал
  - {Material_code} ({Material_RU})

- - Размеры
  - {Dimensions}

- - Тип декора
  - {Decor_code}

- - Элементы декора
  - {Decor_RU}

- - Координаты
  - [{Coordinates}](https://www.google.com/maps/place/{Coordinates} "Показать на карте")

:::
::::

#### [{{{{< fa solid box-archive size=sm title="Источник" >}}}}]{{style="vertical-align: middle;"}} [Источник]{{.d-none .d-md-inline .extra-left-margin}}

:::: {{.custom-table-wrap .table-responsive}}
::: {{.list-table .borderless header-rows=0 aligns="l,l" tbl-colwidths="[21,79]"}}
- - Место хранения
  - {Archive}

- - Исходный ID
  - {Source_Code}

- - Правообладатель
  - {Contributor}

- - Контакты
  - [{Contacts}](mailto:{Contacts})

- - Условия использования
  - {license}

:::
::::

#### [{{{{< fa solid quote-right size=sm title="Ссылка для цитирования" >}}}}]{{style="vertical-align: middle;"}} [Ссылка для цитирования]{{.d-none .d-md-inline .extra-left-margin}}

::: {{.table-responsive}}
```{{.default .code-overflow-wrap}}
{for_cite}
```
:::

:::

:::

:::

') ->
  result

options(readr.show_progress = FALSE)

walk(seq_along(result),
     function(i){

  result[i] |>
    write_lines(str_c("tombstones/", for_qmd_generation$Number[i], "-", for_qmd_generation$person_id[i], ".qmd"))

})


