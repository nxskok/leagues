## -----------------------------------------------------------------------------------------------------
library(tidyverse)
library(lubridate)
library(rvest)
library(stringdist)
library(conflicted)
conflict_prefer("filter", "dplyr")
conflicts_prefer(tidyr::extract)
conflicts_prefer(dplyr::lag)
conflicts_prefer(dplyr::filter)
source("20180726_functions.R")
source("stats_functions.R")
source("ptf_functions.R")
source("oddschecker_functions.R")
options(dplyr.summarise.inform = FALSE)



## -----------------------------------------------------------------------------------------------------
# library(tidyverse)
# library(conflicted)
# library(rvest)
# library(stringdist)
# library(conflicted)
# conflict_prefer("filter", "dplyr")
# conflicts_prefer(tidyr::extract)
# source("oddschecker_functions.R")
# conflicts_prefer(dplyr::lag)
# conflicts_prefer(dplyr::filter)


## -----------------------------------------------------------------------------------------------------
filename <- "thing.txt"
lines <- readLines(filename)
# lines


## -----------------------------------------------------------------------------------------------------
enframe(lines) %>%
filter(!str_detect(value, "^$")) %>% 
  filter(!str_detect(value, "^[wdl]+$")) %>%
  filter(!str_detect(value, "\\t"))%>% 
  filter(!str_detect(value, "Stats")) %>% 
  filter(!str_detect(value, "logo")) %>% 
  mutate(numberical = as.double(value)) %>% 
    mutate(first = !is.na(lead(numberical, 2)) & is.na(lead(numberical, 1))) %>% 
  mutate(first_team = ifelse(first, value, NA),
         second_team = ifelse(lag(first, 1), value, NA),
         group = cumsum(first)) %>% 
  mutate(item = coalesce(first_team, second_team, as.character(numberical))) %>% 
  drop_na(item) %>% 
  mutate(col_name = case_when(
    !is.na(first_team) ~ "first",
    !is.na(second_team) ~ "second",
    !is.na(numberical) ~ "odds",
    TRUE ~ "error"
  )) %>% 
  select(group, item, col_name) %>% 
pivot_wider(names_from = col_name, values_from = item) %>%
  unnest_legacy(first, second) %>% 
  unnest_wider(odds, names_sep = "_") %>% 
  select(r = group, first, second, starts_with("odds")) -> all_odds
# all_odds %>% knitr::kable()

print("Read in odds")


## -----------------------------------------------------------------------------------------------------
# enframe(lines) %>%
# filter(!str_detect(value, "^$")) %>% 
#   filter(!str_detect(value, "^[wdl]+$")) %>%
#   filter(!str_detect(value, "\\t"))%>% 
#   filter(!str_detect(value, "Stats")) %>% 
#   filter(!str_detect(value, "logo")) 
# %>% 
#   separate(value, into = c("o1", "o2"), convert = TRUE, remove = FALSE, sep = "/") %>% 
#   mutate(numberical = as.double(o1) / as.double(o2)) %>% 
#   mutate(first = !is.na(lead(numberical, 2)) & is.na(lead(numberical, 1))) %>% 
#   mutate(first_team = ifelse(first, value, NA),
#          second_team = ifelse(lag(first, 1), value, NA),
#          group = cumsum(first)) %>% 
#   mutate(item = coalesce(first_team, second_team, as.character(numberical))) %>% 
#   drop_na(item) %>% 
#   mutate(col_name = case_when(
#     !is.na(first_team) ~ "first",
#     !is.na(second_team) ~ "second",
#     !is.na(numberical) ~ "odds",
#     TRUE ~ "error"
#   )) %>% 
#   select(group, item, col_name) %>% 
# pivot_wider(names_from = col_name, values_from = item) %>%
#   unnest_legacy(first, second) %>% 
#   unnest_wider(odds, names_sep = "_") %>% 
#   select(r = group, first, second, starts_with("odds")) -> all_odds
# all_odds


## -----------------------------------------------------------------------------------------------------
all_odds %>% 
  mutate(across(starts_with("odds"), ~1/as.numeric(.))) %>% 
  mutate(total = odds_1 + odds_2 + odds_3) %>% 
  mutate(across(starts_with("odds"), ~./total)) %>% 
  select(-total) -> all_odds
# all_odds


all_odds %>% 
  rename(p1 = odds_1, px = odds_2, p2 = odds_3) %>% 
  rowwise() %>% 
  mutate(lambda = list(opt_lambda(c(p1, px, p2)))) %>% 
  unnest_wider(lambda, names_sep = "")  -> dd
# dd %>% select(first, second, starts_with("l")) %>% arrange(first)
write_csv(dd, "oc.csv")

print("Created lambdas")

## -----------------------------------------------------------------------------------------------------
oc <- read_csv("oc.csv")
# oc


## -----------------------------------------------------------------------------------------------------
the_url <- "https://www.predictthefootball.com/?lang=en_us"
sess <- session(the_url)
form <- html_form(sess)
# form
filled_form <- html_form_set(form[[1]],
                          "LoginForm[email]" = Sys.getenv("PTF_USER"),
                          "LoginForm[password]" = Sys.getenv("PTF_PASS"),
                          "LoginForm[rememberMe]" = 1
                          )

session_submit(sess, filled_form)


## -----------------------------------------------------------------------------------------------------
tmpname <- str_c(tempfile("stats_", "."), ".txt")
# tmpname
leagues <- read_csv("short_url.csv")
# leagues %>% mutate(form = map(url, ~get_form(., sess)))
# there is a problem with sweden
# leagues %>% filter(short != "se") -> leagues
# put above back when sweden back
leagues %>% 
  rowwise() %>% 
  mutate(form = list(get_form(url, sess))) -> d
d %>% unnest(form) %>% 
  mutate(fixture = str_c(name_1, " v ", name_2)) %>% 
  select(game = fixture, 
         res = results, 
         league = short,
         howmany = game_number,
         scores
         ) %>% 
  write_csv(tmpname)



## -----------------------------------------------------------------------------------------------------
wanted <- c("swe_allsvenskan_2025.rds", 
            "sco_premiership_2025-2026.rds",
            "eng_championship_2025-2026.rds",
            "eng_premier-league_2025-2026.rds",
            "fra_ligue-1_2025-2026.rds",
            "esp_primera-division_2025-2026.rds",
            "ger_bundesliga_2025-2026.rds",
            "ita_serie-a_2025-2026.rds",
            "gre_super-league_2025-2026.rds",
            "uefa_champions-league_2025-2026.rds",
            "uefa_europa-league_2025-2026.rds"
            ) # add others here as they start
predictions <- read_rds("../world-football/predictions.rds")
# View(predictions, "wf_predictions")
# predictions
predictions %>% mutate(match = str_c(t1, " v ", t2)) %>% 
  select(fname, match, ppd) %>% 
  filter(fname %in% wanted) -> preds1
# preds1


## -----------------------------------------------------------------------------------------------------
ptf <- read_csv(tmpname)
ptf %>% mutate(r = row_number()) -> ptf
# ptf

print("Read in ptf")

## -----------------------------------------------------------------------------------------------------
oc %>% mutate(match = str_c(first, " v ", second)) %>% 
  select(match, lambda1, lambda2) %>% 
  mutate(which = amatch(match, ptf$game, method = "lcs", maxDist = 30)) %>% 
  mutate(ptf_match = ptf$game[which]) %>% 
  select(match, ptf_match, lambda1, lambda2) -> dd1
# dd1

print("Matched up games")


## -----------------------------------------------------------------------------------------------------
make_ppd_from_lambda <- function(l1, l2, no_draw = FALSE) {
  crossing(s1 = 0:6, s2 = 0:6) %>% 
    rowwise() %>% 
    mutate(p = dpois(s1, l1) * dpois(s2, l2)) %>% 
    arrange(desc(p)) %>% 
    ungroup() -> x2
  if (no_draw) {
    x2 %>% 
      filter(s1 != s2) %>% 
      mutate(p = p / sum(p)) -> x3
  } else {
    x3 <- x2
  }
  x3 %>% 
    unite(score, starts_with("s"), sep = "-") 
}
# make_ppd_from_lambda(2, 1.1, FALSE)


## -----------------------------------------------------------------------------------------------------
no_draw <- TRUE
dd1 %>% 
  rowwise() %>% 
  mutate(ppd = list(make_ppd_from_lambda(lambda1, lambda2, no_draw))) %>% 
  select(match, ptf_match, ppd) %>% 
  left_join(ptf, join_by(ptf_match == game)) %>%
  arrange(r) %>% 
  select(match, ptf_match, ppd, res, scores) -> dd2
# dd2

print("made ppd")

## -----------------------------------------------------------------------------------------------------
dd2 %>% 
  rowwise() %>% 
  mutate(pred = ept_ptf(ppd, res, scores)) %>% 
  mutate(prr = res_res(pred)) %>% 
  mutate(pr = str_detect(res, prr)) %>% 
  mutate(ps = !str_detect(scores, pred)) %>% 
  select(match, ptf_match, pred, pr, ps) %>% 
  knitr::kable()


