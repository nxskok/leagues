## ------------------------------------------------------------------------------------------
library(tidyverse)
library(lubridate)
library(rvest)
library(stringdist)
library(conflicted)
conflict_prefer("filter", "dplyr")
conflicts_prefer(tidyr::extract)
source("20180726_functions.R")
source("stats_functions.R")
source("ptf_functions.R")
options(dplyr.summarise.inform = FALSE)


## ------------------------------------------------------------------------------------------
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


## ------------------------------------------------------------------------------------------
tmpname <- str_c(tempfile("stats_", "."), ".txt")
tmpname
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

print("Got forms")


## ------------------------------------------------------------------------------------------
wanted <- c("sco_premiership_2025-2026.rds",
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
predictions %>% mutate(match = str_c(t1, " v ", t2)) %>% 
  select(fname, match, ppd) %>% 
  filter(fname %in% wanted) -> preds1


## ------------------------------------------------------------------------------------------
ptf <- read_csv(tmpname)
ptf %>% mutate(r = row_number()) -> ptf

print("Got ptf")

## ------------------------------------------------------------------------------------------
preds1 %>% mutate(which = amatch(match, ptf$game, method = "lcs", maxDist = 25)) %>% 
  mutate(ptf_match = ptf$game[which]) %>% 
  select(match, ptf_match, ppd) %>% 
  drop_na() %>% left_join(ptf, join_by(ptf_match == game)) %>% 
  # unnest(ppd)
  select(match, ptf_match, ppd, res, scores, r) %>% 
  arrange(r) -> preds2

print("Made predictions")

## ------------------------------------------------------------------------------------------
# res_12x("2-1")
preds2 %>% 
  mutate(dist = stringdist(match, ptf_match, method = "lv")) %>% 
  group_by(ptf_match) %>% 
  filter(dist == min(dist)) %>% 
  ungroup() %>% 
  rowwise() %>% 
  mutate(pred = ept_ptf(ppd, res, scores)) %>% 
  mutate(prr = res_res(pred)) %>% 
  mutate(pr = str_detect(res, prr)) %>% 
  mutate(ps = !str_detect(scores, pred)) %>% 
  select(match, ptf_match, pred, pr, ps) %>% 
  knitr::kable()
  # View("predictions")

print("Matched up")

## ------------------------------------------------------------------------------------------
cp_pts <- function(p1, p2, score) {
  oo <- str_split_1(score, "-")
  o1 <- as.numeric(oo[1])
  o2 <- as.numeric(oo[2])
  pr <- res(p1, p2)
  or <- res(o1, o2)
  pd <- p1-p2
  od <- o1-o2
  diff1 <- abs(p1-o1) + abs(p2-o2) + abs(pd-od)
  diff2 <- abs(p1-o1) + abs(p2-o2)
  case_when(
    pr == or ~ max(20-diff1, 8),
    TRUE     ~ max(8-diff2, 0) 
  )
}

ept_cp <- function(p) {
  crossing(pred1=0:6, pred2=0:6, p) %>% 
    rowwise() %>% 
    mutate(pt = cp_pts(pred1, pred2, score)) %>% # goal difference here too
    group_by(pred1, pred2) %>% 
    summarize(ept = sum(pt*p)) %>% 
    arrange(desc(ept)) %>% 
    ungroup() %>% 
    slice(1) %>%
    mutate(pred = str_c(pred1, "-", pred2)) %>% 
    pull(pred)
}

print("Doing Italy preds")

## ------------------------------------------------------------------------------------------
preds1 %>% 
  filter(str_detect(fname, "^ita_")) %>% 
  rowwise() %>% 
  mutate(pred = ept_cp(ppd)) %>% 
  arrange(match) %>% 
  select(match, pred) %>% 
  knitr::kable()
  # View("italy_predictions")

