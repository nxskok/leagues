# ptf_functions.R


res <- function(s1, s2) {
  case_when(
    s1<s2  ~ "0",
    s1==s2 ~ "1",
    s1>s2  ~ "2" 
  )
}

res_12x <- function(x) {
  tibble(x = x) %>% 
    separate_wider_delim(x, delim = "-", names = c("s1", "s2")) %>% 
    mutate(result = case_when(
      s1 < s2  ~ "2",
      s1 == s2 ~ "X",
      s1 > s2  ~ "1"
    )) %>% 
    pull(result)
}

res_res <- function(x) {
  tibble(x = x) %>% 
    separate_wider_delim(x, delim = "-", names = c("s1", "s2")) %>% 
    mutate(result = case_when(
      s1 < s2  ~ "0",
      s1 == s2 ~ "1",
      s1 > s2  ~ "2"
    )) %>% 
    pull(result)
}


ptf_pts <- function(p1, p2, o1, o2, resses, scores) {
  pr <- res(p1, p2)
  or <- res(o1, o2)
  r_correct <- pr == or
  s_correct <- (p1 == o1) & (p2 == o2)
  r_bonus <- str_detect(resses, or) & r_correct
  # return(list(pr, or, r_correct, s_correct, r_bonus))
  s_bonus <- !str_detect(scores, str_c(o1, "-", o2)) & s_correct
  r_correct + 2*s_correct + 2*r_bonus + 2*s_bonus
}

ptf_gd <- function(s1, s2) {
  case_when(
    s1 != s2 ~ -abs(s1-s2),
    s1 == 0  ~ 1,
    TRUE     ~ 2*s1
  )
}

cp_pts <- function(p1, p2, o1, o2) {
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

# expected points by prediction

ept_ptf <- function(p, resses, scores) {
  crossing(pred1=0:6, pred2=0:6, p) %>% 
    unnest(p) %>% 
    separate_wider_delim(score, delim = "-", names = c("s1", "s2")) %>% 
    mutate(across(starts_with("s"), as.numeric)) %>% 
    rowwise() %>% 
    mutate(pt = ptf_pts(pred1, pred2, s1, s2, resses, scores)) %>% # goal difference here too
    group_by(pred1, pred2) %>% 
    summarize(ept = sum(pt*p)) %>% 
    arrange(desc(ept)) %>% 
    ungroup() %>% 
    slice(1) %>%
    mutate(pred = str_c(pred1, "-", pred2)) %>% 
    pull(pred)
}

ept_cp <- function(p) {
  crossing(pred1=0:6, pred2=0:6, p) %>% 
    rowwise() %>% 
    mutate(pt = cp_pts(pred1, pred2, s1, s2)) %>% # goal difference here too
    group_by(pred1, pred2) %>% 
    summarize(ept = sum(pt*p)) %>% 
    arrange(desc(ept)) %>% 
    ungroup() %>% 
    slice(1) %>%
    mutate(pred = str_c(pred1, "-", pred2)) %>% 
    pull(pred)
}

