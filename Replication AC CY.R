###############################
# Talking About Each Other — Full Replication Script
# Inputs expected in your working env:
#   /mnt/data/FinalData.csv
###############################

# ========== 0) Packages (install if missing) ==========
need <- c(
  "tidyverse","janitor","stringr","forcats","broom",
  "lmtest","sandwich","gt","writexl","flextable","officer","scales"
)
to_install <- setdiff(need, rownames(installed.packages()))
if (length(to_install)) {
  # If prompted "use a personal library?" choose yes.
  install.packages(to_install)
}
invisible(lapply(need, require, character.only = TRUE))

# Optional for PNG export of gt tables:
# install.packages("webshot2"); library(webshot2)

# ========== 1) Load & standardize ==========
csv_path <- "~/Library/CloudStorage/Dropbox/GOV 2020/CiminoLiuReplicationData/FinalData.csv"
df_raw <- read.csv(csv_path, stringsAsFactors = FALSE, check.names = FALSE)
df <- df_raw %>% janitor::clean_names()

# Helper: pick first available column among candidates
pick <- function(x, candidates) {
  for (nm in candidates) if (nm %in% names(x)) return(nm)
  stop(paste("None of these columns found:", paste(candidates, collapse = ", ")))
}

campaign_col <- pick(df, c("campaign","is_campaign","campaign_period"))
party_col    <- pick(df, c("party_status","party.status","status","gov_opp","govopp"))
self_col     <- pick(df, c("self_reference","selfref","self_ref","self.reference","self"))
other_col    <- pick(df, c("other_reference","otherref","other_ref","other.reference","other"))

# Robust 0/1 parser for 'campaign'
as01_campaign <- function(v) {
  vv <- tolower(trimws(as.character(v)))
  out <- suppressWarnings(as.numeric(vv))
  out <- ifelse(is.na(out),
                ifelse(vv %in% c("true","yes","y","campaign"), 1,
                       ifelse(vv %in% c("false","no","n","non-campaign","noncampaign","non campaign"), 0, NA)),
                out)
  as.integer(round(out))
}

# ========== 2) Recode Gov/Opp & build outcomes ==========
d <- df %>%
  mutate(
    # campaign -> 0/1
    campaign = as01_campaign(.data[[campaign_col]]),
    
    # Normalize party status and map to Gov/Opp (PM + junior partner -> Government)
    party_status_clean = stringr::str_to_lower(stringr::str_squish(as.character(.data[[party_col]]))),
    gov = case_when(
      str_detect(party_status_clean, "opposition") ~ "Opposition",
      str_detect(party_status_clean, "prime minister|party of the prime minister|\\bpm\\b") ~ "Government",
      str_detect(party_status_clean, "junior") ~ "Government",
      str_detect(party_status_clean, "coalition|government|gov") ~ "Government",
      TRUE ~ NA_character_
    ),
    
    # Self / Other as coded binaries; keep NA when missing
    self_raw  = suppressWarnings(as.numeric(.data[[self_col]])),
    other_raw = suppressWarnings(as.numeric(.data[[other_col]])),
    self  = ifelse(is.na(self_raw),  NA_integer_, as.integer(self_raw  > 0)),
    other = ifelse(is.na(other_raw), NA_integer_, as.integer(other_raw > 0))
  ) %>%
  # derive joint outcomes (set to NA if either component is NA)
  mutate(
    neither    = ifelse(!is.na(self) & !is.na(other), as.integer(self==0 & other==0), NA_integer_),
    only_self  = ifelse(!is.na(self) & !is.na(other), as.integer(self==1 & other==0), NA_integer_),
    only_other = ifelse(!is.na(self) & !is.na(other), as.integer(self==0 & other==1), NA_integer_),
    both       = ifelse(!is.na(self) & !is.na(other), as.integer(self==1 & other==1), NA_integer_)
  ) %>%
  filter(!is.na(gov)) %>%                                        # drop unknown party status
  mutate(
    gov = forcats::fct_relevel(factor(gov), "Opposition","Government"), # baseline = Opposition
    campaign = as.integer(campaign)
  )

# Quick sanity checks
print(d %>% count(gov))
print(d %>% count(campaign))

if (nlevels(d$gov) < 2) stop("Government/Opposition recode has <2 levels. Check 'party_status' strings and recode rules above.")

# ========== 3) Group-percentage summary table (exportable) ==========
summarise_refs <- function(data) {
  data %>%
    summarise(
      `Self-Reference`  = mean(self,        na.rm = TRUE),
      `Other-Reference` = mean(other,       na.rm = TRUE),
      `Neither`         = mean(neither,     na.rm = TRUE),
      `Only Self`       = mean(only_self,   na.rm = TRUE),
      `Only Other`      = mean(only_other,  na.rm = TRUE),
      `Both`            = mean(both,        na.rm = TRUE),
      N = n()
    )
}

# 3.1 Campaign period (Non-campaign vs Campaign)
tbl_campaign <- d %>%
  group_by(campaign) %>% summarise_refs() %>%
  mutate(Grouping = ifelse(campaign==1,"Campaign","Non-Campaign")) %>%
  select(Grouping, `Self-Reference`:`Both`, N)

# 3.2 Government vs Opposition
tbl_gov <- d %>% group_by(gov) %>% summarise_refs() %>% rename(Grouping = gov)

# 3.3 Interaction: Campaign x Government
tbl_x <- d %>%
  group_by(gov, campaign) %>% summarise_refs() %>%
  mutate(Grouping = paste(gov, ifelse(campaign==1,"Campaign","Non-Campaign"), sep=" x ")) %>%
  select(Grouping, `Self-Reference`:`Both`, N)

summary_table_raw <- bind_rows(tbl_campaign, tbl_gov, tbl_x)

summary_table_pct <- summary_table_raw %>%
  mutate(across(`Self-Reference`:`Both`, ~ scales::percent(.x, accuracy = 0.1)))

# Export summary table
write.csv(summary_table_raw, "SummaryTable_raw.csv", row.names = FALSE)
writexl::write_xlsx(summary_table_pct, "SummaryTable_percent.xlsx")

gt_summary <- summary_table_pct %>%
  gt() %>%
  tab_header(title = "Reference Summary Table",
             subtitle = "Campaign Period, Government vs. Opposition, and Campaign × Government") %>%
  cols_label(Grouping="Grouping", N="N")

gtsave(gt_summary, "SummaryTable.html")
# Optional PNG
# gtsave(gt_summary, "SummaryTable.png")

ft_summary <- flextable::flextable(summary_table_pct) %>% autofit()
flextable::save_as_docx(`Reference Summary Table` = ft_summary, path = "SummaryTable.docx")

# ========== 4) Table 1: LPMs with robust SEs & stars ==========
# Fit six linear probability models (baseline = Opposition, Non-campaign)
m1 <- lm(self       ~ campaign*gov, data = d)
m2 <- lm(other      ~ campaign*gov, data = d)
m3 <- lm(neither    ~ campaign*gov, data = d)
m4 <- lm(only_self  ~ campaign*gov, data = d)
m5 <- lm(only_other ~ campaign*gov, data = d)
m6 <- lm(both       ~ campaign*gov, data = d)

# Robust (HC1) SEs
tidyHC <- function(m) broom::tidy(lmtest::coeftest(m, vcov = sandwich::vcovHC(m, type = "HC1")))
rob <- list(
  self       = tidyHC(m1),
  other      = tidyHC(m2),
  neither    = tidyHC(m3),
  only_self  = tidyHC(m4),
  only_other = tidyHC(m5),
  both       = tidyHC(m6)
)

# Pull specific rows (campaign, govGovernment, interaction)
want_terms <- c("campaign", "govGovernment", "campaign:govGovernment")
row_labels <- c("Campaign period","Government (vs Opposition)","Campaign × Government")
star <- function(p) ifelse(is.na(p),"", ifelse(p<.01,"****", ifelse(p<.05,"***", ifelse(p<.10,"**", ifelse(p<.15,"*","")))))

collect_col <- function(tt) {
  tt2 <- tt %>% filter(term %in% want_terms) %>%
    right_join(tibble(term = want_terms), by="term") %>%   # keep order even if term absent
    mutate(est_str = sprintf("%.3f%s", estimate, star(p.value)))
  tt2$est_str
}

table1_df <- tibble(Row = row_labels)
table1_df[["Self Reference"]]   <- collect_col(rob$self)
table1_df[["Other Reference"]]  <- collect_col(rob$other)
table1_df[["Neither"]]          <- collect_col(rob$neither)
table1_df[["Only self"]]        <- collect_col(rob$only_self)
table1_df[["Only other"]]       <- collect_col(rob$only_other)
table1_df[["Both"]]             <- collect_col(rob$both)

# Export raw coef/SE/P for full transparency
merge_for_export <- function(name, tt) { tt %>% mutate(outcome = name) }
table1_long_raw <- bind_rows(
  merge_for_export("self", rob$self),
  merge_for_export("other", rob$other),
  merge_for_export("neither", rob$neither),
  merge_for_export("only_self", rob$only_self),
  merge_for_export("only_other", rob$only_other),
  merge_for_export("both", rob$both)
)
write.csv(table1_long_raw, "Table1_LPM_raw.csv", row.names = FALSE)

# Pretty exports (HTML/Docx/CSV/Excel)
gt_lpm <- table1_df %>%
  gt() %>%
  tab_header(title = "Table 1: Direction of Reference, LPMs") %>%
  tab_source_note(md("Cells report coefficients with significance stars: * p<0.15, ** p<0.10, *** p<0.05, **** p<0.01. Baseline is Opposition in the non-campaign period."))

gtsave(gt_lpm, "Table1_LPM.html")
# Optional PNG:
gtsave(gt_lpm, "Table1_LPM.png")

write.csv(table1_df, "Table1_LPM.csv", row.names = FALSE)
writexl::write_xlsx(table1_df, "Table1_LPM.xlsx")

ft_lpm <- flextable::flextable(table1_df) %>% autofit()
flextable::save_as_docx(`Table 1: Direction of Reference, LPMs` = ft_lpm, path = "Table1_LPM.docx")

# ========== 5) Console prints (so you see results immediately) ==========
cat("\n=== Reference Summary Table (percentages) ===\n")
print(summary_table_pct)

cat("\n=== Table 1: Direction of Reference, LPMs (coef + stars) ===\n")
print(table1_df)

cat("\nFiles written:\n",
    "- SummaryTable_raw.csv\n",
    "- SummaryTable_percent.xlsx\n",
    "- SummaryTable.html\n",
    "- SummaryTable.docx\n",
    "- Table1_LPM_raw.csv (full robust coefs/SE/p)\n",
    "- Table1_LPM.csv\n",
    "- Table1_LPM.xlsx\n",
    "- Table1_LPM.html\n",
    "- Table1_LPM.docx\n", sep = "")
