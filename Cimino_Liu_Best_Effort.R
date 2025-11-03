# ===== Packages =====
library(tidyverse)
library(janitor)
library(writexl)      
library(gt)           
library(flextable)    
library(officer)

# ===== Load & prep =====
df <- read.csv("~/Library/CloudStorage/Dropbox/GOV 2020/CiminoLiuReplicationData/FinalData.csv", stringsAsFactors = FALSE, check.names = FALSE) %>%
  janitor::clean_names()

# Adjust these if names differ in your CSV
campaign_col <- "campaign"
party_col    <- "party_status"
self_col     <- "self_reference"
other_col    <- "other_reference"

df <- df %>%
  mutate(
    campaign = as.numeric(.data[[campaign_col]]),
    party_status = tolower(trimws(as.character(.data[[party_col]]))),
    group = case_when(
      party_status %in% c("pm","prime minister","junior partner","government","gov","coalition") ~ "Government",
      TRUE ~ "Opposition"
    ),
    self_ref  = as.numeric(.data[[self_col]]),
    other_ref = as.numeric(.data[[other_col]]),
    self_ref  = ifelse(self_ref > 0, 1, 0),
    other_ref = ifelse(other_ref > 0, 1, 0),
    neither   = ifelse(self_ref == 0 & other_ref == 0, 1, 0),
    only_self = ifelse(self_ref == 1 & other_ref == 0, 1, 0),
    only_other= ifelse(self_ref == 0 & other_ref == 1, 1, 0),
    both      = ifelse(self_ref == 1 & other_ref == 1, 1, 0)
  )

summarise_refs <- function(data) {
  data %>%
    summarise(
      `Self-Reference`  = mean(self_ref,  na.rm = TRUE),
      `Other-Reference` = mean(other_ref,  na.rm = TRUE),
      `Neither`         = mean(neither,    na.rm = TRUE),
      `Only Self`       = mean(only_self,  na.rm = TRUE),
      `Only Other`      = mean(only_other, na.rm = TRUE),
      `Both`            = mean(both,       na.rm = TRUE),
      n = n()
    )
}

# ---- 1) Campaign Period ----
tbl_campaign <- df %>%
  group_by(campaign) %>%
  summarise_refs() %>%
  mutate(Grouping = ifelse(campaign == 1, "Campaign", "Non-Campaign")) %>%
  select(Grouping, everything(), -campaign)

# ---- 2) Government vs Opposition ----
tbl_gov <- df %>%
  group_by(group) %>%
  summarise_refs() %>%
  rename(Grouping = group)

# ---- 3) Campaign × Government ----
tbl_interact <- df %>%
  group_by(group, campaign) %>%
  summarise_refs() %>%
  mutate(Grouping = paste(group, ifelse(campaign == 1, "Campaign", "Non-Campaign"), sep = " x ")) %>%
  select(Grouping, everything(), -group, -campaign)

# ---- Combine & pretty percentages ----
summary_table <- bind_rows(tbl_campaign, tbl_gov, tbl_interact)

summary_table_pct <- summary_table %>%
  mutate(across(`Self-Reference`:`Both`, ~ scales::percent(.x, accuracy = 0.1))) %>%
  relocate(n, .after = `Both`)

# ====== EXPORTS ======

# 1) CSV (raw proportions, not percentages)
write.csv(summary_table, "SummaryTable_raw.csv", row.names = FALSE)

# 2) Excel (percentages)
writexl::write_xlsx(summary_table_pct, path = "SummaryTable_percent.xlsx")

# 3) HTML (pretty, with gt)
gt_tbl <- summary_table_pct %>%
  gt(rowname_col = NULL) %>%
  tab_header(title = "Reference Summary Table",
             subtitle = "Campaign Period, Government vs. Opposition, and Campaign × Government") %>%
  cols_label(
    Grouping = "Grouping",
    `Self-Reference` = "Self-Reference",
    `Other-Reference`= "Other-Reference",
    `Only Self` = "Only Self",
    `Only Other`= "Only Other",
    `Both` = "Both",
    n = "N"
  )

gtsave(gt_tbl, "SummaryTable.html")     # HTML
# If webshot2 is installed, you can also save PNG:
gtsave(gt_tbl, "SummaryTable.png")    # PNG

# 4) Word (.docx) with flextable (percentages)
ft <- flextable::flextable(summary_table_pct)
ft <- autofit(ft)
flextable::save_as_docx(`Reference Summary Table` = ft, path = "SummaryTable.docx")

