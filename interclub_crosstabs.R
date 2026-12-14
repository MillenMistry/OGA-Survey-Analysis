# =============================================================================
#  OGA Women's Interclub Survey (2026) - Cross-tabulations
# -----------------------------------------------------------------------------
#  How do AGE GROUPS and EXPERIENCE (seasons of Interclub played) differ on
#  every closed-ended question?
#
#  Same building blocks as championship_survey_analysis.R (Sections 2-4 of
#  "GUIDE - How the survey script works.md"). New here:
#    * one tidy "long" table of every question x every group
#    * a significance test for EVERY question, collected in one table
# =============================================================================

library(readxl)
library(tidyverse)

survey_file <- "/Users/millen/Desktop/OGA Survey Analysis/hubspot-listing-lib-exports-wip-survey-responses-2026-11-30.xlsx"
output_dir  <- "/Users/millen/Desktop/OGA Survey Analysis/output_interclub"
dir.create(file.path(output_dir, "charts"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(output_dir, "tables"), recursive = TRUE, showWarnings = FALSE)

oga_teal  <- "#01605F"
oga_light <- "#8FC1BF"
oga_pale  <- "#C9E1E0"
oga_grey  <- "#BFBFBF"
oga_red   <- "#C0504D"


# ---- 1. LOAD + CLEAN ---------------------------------------------------------

raw <- read_excel(survey_file)

df <- raw %>%
  rename(
    age            = starts_with("Please state your age"),
    seasons        = starts_with("How many seasons"),
    satisfaction   = starts_with("OGA Women's Interclub"),
    recommend      = starts_with("How likely is it that you would recommend"),
    value          = starts_with("Overall, considering both"),
    return_likely  = starts_with("How likely are you to participate"),
    golf_genius    = starts_with("How would you rate your experience using Golf Genius"),
    reasons        = starts_with("What are the reasons"),
    gift_cards     = starts_with("Where would you like gift cards"),
    handicap_fair  = starts_with("Handicap allowances"),
    fourball       = starts_with("I enjoy the four-ball"),
    info_clear     = starts_with("I received clear"),
    staff_helpful  = starts_with("OGA staff and volunteers"),
    pace_ok        = starts_with("Pace of play was acceptable"),
    registration   = starts_with("Registration was easy"),
    results_posted = starts_with("Results, standings"),
    course_cond    = starts_with("The courses were in good"),
    well_organized = starts_with("The event was well organized")
  ) %>%
  mutate(
    respondent_id = row_number(),

    # Only 2 people were 40-54 and 14 were 55-64, so: Under 65 (16) vs 65+ (57)
    age_group = if_else(age == "65+ years", "65+", "Under 65"),
    age_group = factor(age_group, levels = c("Under 65", "65+")),

    seasons = str_replace(seasons, "This was my first Season", "First season"),
    seasons = factor(seasons, levels = c("First season", "2-3 Seasons", "4-6 Seasons", "6 + Seasons")),

    nps_group = case_when(recommend >= 9 ~ "Promoter",
                          recommend >= 7 ~ "Passive",
                          TRUE           ~ "Detractor"),
    gg_happy  = golf_genius == "Happy"
  )

likert_items <- tribble(
  ~item,            ~label,
  "fourball",       "Enjoy the four-ball match play format",
  "registration",   "Registration was easy",
  "results_posted", "Results posted promptly",
  "info_clear",     "Clear info before the event",
  "course_cond",    "Courses in good condition",
  "staff_helpful",  "Staff & volunteers helpful",
  "well_organized", "Event was well organized",
  "handicap_fair",  "Handicap allowances felt fair",
  "pace_ok",        "Pace of play was acceptable"
)
likert_levels <- c("Strongly Disagree", "Disagree", "Neutral", "Agree", "Strongly Agree")

df <- df %>%
  mutate(across(all_of(likert_items$item), ~ match(.x, likert_levels), .names = "{.col}_score"))

# Check group sizes before trusting any percentage
table(df$age_group)
table(df$seasons)
table(df$seasons, df$age_group)     # are the two groupings related?


# ---- 2. HEADLINE SCORES BY GROUP --------------------------------------------

segment_scores <- function(data, group_col) {
  data %>%
    group_by(group = {{ group_col }}) %>%
    summarise(n                = n(),
              nps              = round(100 * (mean(nps_group == "Promoter") - mean(nps_group == "Detractor"))),
              avg_satisfaction = mean(satisfaction),
              avg_value        = mean(value),
              avg_return       = mean(return_likely),
              pct_return_9_10  = mean(return_likely >= 9),
              pct_gg_happy     = mean(gg_happy),
              .groups = "drop")
}

headline <- bind_rows(
  segment_scores(df, seasons)   %>% mutate(split = "Seasons played"),
  segment_scores(df, age_group) %>% mutate(split = "Age"),
  segment_scores(mutate(df, all = "All players"), all) %>% mutate(split = "All")
) %>% relocate(split)
print(headline)
write_csv(headline, file.path(output_dir, "tables", "crosstab_headline_scores.csv"))


# ---- 3. % AGREE ON EVERY STATEMENT, BY GROUP --------------------------------

likert_long <- df %>%
  select(respondent_id, seasons, age_group, ends_with("_score")) %>%
  pivot_longer(ends_with("_score"), names_to = "item", values_to = "score") %>%
  mutate(item = str_remove(item, "_score")) %>%
  left_join(likert_items, by = "item") %>%
  filter(!is.na(score))                       # staff_helpful has 11 blanks

agree_by <- function(group_col) {
  likert_long %>%
    group_by(label, group = {{ group_col }}) %>%
    summarise(n = n(), pct_agree = mean(score >= 4), pct_disagree = mean(score <= 2),
              avg_score = mean(score), .groups = "drop")
}
agree_seasons <- agree_by(seasons)
agree_age     <- agree_by(age_group)
agree_all     <- likert_long %>% group_by(label) %>%
  summarise(pct_agree = mean(score >= 4), .groups = "drop") %>% arrange(desc(pct_agree))

write_csv(bind_rows(mutate(agree_seasons, split = "Seasons played"), mutate(agree_age, split = "Age")),
          file.path(output_dir, "tables", "crosstab_agreement_by_group.csv"))


# ---- 4. SIGNIFICANCE TESTS FOR EVERY QUESTION -------------------------------
# kruskal.test = compare a score (0-10 or 1-5) across groups.
# p < 0.05 -> difference probably real. With 73 people, most will not be.
# map_dfr() runs the same code for every question and stacks the results.

score_questions <- c(satisfaction = "Overall satisfaction (0-10)",
                     recommend = "Would recommend (0-10)",
                     value = "Value (0-10)",
                     return_likely = "Likely to return (0-10)",
                     setNames(likert_items$label, str_c(likert_items$item, "_score")))

sig_tests <- map_dfr(names(score_questions), function(q) {
  tibble(question  = score_questions[[q]],
         p_seasons = kruskal.test(df[[q]] ~ df$seasons)$p.value,
         p_age     = kruskal.test(df[[q]] ~ df$age_group)$p.value)
}) %>%
  bind_rows(tibble(question  = "Happy with Golf Genius",
                   p_seasons = fisher.test(table(df$seasons, df$gg_happy))$p.value,
                   p_age     = fisher.test(table(df$age_group, df$gg_happy))$p.value)) %>%
  mutate(across(starts_with("p_"), ~ round(.x, 3)),
         seasons_differ = p_seasons < 0.05,
         age_differ     = p_age < 0.05)
print(sig_tests, n = 20)
write_csv(sig_tests, file.path(output_dir, "tables", "crosstab_significance_tests.csv"))


# ---- 5. MULTI-SELECT QUESTIONS BY GROUP --------------------------------------

multi_select_pct <- function(data, col, group_col) {
  sizes <- data %>% count(group = {{ group_col }}, name = "group_n")
  data %>%
    select(respondent_id, group = {{ group_col }}, answer = {{ col }}) %>%
    separate_rows(answer, sep = ";\\s*") %>%
    mutate(answer = str_trim(answer)) %>%
    count(group, answer) %>%
    left_join(sizes, by = "group") %>%
    mutate(pct = n / group_n)
}
reasons_seasons <- multi_select_pct(df, reasons, seasons)
reasons_age     <- multi_select_pct(df, reasons, age_group)
gifts_age       <- multi_select_pct(df, gift_cards, age_group)
gifts_seasons   <- multi_select_pct(df, gift_cards, seasons)
# Is each reason picked by a different share of each group? fisher.test()
# works like chisq.test() but stays accurate with small counts.
reason_tests <- map_dfr(c("Enjoy a round of competitive golf", "To meet and play with new people",
                          "To play the golf course", "To compare my game to others"), function(r) {
  picked <- str_detect(df$reasons, fixed(r))
  tibble(question  = str_c("Reason: ", r),
         p_seasons = fisher.test(table(df$seasons, picked))$p.value,
         p_age     = fisher.test(table(df$age_group, picked))$p.value)
}) %>%
  mutate(across(starts_with("p_"), ~ round(.x, 3)),
         seasons_differ = p_seasons < 0.05, age_differ = p_age < 0.05)
print(reason_tests)
write_csv(bind_rows(read_csv(file.path(output_dir, "tables", "crosstab_significance_tests.csv"),
                             show_col_types = FALSE), reason_tests),
          file.path(output_dir, "tables", "crosstab_significance_tests.csv"))

write_csv(bind_rows(mutate(reasons_seasons, split = "Seasons played", question = "Reasons"),
                    mutate(reasons_age,     split = "Age",            question = "Reasons"),
                    mutate(gifts_seasons,   split = "Seasons played", question = "Gift cards"),
                    mutate(gifts_age,       split = "Age",            question = "Gift cards")) %>%
            mutate(group = as.character(group)),
          file.path(output_dir, "tables", "crosstab_multiselect_by_group.csv"))


# ---- 6. CHARTS ---------------------------------------------------------------

theme_oga <- theme_minimal(base_size = 15) +
  theme(panel.grid.minor    = element_blank(),
        panel.grid.major.y  = element_blank(),
        plot.title          = element_text(face = "bold", size = 18),
        plot.subtitle       = element_text(colour = "grey35", size = 13),
        plot.title.position = "plot",
        plot.caption        = element_text(colour = "grey45", size = 10),
        legend.position     = "top",
        strip.text          = element_text(face = "bold", size = 14),
        plot.background     = element_rect(fill = "white", colour = NA))

save_chart <- function(plot, name, width = 10, height = 5.4) {
  ggsave(file.path(output_dir, "charts", paste0(name, ".png")), plot, width = width, height = height, dpi = 200)
}
pct <- function(x) scales::percent(x, accuracy = 1)
n_label <- function(group, n) str_c(group, "\n(n=", n, ")")

# 6a. Headline scores (satisfaction, value, return) by group
p_head <- headline %>%
  filter(split != "All") %>%
  mutate(split = factor(split, levels = c("Seasons played", "Age")),
         group = fct_inorder(n_label(group, n))) %>%
  select(split, group, `Satisfaction` = avg_satisfaction, `Value` = avg_value, `Likely to return` = avg_return) %>%
  pivot_longer(-c(split, group), names_to = "metric", values_to = "score") %>%
  mutate(metric = factor(metric, levels = c("Satisfaction", "Value", "Likely to return"))) %>%
  ggplot(aes(x = group, y = score, fill = metric)) +
  geom_col(position = position_dodge(0.8), width = 0.75) +
  geom_text(aes(label = sprintf("%.1f", score)), position = position_dodge(0.8), vjust = -0.4, size = 3.5) +
  facet_grid(~ split, scales = "free_x", space = "free_x") +
  scale_fill_manual(values = c(oga_teal, oga_light, oga_pale), name = NULL) +
  scale_y_continuous(limits = c(0, 10.6), breaks = c(0, 5, 10)) +
  labs(title = "Headline scores by seasons played and age",
       subtitle = sprintf("Average 0-10 scores. Overall: satisfaction %.1f, value %.1f, return %.1f",
                          headline$avg_satisfaction[headline$split == "All"],
                          headline$avg_value[headline$split == "All"],
                          headline$avg_return[headline$split == "All"]),
       x = NULL, y = NULL) +
  theme_oga + theme(panel.grid.major.y = element_line(colour = "grey92"))
save_chart(p_head, "06_crosstab_headline_scores")

# 6b. NPS + Golf Genius by group
p_nps <- headline %>%
  filter(split != "All") %>%
  mutate(split = factor(split, levels = c("Seasons played", "Age")),
         group = fct_inorder(n_label(group, n))) %>%
  ggplot(aes(x = group, y = nps)) +
  geom_col(fill = oga_teal, width = 0.6) +
  geom_text(aes(label = sprintf("%+d", nps)), vjust = -0.5, size = 5, fontface = "bold") +
  geom_text(aes(y = 3, label = str_c(pct(pct_gg_happy), "\nhappy with\nGolf Genius")),
            colour = "white", size = 3.3, vjust = 0, lineheight = 0.9) +
  facet_grid(~ split, scales = "free_x", space = "free_x") +
  scale_y_continuous(limits = c(0, 100), breaks = c(0, 50, 100)) +
  labs(title = "Net Promoter Score by group",
       subtitle = sprintf("Overall NPS %+d. White text = %% happy with Golf Genius",
                          headline$nps[headline$split == "All"]),
       x = NULL, y = "NPS") +
  theme_oga + theme(panel.grid.major.y = element_line(colour = "grey92"))
save_chart(p_nps, "07_crosstab_nps_by_group")

# 6c. Heatmap: % agree for every statement, every group, side by side
heat_data <- bind_rows(
  agree_seasons %>% mutate(split = "Seasons played"),
  agree_age     %>% mutate(split = "Age")
) %>%
  left_join(count(df, seasons) %>% rename(group = seasons, gn = n) %>% mutate(group = as.character(group)) %>%
              bind_rows(count(df, age_group) %>% rename(group = age_group, gn = n) %>% mutate(group = as.character(group))),
            by = c("group")) %>%
  mutate(split = factor(split, levels = c("Seasons played", "Age")),
         col   = fct_inorder(n_label(group, gn)),
         label = factor(label, levels = rev(agree_all$label)))

p_heat <- ggplot(heat_data, aes(x = col, y = label, fill = pct_agree)) +
  geom_tile(colour = "white", linewidth = 1.5) +
  geom_text(aes(label = pct(pct_agree), colour = pct_agree > 0.75), size = 4.2, fontface = "bold") +
  facet_grid(~ split, scales = "free_x", space = "free_x") +
  scale_fill_gradient(low = "#F2E3DF", high = oga_teal, limits = c(0.3, 1), oob = scales::squish) +
  scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = "grey15"), guide = "none") +
  scale_x_discrete(position = "top") +
  labs(title = "% who agree with each statement, by group",
       subtitle = "Darker = more agreement. Rows sorted by overall agreement.",
       x = NULL, y = NULL) +
  theme_oga + theme(legend.position = "none", panel.grid = element_blank(),
                    axis.text.x = element_text(size = 11), axis.text.y = element_text(size = 12.5),
                    strip.placement = "outside")
save_chart(p_heat, "08_crosstab_agreement_heatmap", width = 11, height = 6)

# 6d. Pace of play & handicaps: full answer spread by seasons (the two weakest items)
spread <- likert_long %>%
  filter(item %in% c("pace_ok", "handicap_fair")) %>%
  mutate(view = case_when(score >= 4 ~ "Agree", score == 3 ~ "Neutral", TRUE ~ "Disagree"),
         view = factor(view, levels = c("Disagree", "Neutral", "Agree"))) %>%
  count(label, seasons, view) %>%
  group_by(label, seasons) %>% mutate(pct = n / sum(n)) %>% ungroup()

p_spread <- ggplot(spread, aes(x = pct, y = fct_rev(seasons), fill = view)) +
  geom_col(width = 0.65, position = position_stack(reverse = TRUE)) +
  geom_text(aes(label = if_else(pct >= 0.07, pct(pct), "")),
            position = position_stack(vjust = 0.5, reverse = TRUE),
            colour = "white", fontface = "bold", size = 3.8) +
  facet_wrap(~ label, ncol = 2) +
  scale_fill_manual(values = c(Disagree = oga_red, Neutral = oga_grey, Agree = oga_teal), name = NULL) +
  scale_x_continuous(labels = scales::percent, expand = expansion(mult = c(0, 0.04))) +
  labs(title = "The two weakest areas, by seasons played",
       x = NULL, y = NULL) +
  theme_oga + theme(panel.spacing = unit(2, "lines"))
save_chart(p_spread, "09_crosstab_pace_handicap_by_seasons")

# 6e. Reasons for playing, by seasons
p_reasons <- reasons_seasons %>%
  filter(answer != "Other") %>%
  mutate(answer = fct_reorder(answer, pct)) %>%
  ggplot(aes(x = pct, y = answer, fill = group)) +
  geom_col(position = position_dodge(0.85), width = 0.8) +
  geom_text(aes(label = pct(pct)), position = position_dodge(0.85), hjust = -0.15, size = 3.3) +
  scale_fill_manual(values = c("#D3E6E5", oga_light, "#3F8E8B", oga_teal), name = NULL) +
  scale_x_continuous(labels = scales::percent, limits = c(0, 1.05)) +
  labs(title = "Why they play, by seasons of Interclub",
       subtitle = "% of each group selecting the reason (multiple answers allowed)", x = NULL, y = NULL) +
  theme_oga + guides(fill = guide_legend(nrow = 1))
save_chart(p_reasons, "10_crosstab_reasons_by_seasons")

# 6f. Gift card preference by age
p_gifts <- gifts_age %>%
  mutate(answer = fct_reorder(answer, pct)) %>%
  ggplot(aes(x = pct, y = answer, fill = group)) +
  geom_col(position = position_dodge(0.8), width = 0.75) +
  geom_text(aes(label = pct(pct)), position = position_dodge(0.8), hjust = -0.15, size = 3.8) +
  scale_fill_manual(values = c(oga_light, oga_teal), name = NULL,
                    labels = function(x) str_c(x, " (n=", table(df$age_group)[x], ")")) +
  scale_x_continuous(labels = scales::percent, limits = c(0, 1)) +
  labs(title = "Where they'd like gift cards from, by age",
       subtitle = "% of each group (multiple answers allowed)", x = NULL, y = NULL) +
  theme_oga
save_chart(p_gifts, "11_crosstab_gift_cards_by_age", height = 4.2)

message("Done! Cross-tab charts and tables are in: ", output_dir)
