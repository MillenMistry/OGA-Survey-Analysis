# =============================================================================
#  OGA Tour Survey - Deeper Analysis
# -----------------------------------------------------------------------------
#  Same structure as championship_survey_analysis.R, so if you understand one
#  you understand the other. Sections:
#    0. Settings        1. Load data        2. Clean data
#    3. Key metrics     4. Cross-tabs       5. Drivers of satisfaction
#    6. Multi-select questions (reasons + new formats) and the winter series
#    7. Themes in the written comments
#    8. Charts          9. PowerPoint       10. Bonus: re-draw a deck chart
# =============================================================================


# ---- 0. SETTINGS -------------------------------------------------------------

# install.packages(c("readxl", "tidyverse", "officer", "ggrepel"))   # once only

library(readxl)
library(tidyverse)
library(officer)
library(ggrepel)

survey_file <- "/Users/millen/Desktop/OGA Survey Analysis/Survey Responses/OGA tour survey responses.xlsx"
deck_file   <- "/Users/millen/Desktop/OGA Survey Analysis/OGA Tour Survey Response.pptx"
output_dir  <- "output_tour"

dir.create(file.path(output_dir, "charts"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(output_dir, "tables"), recursive = TRUE, showWarnings = FALSE)

oga_teal  <- "#01605F"
oga_light <- "#8FC1BF"
oga_pale  <- "#C9E1E0"
oga_grey  <- "#BFBFBF"
oga_red   <- "#C0504D"


# ---- 1. LOAD DATA ------------------------------------------------------------

raw <- read_excel(survey_file)
dim(raw)      # 98 rows x 23 columns
names(raw)


# ---- 2. CLEAN DATA -----------------------------------------------------------

df <- raw %>%
  rename(
    age             = starts_with("Please state your age"),
    events_played   = starts_with("How many OGA championships"),   # the deck charts this one
    events_any      = starts_with("How many times have you participated"),
    reasons         = starts_with("What are the reasons"),
    recommend       = starts_with("How likely is it that you would recommend"),
    satisfaction    = starts_with("Overall, how satisfied"),
    value           = starts_with("Overall, considering both"),
    return_likely   = starts_with("How likely are you to participate"),
    registration    = starts_with("Registration was easy"),
    info_clear      = starts_with("I received clear"),
    course_cond     = starts_with("The courses were in good"),
    staff_helpful   = starts_with("OGA staff and volunteers"),
    results_posted  = starts_with("Results, standings"),
    points_matter   = starts_with("Earning points toward"),
    flighting_fair  = starts_with("Flighting by handicap"),
    skill_shots     = starts_with("The skill shot"),
    skins           = starts_with("The skins game"),
    formats         = starts_with("Which of these other formats"),
    winter          = starts_with("Would you sign up for Winter"),
    liked_best      = starts_with("What things did you like best"),
    improve         = starts_with("What is one thing we should change"),
    comments        = starts_with("Do you have any additional feedback")
  ) %>%
  select(-`Additional comments`, -events_any) %>%
  # NOTE: events_any ("How many times have you participated in any OGA events")
  # contradicts events_played - 22 people say "More than 5" on one and
  # "first time" on the other - so we drop it and use the one the deck uses.
  mutate(respondent_id = row_number(), .before = 1)

# Statements that rate the experience (used for agreement + driver charts)
likert_items <- tribble(
  ~item,            ~label,
  "registration",   "Registration was easy",
  "info_clear",     "Clear info before the event",
  "course_cond",    "Courses in good condition",
  "staff_helpful",  "Staff & volunteers helpful",
  "results_posted", "Results posted promptly",
  "flighting_fair", "Flighting gave a fair chance",
  "skill_shots",    "Skill shots added to the event",
  "skins",          "Skins game added to the event",
  "points_matter",  "Earning Tour points matters to me"
)

likert_levels <- c("Strongly Disagree", "Disagree", "Neutral", "Agree", "Strongly Agree")

df <- df %>%
  mutate(
    # "N/A (did not take part)" is not in likert_levels, so match() gives NA.
    # That is exactly what we want: it is treated as "no rating".
    across(all_of(likert_items$item), ~ match(.x, likert_levels), .names = "{.col}_score"),

    # Only 3 first-timers + 7 one-timers: combine them into one group of 10
    exp_group = case_when(
      events_played %in% c("This was my first time", "1 Time") ~ "1 event",
      events_played == "2 - 5 times"                           ~ "2-5 events",
      events_played == "More than 5 times"                     ~ "6+ events"
    ),
    exp_group = factor(exp_group, levels = c("1 event", "2-5 events", "6+ events")),

    # Only 5 people under 40, so they join the 40-54 group
    age_group = case_when(
      age %in% c("19 - 24 years", "25 - 39 years", "40 - 54 years") ~ "Under 55",
      age == "55 - 64 years"                                        ~ "55-64",
      age == "65+ years"                                            ~ "65+"
    ),
    age_group = factor(age_group, levels = c("Under 55", "55-64", "65+")),

    nps_group = case_when(recommend >= 9 ~ "Promoter",
                          recommend >= 7 ~ "Passive",
                          TRUE           ~ "Detractor"),
    nps_group = factor(nps_group, levels = c("Detractor", "Passive", "Promoter")),

    winter_yes = winter == "Yes"          # TRUE/FALSE, so mean() gives the % yes
  )

clean_text <- function(x) {
  x %>%
    str_replace_all("_x000D_|\r|\n", " ") %>%
    str_replace_all("‚Äô", "'") %>%     # garbled apostrophe
    str_replace_all("‚Äú|‚Äù", "\"") %>%  # garbled quotes
    str_replace_all("‚Ä¶", "...") %>%   # garbled ellipsis
    str_squish()
}
non_answer <- "^(n/?a|na|idk|no|nope|none|neutral|-|\\?+|not sure|no comment)\\.?$"

df <- df %>%
  mutate(across(c(liked_best, improve, comments), clean_text),
         across(c(liked_best, improve, comments),
                ~ if_else(str_detect(str_to_lower(.x), non_answer), NA_character_, .x)))


# ---- 3. KEY METRICS ---------------------------------------------------------

n_resp <- nrow(df)

kpis <- df %>%
  summarise(
    respondents      = n(),
    nps              = round(100 * (mean(nps_group == "Promoter") - mean(nps_group == "Detractor"))),
    pct_promoters    = mean(nps_group == "Promoter"),
    pct_detractors   = mean(nps_group == "Detractor"),
    avg_satisfaction = mean(satisfaction),
    pct_sat_9_10     = mean(satisfaction >= 9),
    avg_value        = mean(value),
    pct_value_9_10   = mean(value >= 9),
    pct_return_9_10  = mean(return_likely >= 9),
    pct_winter_yes   = mean(winter_yes)
  )
print(kpis)

likert_long <- df %>%
  select(respondent_id, exp_group, age_group, satisfaction, ends_with("_score")) %>%
  pivot_longer(ends_with("_score"), names_to = "item", values_to = "score") %>%
  mutate(item = str_remove(item, "_score")) %>%
  left_join(likert_items, by = "item")

likert_summary <- likert_long %>%
  filter(!is.na(score)) %>%
  group_by(item, label) %>%
  summarise(n            = n(),
            pct_agree    = mean(score >= 4),
            pct_neutral  = mean(score == 3),
            pct_disagree = mean(score <= 2),
            avg_score    = mean(score),
            .groups = "drop") %>%
  arrange(desc(pct_agree))
print(likert_summary)
write_csv(likert_summary, file.path(output_dir, "tables", "agreement_summary.csv"))


# ---- 4. CROSS-TABULATIONS ---------------------------------------------------

segment_scores <- function(data, group_col) {
  data %>%
    group_by({{ group_col }}) %>%
    summarise(n                = n(),
              nps              = round(100 * (mean(nps_group == "Promoter") -
                                              mean(nps_group == "Detractor"))),
              avg_satisfaction = round(mean(satisfaction), 2),
              avg_value        = round(mean(value), 2),
              pct_return_9_10  = round(mean(return_likely >= 9), 2),
              pct_winter_yes   = round(mean(winter_yes), 2),
              .groups = "drop")
}

by_experience <- segment_scores(df, exp_group)
by_age        <- segment_scores(df, age_group)
print(by_experience)
print(by_age)
write_csv(by_experience, file.path(output_dir, "tables", "scores_by_experience.csv"))
write_csv(by_age,        file.path(output_dir, "tables", "scores_by_age.csv"))

agree_by_experience <- likert_long %>%
  filter(!is.na(score)) %>%
  group_by(label, exp_group) %>%
  summarise(pct_agree = mean(score >= 4), n = n(), .groups = "drop")
agree_by_age <- likert_long %>%
  filter(!is.na(score)) %>%
  group_by(label, age_group) %>%
  summarise(pct_agree = mean(score >= 4), n = n(), .groups = "drop")
write_csv(agree_by_experience, file.path(output_dir, "tables", "agree_by_experience.csv"))
write_csv(agree_by_age,        file.path(output_dir, "tables", "agree_by_age.csv"))

# Does caring about Tour points go with playing more events?
print(table(df$exp_group, df$points_matter))

# Significance checks (hints, not proof, with ~100 people)
kruskal.test(satisfaction ~ exp_group, data = df)
kruskal.test(satisfaction ~ age_group, data = df)
kruskal.test(points_matter_score ~ exp_group, data = df)
chisq.test(table(df$age_group, df$winter))   # may warn: small counts


# ---- 5. KEY DRIVERS ---------------------------------------------------------

# "Earning points matters to me" is an attitude, not a rating of the event,
# so it is left out of the driver analysis.
drivers <- likert_long %>%
  filter(!is.na(score), item != "points_matter") %>%
  group_by(item, label) %>%
  summarise(link_to_satisfaction = cor(score, satisfaction, method = "spearman"),
            .groups = "drop") %>%
  left_join(select(likert_summary, item, pct_agree), by = "item") %>%
  arrange(desc(link_to_satisfaction))
print(drivers)
write_csv(drivers, file.path(output_dir, "tables", "satisfaction_drivers.csv"))


# ---- 6. MULTI-SELECT QUESTIONS + WINTER SERIES ------------------------------

# A reusable helper: split a "check all that apply" column and get % of people
multi_select_pct <- function(data, col, group_col) {
  group_sizes <- data %>% count({{ group_col }}, name = "group_n")
  data %>%
    select(respondent_id, {{ group_col }}, answer = {{ col }}) %>%
    separate_rows(answer, sep = ";\\s*") %>%
    mutate(answer = str_trim(answer)) %>%
    count({{ group_col }}, answer) %>%
    left_join(group_sizes) %>%
    mutate(pct = n / group_n)
}

reasons_by_experience <- multi_select_pct(df, reasons, exp_group)
formats_by_age        <- multi_select_pct(df, formats, age_group)
formats_overall       <- multi_select_pct(mutate(df, all = "All"), formats, all)
print(formats_overall)
write_csv(reasons_by_experience, file.path(output_dir, "tables", "reasons_by_experience.csv"))
write_csv(formats_by_age,        file.path(output_dir, "tables", "formats_by_age.csv"))

# How many people would play at least one new format?
pct_open_to_new_format <- mean(str_detect(df$formats, "Scramble|Shamble|Foursome"))
print(pct_open_to_new_format)

# Winter series interest by group
winter_by_group <- bind_rows(
  df %>% group_by(group = exp_group) %>% summarise(pct_yes = mean(winter_yes), n = n()) %>%
    mutate(split = "By events played"),
  df %>% group_by(group = age_group) %>% summarise(pct_yes = mean(winter_yes), n = n()) %>%
    mutate(split = "By age")
)
print(winter_by_group)
write_csv(winter_by_group, file.path(output_dir, "tables", "winter_interest.csv"))


# ---- 7. THEMATIC ANALYSIS OF WRITTEN COMMENTS -------------------------------

liked_codebook <- tribble(
  ~theme,                                 ~pattern,
  "Variety of & access to courses",       "course|coure|venue|country club|private|location|layout",
  "Competition",                          "compet|compaction|tournament golf|tournament play|stroke play|test golf|serious rules|cumulative points|tour championship",
  "Friends, family & meeting people",     "friend|family|people|comradery|camaraderie|competitors|golfers|socialize|gather",
  "Relaxed, fun atmosphere",              "relaxed|fun|atmosphere|friendly|without the strict",
  "Well organized & easy",                "organi[sz]|smoothly|well run|efficient|easy to join|informing",
  "Pace & field size",                    "pace of play was great|smaller field|field sizes|reasonable amount of time",
  "Price / value",                        "price|cost"
)

suggest_codebook <- tribble(
  ~theme,                                 ~pattern,
  "Praise / no change needed",            "keep (up|doing)|great job|good job|^nothing|can'?t think|nothing (specific|comes)|not much that|no complaints|happy customer|love (it|the|seeing)|thank|awesome|appreciated|doing fine|well organized|great all year|5 star|enjoying",
  "Payouts & how winnings are paid",      "payout|pay ?out|pay more|winning|prize|gift card|credit|visa|redeem|collect|pro shop|coin",
  "Pace of play",                         "pace|speed up|slow|4\\.5 hours",
  "More / better courses & locations",    "better courses|more courses|adding courses|add .*courses|private|country club|exclusive|high end|portland|eastern oregon|bandon|more local|wine valley",
  "Schedule & number of events",          "weekend|more events|more tournaments|more individual|in the fall|mid-summer|longer season|holiday|september|winter series|fewer events|dates and locations|be sure of schedule|tee times? early",
  "Shotgun starts & socializing",         "shotgun|social",
  "Getting into events (field size)",     "field size|bigger fields|fill up|wait ?list|more spots|more people|guarantee|couldn'?t register",
  "Entry fees & pricing",                 "entry fee|pricing|costs? down|early bird|over ?priced|amount of money we pay",
  "Handicaps, flights, tees & skins",     "handicap|sandbag|super senior|forward tees|tee boxes|skins (need|between)|separate +skins|mix up players",
  "Scoring & results",                    "electronic scor|post all the scores|inaccurate scores|past winners scores|posted a partner",
  "Course setup & conditions",            "condition|dried out|set ?up very|ground under repair|shuttle|bunkers|course is closed",
  "Communication, promotion & recognition", "advertis|promot|no idea if my feedback|did not receive a response|nobody has call|pictures|recognition|informed",
  "On-site presence & player conduct",    "\\btent\\b|unofficial|tournament management|code of conduct|manners|staff out on the course",
  "New formats & ideas",                  "scramble|shamble|fed ?ex|playoff|walk the courses|walkers|background music|paired together|two separate|tournament of champions"
)

code_comments <- function(data, text_col, codebook) {
  data %>%
    select(respondent_id, exp_group, age_group, nps_group, text = {{ text_col }}) %>%
    filter(!is.na(text)) %>%
    crossing(codebook) %>%
    filter(str_detect(str_to_lower(text), pattern)) %>%
    select(-pattern)
}

theme_counts <- function(coded, n_answered) {
  coded %>%
    distinct(respondent_id, theme) %>%
    count(theme, name = "people") %>%
    mutate(pct_of_commenters = people / n_answered) %>%
    arrange(desc(people))
}

liked_coded <- code_comments(df, liked_best, liked_codebook)

suggest_text <- df %>%
  mutate(suggestion = str_c(coalesce(improve, ""), " ", coalesce(comments, "")) %>% str_squish(),
         suggestion = na_if(suggestion, ""))
suggest_coded <- code_comments(suggest_text, suggestion, suggest_codebook)

n_liked   <- sum(!is.na(df$liked_best))
n_suggest <- sum(!is.na(suggest_text$suggestion))

liked_themes   <- theme_counts(liked_coded,   n_liked)
suggest_themes <- theme_counts(suggest_coded, n_suggest)
print(liked_themes)
print(suggest_themes)

# Check what the codebook missed, then add keywords and re-run
print(df %>% filter(!is.na(liked_best), !respondent_id %in% liked_coded$respondent_id) %>% pull(liked_best))
print(suggest_text %>% filter(!is.na(suggestion), !respondent_id %in% suggest_coded$respondent_id) %>% pull(suggestion))

write_csv(liked_themes,   file.path(output_dir, "tables", "themes_liked_best.csv"))
write_csv(suggest_themes, file.path(output_dir, "tables", "themes_suggestions.csv"))
write_csv(liked_coded,    file.path(output_dir, "tables", "quotes_liked_best_by_theme.csv"))
write_csv(suggest_coded,  file.path(output_dir, "tables", "quotes_suggestions_by_theme.csv"))


# ---- 8. CHARTS ---------------------------------------------------------------

theme_oga <- theme_minimal(base_size = 15) +
  theme(panel.grid.minor   = element_blank(),
        panel.grid.major.y = element_blank(),
        plot.title         = element_text(face = "bold", size = 18),
        plot.subtitle      = element_text(colour = "grey35"),
        plot.caption       = element_text(colour = "grey45", size = 10),
        legend.position    = "top",
        plot.background    = element_rect(fill = "white", colour = NA))

save_chart <- function(plot, name, width = 10, height = 5.4) {
  ggsave(file.path(output_dir, "charts", paste0(name, ".png")),
         plot, width = width, height = height, dpi = 200)
}
pct <- function(x) scales::percent(x, accuracy = 1)

# 8a. KPI scorecard
kpi_tiles <- tibble(
  metric = c("Net Promoter Score", "Avg. satisfaction", "Avg. value rating", "Winter series interest"),
  value  = c(sprintf("%+d", kpis$nps),
             sprintf("%.1f / 10", kpis$avg_satisfaction),
             sprintf("%.1f / 10", kpis$avg_value),
             pct(kpis$pct_winter_yes)),
  note   = c(sprintf("%s promoters, %s detractors", pct(kpis$pct_promoters), pct(kpis$pct_detractors)),
             sprintf("%s rated it 9 or 10", pct(kpis$pct_sat_9_10)),
             sprintf("%s rated it 9 or 10", pct(kpis$pct_value_9_10)),
             sprintf("%s very likely to return", pct(kpis$pct_return_9_10))),
  x = 1:4
)
p_kpi <- ggplot(kpi_tiles, aes(x = x, y = 1)) +
  geom_tile(fill = oga_teal, width = 0.94, height = 0.9) +
  geom_text(aes(label = value),  colour = "white", size = 13, fontface = "bold", nudge_y = 0.1) +
  geom_text(aes(label = metric), colour = "white", size = 4.8, nudge_y = 0.3) +
  geom_text(aes(label = note),   colour = "#DDEDEC", size = 3.8, nudge_y = -0.22) +
  labs(caption = sprintf("Based on %d survey responses. NPS = %% promoters (9-10) minus %% detractors (0-6).", n_resp)) +
  theme_void(base_size = 14) +
  theme(plot.background = element_rect(fill = "white", colour = NA),
        plot.caption = element_text(colour = "grey45", size = 10, hjust = 0.5))
save_chart(p_kpi, "01_kpi_scorecard", height = 3)

# 8b. Agreement with every statement
agree_stack <- likert_summary %>%
  select(label, Disagree = pct_disagree, Neutral = pct_neutral, Agree = pct_agree) %>%
  pivot_longer(-label, names_to = "response", values_to = "pct") %>%
  mutate(response = factor(response, levels = c("Disagree", "Neutral", "Agree")),
         label    = factor(label, levels = rev(likert_summary$label)))

p_agree <- ggplot(agree_stack, aes(x = pct, y = label, fill = response)) +
  geom_col(width = 0.7, position = position_stack(reverse = TRUE)) +
  geom_text(data = filter(agree_stack, response == "Agree"),
            aes(x = 0.98, label = pct(pct)),
            hjust = 1, colour = "white", fontface = "bold", size = 4.5) +
  scale_fill_manual(values = c(Disagree = oga_red, Neutral = oga_grey, Agree = oga_teal), name = NULL) +
  scale_x_continuous(labels = scales::percent, expand = expansion(mult = c(0, 0.03))) +
  labs(title = "Core operations score ~90%; side games and points pull less",
       subtitle = "Many players are neutral on skill shots and on earning Tour points",
       x = NULL, y = NULL,
       caption = "Agree = Agree + Strongly Agree. 'N/A - did not take part' and blanks excluded.") +
  theme_oga
save_chart(p_agree, "02_agreement_all_statements")

# 8c. Drivers
p_drivers <- ggplot(drivers, aes(x = pct_agree, y = link_to_satisfaction)) +
  geom_vline(xintercept = mean(drivers$pct_agree), linetype = "dashed", colour = "grey60") +
  geom_hline(yintercept = mean(drivers$link_to_satisfaction), linetype = "dashed", colour = "grey60") +
  geom_point(size = 5, colour = oga_teal) +
  geom_text_repel(aes(label = label), size = 4, point.padding = 0.6, box.padding = 0.6,
                  min.segment.length = 0.3, seed = 1) +
  annotate("text", x = min(drivers$pct_agree), y = max(drivers$link_to_satisfaction) + 0.06,
           label = "PRIORITY: matters a lot, scores lower", hjust = 0, colour = oga_red,
           fontface = "bold", size = 4) +
  annotate("text", x = max(drivers$pct_agree), y = max(drivers$link_to_satisfaction) + 0.06,
           label = "STRENGTH: matters a lot, scores high", hjust = 1, colour = oga_teal,
           fontface = "bold", size = 4) +
  scale_x_continuous(labels = scales::percent, expand = expansion(mult = 0.12)) +
  scale_y_continuous(expand = expansion(mult = 0.15)) +
  labs(title = "What drives overall satisfaction with the Tour?",
       x = "Performance: % who agree", y = "Importance: link to overall satisfaction",
       caption = "Importance = Spearman correlation between each statement and the 0-10 satisfaction score.") +
  theme_oga + theme(panel.grid.major.y = element_line(colour = "grey92"))
save_chart(p_drivers, "03_satisfaction_drivers")

# 8d. Scores by experience and age side by side
seg_long <- bind_rows(
  by_experience %>% mutate(split = "By events played", group = as.character(exp_group)),
  by_age        %>% mutate(split = "By age",           group = as.character(age_group))
) %>%
  mutate(group = str_c(group, "\n(n=", n, ")"),
         group = fct_inorder(group),
         split = factor(split, levels = c("By events played", "By age")))

p_seg <- ggplot(seg_long, aes(x = group, y = nps)) +
  geom_col(fill = oga_teal, width = 0.6) +
  geom_text(aes(label = sprintf("%+d", nps)), vjust = -0.5, size = 5, fontface = "bold") +
  geom_text(aes(y = 4, label = sprintf("sat. %.1f", avg_satisfaction)),
            colour = "white", size = 3.8, vjust = 0) +
  facet_wrap(~ split, scales = "free_x") +
  scale_y_continuous(limits = c(0, 100), breaks = c(0, 50, 100)) +
  labs(title = "Net Promoter Score by group",
       subtitle = "Bar = NPS; white text = average satisfaction (0-10)",
       x = NULL, y = "NPS") +
  theme_oga + theme(panel.grid.major.y = element_line(colour = "grey92"),
                    strip.text = element_text(face = "bold", size = 14))
save_chart(p_seg, "04_nps_by_group")

# 8e. Heatmaps
heat_levels <- likert_summary$label
make_heatmap <- function(data, group_col, title, group_sizes) {
  data %>%
    mutate(label = factor(label, levels = rev(heat_levels))) %>%
    ggplot(aes(x = {{ group_col }}, y = label, fill = pct_agree)) +
    geom_tile(colour = "white", linewidth = 1.5) +
    geom_text(aes(label = pct(pct_agree), colour = pct_agree > 0.8), size = 4.6, fontface = "bold") +
    scale_fill_gradient(low = "#F2E3DF", high = oga_teal, limits = c(0.3, 1), oob = scales::squish) +
    scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = "grey15"), guide = "none") +
    scale_x_discrete(position = "top",
                     labels = function(x) str_c(x, " (n=", group_sizes[x], ")")) +
    labs(title = title, x = NULL, y = NULL) +
    theme_oga + theme(legend.position = "none", panel.grid = element_blank())
}
# make_heatmap() is the same idea as segment_scores(): write once, use twice.
save_chart(make_heatmap(agree_by_experience, exp_group, "% who agree, by events played this year",
                        table(df$exp_group)),
           "05_agreement_heatmap_by_experience")
save_chart(make_heatmap(agree_by_age, age_group, "% who agree, by age group",
                        table(df$age_group)),
           "06_agreement_heatmap_by_age")

# 8f. New formats by age
p_formats <- formats_by_age %>%
  mutate(answer = str_replace(answer, "None, I prefer the current four-ball format", "None - keep four-ball"),
         answer = fct_reorder(answer, pct)) %>%
  ggplot(aes(x = pct, y = answer, fill = age_group)) +
  geom_col(position = position_dodge(0.8), width = 0.75) +
  geom_text(aes(label = pct(pct)), position = position_dodge(0.8), hjust = -0.15, size = 3.6) +
  scale_fill_manual(values = c(oga_pale, oga_light, oga_teal), name = NULL) +
  scale_x_continuous(labels = scales::percent, limits = c(0, 0.8)) +
  labs(title = "Which new Partner Series formats would they play?",
       subtitle = sprintf("%s of all respondents would try at least one new format (multiple answers allowed)",
                          pct(pct_open_to_new_format)),
       x = NULL, y = NULL) +
  theme_oga
save_chart(p_formats, "07_formats_by_age")

# 8g. Winter series interest by group
p_winter <- winter_by_group %>%
  mutate(group = str_c(group, "\n(n=", n, ")"),
         group = fct_inorder(group),
         split = factor(split, levels = c("By events played", "By age"))) %>%
  ggplot(aes(x = group, y = pct_yes)) +
  geom_col(fill = oga_teal, width = 0.6) +
  geom_text(aes(label = pct(pct_yes)), vjust = -0.5, size = 5, fontface = "bold") +
  facet_wrap(~ split, scales = "free_x") +
  scale_y_continuous(labels = scales::percent, limits = c(0, 1.05)) +
  labs(title = "Who would sign up for a Winter Tour series (Feb-Mar)?",
       subtitle = sprintf("Overall: %s said yes", pct(kpis$pct_winter_yes)),
       x = NULL, y = NULL) +
  theme_oga + theme(panel.grid.major.y = element_line(colour = "grey92"),
                    strip.text = element_text(face = "bold", size = 14))
save_chart(p_winter, "08_winter_interest")

# 8h. Points importance by experience (100% stacked)
p_points <- df %>%
  filter(!is.na(points_matter_score)) %>%
  mutate(view = case_when(points_matter_score >= 4 ~ "Agree",
                          points_matter_score == 3 ~ "Neutral",
                          TRUE                     ~ "Disagree"),
         view = factor(view, levels = c("Disagree", "Neutral", "Agree"))) %>%
  count(exp_group, view) %>%
  group_by(exp_group) %>% mutate(pct = n / sum(n)) %>% ungroup() %>%
  ggplot(aes(x = pct, y = fct_rev(exp_group), fill = view)) +
  geom_col(width = 0.6, position = position_stack(reverse = TRUE)) +
  geom_text(aes(label = pct(pct)), position = position_stack(vjust = 0.5, reverse = TRUE),
            colour = "white", fontface = "bold", size = 4.5) +
  scale_fill_manual(values = c(Disagree = oga_red, Neutral = oga_grey, Agree = oga_teal), name = NULL) +
  scale_x_continuous(labels = scales::percent, expand = expansion(mult = c(0, 0.03))) +
  labs(title = "\"Earning Tour Championship points is important to me\"",
       subtitle = "by number of events played this year", x = NULL, y = NULL) +
  theme_oga
save_chart(p_points, "09_points_importance_by_experience", height = 4)

# 8i/8j. Themes
p_liked <- liked_themes %>%
  mutate(theme = fct_reorder(theme, people)) %>%
  ggplot(aes(x = people, y = theme)) +
  geom_col(fill = oga_teal, width = 0.7) +
  geom_text(aes(label = str_c(people, "  (", pct(pct_of_commenters), ")")), hjust = -0.1, size = 4.5) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.25))) +
  labs(title = "What players liked best about the Tour",
       subtitle = sprintf("Themes coded from %d written answers (one answer can touch several themes)", n_liked),
       x = "Number of respondents", y = NULL) +
  theme_oga
save_chart(p_liked, "10_themes_liked_best")

p_suggest <- suggest_themes %>%
  mutate(theme = fct_reorder(theme, people),
         is_praise = theme == "Praise / no change needed") %>%
  ggplot(aes(x = people, y = theme, fill = is_praise)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = people), hjust = -0.3, size = 4.2) +
  scale_fill_manual(values = c(`TRUE` = oga_grey, `FALSE` = oga_teal), guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(title = "Where players see room to improve",
       subtitle = sprintf("'One thing to change' + additional feedback, %d people wrote something", n_suggest),
       x = "Number of respondents", y = NULL) +
  theme_oga + theme(axis.text.y = element_text(size = 12))
save_chart(p_suggest, "11_themes_suggestions")


# ---- 9. ADD SLIDES TO A COPY OF THE POWERPOINT ------------------------------

deck <- read_pptx(deck_file)

add_chart_slide <- function(deck, title, chart_name, takeaway, img_h = 4.86) {
  # img_h must match the chart's shape: 4.86 for 10 x 5.4 charts, 2.7 for the
  # 10 x 3 scorecard, 3.6 for the 10 x 4 points chart. Otherwise it gets squashed.
  title_style <- fp_text(font.size = 26, bold = TRUE, color = oga_teal, font.family = "Calibri")
  body_style  <- fp_text(font.size = 15, color = "#333333", font.family = "Calibri")
  img_path    <- file.path(output_dir, "charts", paste0(chart_name, ".png"))
  img_w       <- 9.0   # charts are saved 10 in wide, so height = 0.9 x saved height
  deck %>%
    add_slide(layout = "Blank", master = "Office Theme") %>%
    ph_with(fpar(ftext(title, title_style)),
            location = ph_location(left = 0.4, top = 0.3, width = 9.2, height = 0.7)) %>%
    ph_with(external_img(img_path, width = img_w, height = img_h),
            location = ph_location(left = (10 - img_w) / 2, top = 1.1, width = img_w, height = img_h)) %>%
    ph_with(fpar(ftext(takeaway, body_style)),
            location = ph_location(left = 0.4, top = 1.25 + img_h, width = 9.2, height = 1.0))
}

# Pull out the numbers the takeaway sentences need
get_agree <- function(code) likert_summary$pct_agree[likert_summary$item == code]
get_neutral <- function(code) likert_summary$pct_neutral[likert_summary$item == code]
one_timers <- filter(by_experience, exp_group == "1 event")
regulars   <- filter(by_experience, exp_group == "6+ events")
pts_by_exp <- agree_by_experience %>% filter(label == "Earning Tour points matters to me")
top_ask    <- suggest_themes %>% filter(theme != "Praise / no change needed") %>% slice_head(n = 3)

deck <- deck %>%
  add_chart_slide("OGA Tour Survey: Headline Metrics", "01_kpi_scorecard",
                  sprintf("NPS of %+d is good (the Championships scored +79), with %s detractors to win back. %s would sign up for a winter series.",
                          kpis$nps, pct(kpis$pct_detractors), pct(kpis$pct_winter_yes)),
                  img_h = 2.7) %>%
  add_chart_slide("How Players Rated Each Part of the Tour", "02_agreement_all_statements",
                  sprintf("Registration, results and info all score 90%%+. Skill shots (%s neutral) and Tour points (%s agree) have less pull.",
                          pct(get_neutral("skill_shots")), pct(get_agree("points_matter")))) %>%
  add_chart_slide("What Drives Overall Satisfaction", "03_satisfaction_drivers",
                  sprintf("'%s' and '%s' have the strongest links to satisfaction. The skins game has almost no link, so it is a nice extra, not a driver.",
                          drivers$label[1], drivers$label[2])) %>%
  add_chart_slide("Who Is Most Enthusiastic?", "04_nps_by_group",
                  sprintf("The middle group (2-5 events) is least enthusiastic at NPS %+d; 6+ event regulars are highest at %+d. Age makes little difference.",
                          filter(by_experience, exp_group == "2-5 events")$nps, regulars$nps)) %>%
  add_chart_slide("Agreement by Events Played", "05_agreement_heatmap_by_experience",
                  sprintf("The 2-5 event group gives the lowest marks for pre-event info (%s) and registration (%s). Regulars rate skins and points highest.",
                          pct(filter(agree_by_experience, exp_group == "2-5 events", label == "Clear info before the event")$pct_agree),
                          pct(filter(agree_by_experience, exp_group == "2-5 events", label == "Registration was easy")$pct_agree))) %>%
  add_chart_slide("Agreement by Age Group", "06_agreement_heatmap_by_age",
                  "Under-55 combines the 19-24, 25-39 and 40-54 groups (only 5 people were under 40).") %>%
  add_chart_slide("Do Tour Points Matter?", "09_points_importance_by_experience",
                  sprintf("Points matter far more to regulars: %s of 6+ event players agree vs. %s of 1-event players (a statistically clear difference).",
                          pct(pts_by_exp$pct_agree[pts_by_exp$exp_group == "6+ events"]),
                          pct(pts_by_exp$pct_agree[pts_by_exp$exp_group == "1 event"])),
                  img_h = 3.6) %>%
  add_chart_slide("Appetite for New Formats", "07_formats_by_age",
                  sprintf("Four-ball stays the favorite, but %s would try at least one new format, so a trial event or two is low-risk.",
                          pct(pct_open_to_new_format))) %>%
  add_chart_slide("Winter Series Interest", "08_winter_interest",
                  sprintf("Interest is strongest among younger players (%s of under-55s) and lowest among 65+ (%s), a statistically clear gap.",
                          pct(filter(winter_by_group, group == "Under 55")$pct_yes),
                          pct(filter(winter_by_group, group == "65+")$pct_yes))) %>%
  add_chart_slide("What Players Liked Best", "10_themes_liked_best",
                  sprintf("The Tour's calling card is the courses: %s of written answers mention variety of or access to courses, ahead of competition (%s).",
                          pct(liked_themes$pct_of_commenters[liked_themes$theme == "Variety of & access to courses"]),
                          pct(liked_themes$pct_of_commenters[liked_themes$theme == "Competition"]))) %>%
  add_chart_slide("Where Players See Room to Improve", "11_themes_suggestions",
                  sprintf("Top asks: %s (%d), %s (%d) and %s (%d).",
                          str_to_lower(top_ask$theme[1]), top_ask$people[1],
                          str_to_lower(top_ask$theme[2]), top_ask$people[2],
                          str_to_lower(top_ask$theme[3]), top_ask$people[3]))

out_deck <- file.path(output_dir, "OGA Tour Survey Response - with analysis.pptx")
print(deck, target = out_deck)


# ---- 10. BONUS: re-draw a deck chart with labels ABOVE every bar -----------

# In the original deck the "Strongly Agree" count on the registration chart
# sits INSIDE the bar. This function re-draws any count chart in the deck's
# style with all labels on top. Use it for any question: pass the column.
redraw_count_chart <- function(data, col, levels, title, x_title, file_name, y_max = 50) {
  counts <- data %>%
    count(answer = {{ col }}) %>%
    filter(!is.na(answer)) %>%
    mutate(answer = factor(answer, levels = levels))
  p <- ggplot(counts, aes(x = answer, y = n)) +
    geom_col(fill = "#006061", width = 0.5) +
    geom_text(aes(label = n), vjust = -0.9, size = 3.6, fontface = "bold", colour = "#333333") +
    scale_y_continuous(limits = c(0, y_max), breaks = seq(0, y_max, 10), expand = c(0, 0)) +
    labs(title = title, subtitle = "(Count) Survey responses", x = x_title, y = NULL) +
    theme_minimal(base_size = 12) +
    theme(plot.title = element_text(colour = "#333333", size = 15, margin = margin(b = 14)),
          plot.subtitle = element_text(colour = "#333333", face = "bold", size = 10.5, margin = margin(b = 8)),
          plot.title.position = "plot",
          axis.title.x = element_text(colour = "#333333", size = 10.5, margin = margin(t = 8)),
          axis.text = element_text(colour = "#333333", size = 10),
          axis.line.x = element_line(colour = "#333333", linewidth = 0.4),
          panel.grid.major.x = element_blank(), panel.grid.minor = element_blank(),
          panel.grid.major.y = element_line(colour = "#D9D9D9", linewidth = 0.4),
          plot.background = element_rect(fill = "white", colour = NA),
          plot.margin = margin(8, 12, 8, 8)) +
    coord_cartesian(clip = "off")
  ggsave(file.path(output_dir, "charts", paste0(file_name, ".png")), p,
         width = 1136 / 100, height = 477 / 100, dpi = 200)
}

redraw_count_chart(raw, `Registration was easy to complete.`, likert_levels,
                   title = "On average, registration was easy to complete.",
                   x_title = "Registration was easy to complete.",
                   file_name = "registration_labels_on_top")

message("Done! Everything is in: ", normalizePath(output_dir))
