# =============================================================================
#  OGA Championship Survey - Deeper Analysis
# -----------------------------------------------------------------------------
#  What this script does (in order):
#    0. Settings      - where the files live, colours, packages
#    1. Load data     - read the Excel file
#    2. Clean data    - give columns short names, turn words into numbers
#    3. Key metrics   - NPS, averages, % agree  (the "headline numbers")
#    4. Cross-tabs    - compare groups (first-timers vs regulars, by age)
#    5. Drivers       - which experience items move overall satisfaction most
#    6. Motivations   - split the "check all that apply" question
#    7. Themes        - code the written comments into themes
#    8. Charts        - save PNG charts to the output folder
#    9. PowerPoint    - add the new charts as slides to a COPY of the deck
#
#  How to run it:  open in RStudio / VS Code, set the two paths in section 0,
#  then run the whole file (RStudio: Ctrl/Cmd + Shift + Enter).
# =============================================================================


# ---- 0. SETTINGS -------------------------------------------------------------

# Install packages ONE time only. After that, leave these lines commented out.
# install.packages(c("readxl", "tidyverse", "officer", "ggrepel"))

library(readxl)     # reads .xlsx files
library(tidyverse)  # dplyr (data wrangling), ggplot2 (charts), stringr (text), tidyr
library(officer)    # edits PowerPoint files
library(ggrepel)    # chart labels that push away from each other (no overlaps)

# >>> Change these paths if your files move <<<
survey_file <- "/Users/millen/Desktop/OGA Survey Analysis/Survey Responses/Championship Survey Response.xlsx"
deck_file   <- "/Users/millen/Desktop/OGA Survey Analysis/Championship Survey Response.pptx"
output_dir  <- "output"   # created next to wherever you run the script

dir.create(file.path(output_dir, "charts"), recursive = TRUE, showWarnings = FALSE)
dir.create(file.path(output_dir, "tables"), recursive = TRUE, showWarnings = FALSE)

# Colours chosen to match the teal used in the existing deck
oga_teal  <- "#01605F"
oga_light <- "#8FC1BF"
oga_grey  <- "#BFBFBF"
oga_red   <- "#C0504D"


# ---- 1. LOAD DATA ------------------------------------------------------------

raw <- read_excel(survey_file)

# Quick look: how many rows (people) and columns (questions)?
dim(raw)          # 86 rows x 19 columns
names(raw)        # the full question wording


# ---- 2. CLEAN DATA -----------------------------------------------------------

# 2a. Rename the long question text to short, code-friendly names.
#     Format is  new_name = "old column name".  starts_with() saves typing.
df <- raw %>%
  rename(
    satisfaction   = starts_with("Overall, how satisfied"),
    value          = starts_with("Overall, considering both"),
    recommend      = starts_with("How likely is it that you would recommend"),
    return_likely  = starts_with("How likely are you to participate"),
    events_played  = starts_with("How many OGA championships"),
    age            = starts_with("Please state your age"),
    reasons        = starts_with("What are the reasons"),
    info_clear     = starts_with("I received clear"),
    staff_helpful  = starts_with("OGA staff and volunteers"),
    registration   = starts_with("Registration was easy"),
    results_posted = starts_with("Results, standings"),
    course_setup   = starts_with("the course setup"),
    course_cond    = starts_with("The courses were in good"),
    premier_feel   = starts_with("The event felt like a premier"),
    qualifying     = starts_with("The qualifying process"),
    liked_best     = starts_with("What things did you like best"),
    improve        = starts_with("What can the OGA do"),
    comments       = starts_with("Any additional feedback")
  ) %>%
  select(-`Additional comments`) %>%          # this column is completely empty
  mutate(respondent_id = row_number(), .before = 1)

# 2b. A lookup table: short name -> readable label for charts.
likert_items <- tribble(
  ~item,            ~label,
  "info_clear",     "Clear info before the event",
  "staff_helpful",  "Staff & volunteers helpful",
  "registration",   "Registration was easy",
  "results_posted", "Results posted promptly",
  "course_setup",   "Course setup was fair",
  "course_cond",    "Courses in good condition",
  "premier_feel",   "Felt like a premier championship",
  "qualifying",     "Qualifying / field selection clear"
)

# 2c. Turn the agree/disagree words into numbers 1-5 so we can do maths.
likert_levels <- c("Strongly Disagree", "Disagree", "Neutral", "Agree", "Strongly Agree")

df <- df %>%
  mutate(
    # across() applies the same function to many columns at once.
    # match() returns the position in likert_levels: "Agree" -> 4, etc.
    across(all_of(likert_items$item), ~ match(.x, likert_levels), .names = "{.col}_score"),

    # Put categories in a sensible order (otherwise R sorts alphabetically)
    events_played = factor(events_played,
                           levels = c("This was my first time", "2 - 5 times", "More than 5 times")),

    # Only 5 people were 25-39, too few to report alone, so combine with 40-54
    age_group = case_when(
      age %in% c("25 - 39 years", "40 - 54 years") ~ "Under 55",
      age == "55 - 64 years"                       ~ "55-64",
      age == "65+ years"                           ~ "65+"
    ),
    age_group = factor(age_group, levels = c("Under 55", "55-64", "65+")),

    # Net Promoter Score groups (standard definition)
    nps_group = case_when(
      recommend >= 9 ~ "Promoter",
      recommend >= 7 ~ "Passive",
      TRUE           ~ "Detractor"
    ),
    nps_group = factor(nps_group, levels = c("Detractor", "Passive", "Promoter"))
  )

# 2d. Clean up the written answers: the export has stray "_x000D_" codes,
#     Windows line breaks and garbled apostrophes.
clean_text <- function(x) {
  x %>%
    str_replace_all("_x000D_|\r|\n", " ") %>%
    str_replace_all("‚Äô", "'") %>%     # garbled apostrophe
    str_replace_all("‚Ä¶", "...") %>%   # garbled ellipsis
    str_replace_all("‚õ≥Ô∏è", "") %>%  # garbled emoji
    str_squish()                                        # remove extra spaces
}

# Answers that mean "no answer" - we treat them as blank.
non_answer <- "^(n/?a|na|idk|no|nope|none|-|\\?+|\\? ?not sure|not sure|no comment|no\\.)\\.?$"

df <- df %>%
  mutate(across(c(liked_best, improve, comments), clean_text),
         across(c(liked_best, improve, comments),
                ~ if_else(str_detect(str_to_lower(.x), non_answer), NA_character_, .x)))


# ---- 3. KEY METRICS (the headline numbers) ----------------------------------

n_resp <- nrow(df)

kpis <- df %>%
  summarise(
    respondents         = n(),
    nps                 = round(100 * (mean(nps_group == "Promoter") - mean(nps_group == "Detractor"))),
    pct_promoters       = mean(nps_group == "Promoter"),
    pct_detractors      = mean(nps_group == "Detractor"),
    avg_satisfaction    = mean(satisfaction),
    pct_sat_9_10        = mean(satisfaction >= 9),
    avg_value           = mean(value),
    pct_value_9_10      = mean(value >= 9),
    avg_return          = mean(return_likely),
    pct_return_9_10     = mean(return_likely >= 9),
    pct_first_timers    = mean(events_played == "This was my first time")
  )
print(kpis)

# % who Agree / Strongly Agree with each statement ("top-2 box").
# pivot_longer turns 8 columns into 2 (item, score) - "long" data is what
# ggplot and group_by like best.
likert_long <- df %>%
  select(respondent_id, events_played, age_group, satisfaction, recommend,
         ends_with("_score")) %>%
  pivot_longer(ends_with("_score"), names_to = "item", values_to = "score") %>%
  mutate(item = str_remove(item, "_score")) %>%
  left_join(likert_items, by = "item")

likert_summary <- likert_long %>%
  filter(!is.na(score)) %>%                 # skip people who left it blank
  group_by(item, label) %>%
  summarise(n           = n(),
            pct_agree    = mean(score >= 4),
            pct_neutral  = mean(score == 3),
            pct_disagree = mean(score <= 2),
            avg_score    = mean(score),
            .groups = "drop") %>%
  arrange(desc(pct_agree))
print(likert_summary)
write_csv(likert_summary, file.path(output_dir, "tables", "agreement_summary.csv"))


# ---- 4. CROSS-TABULATIONS ---------------------------------------------------

# 4a. Headline scores by how often people play.
#     A helper function so we can reuse the same summary for any grouping.
segment_scores <- function(data, group_col) {
  data %>%
    group_by({{ group_col }}) %>%          # {{ }} = "use the column I pass in"
    summarise(n                = n(),
              nps              = round(100 * (mean(nps_group == "Promoter") -
                                              mean(nps_group == "Detractor"))),
              avg_satisfaction = round(mean(satisfaction), 2),
              avg_value        = round(mean(value), 2),
              pct_return_9_10  = round(mean(return_likely >= 9), 2),
              .groups = "drop")
}

by_experience <- segment_scores(df, events_played)
by_age        <- segment_scores(df, age_group)
print(by_experience)
print(by_age)
write_csv(by_experience, file.path(output_dir, "tables", "scores_by_experience.csv"))
write_csv(by_age,        file.path(output_dir, "tables", "scores_by_age.csv"))

# 4b. Classic count cross-tab: experience x NPS group (counts and row %)
xtab_counts <- table(df$events_played, df$nps_group)
print(xtab_counts)
print(round(prop.table(xtab_counts, margin = 1) * 100))   # row percentages

# 4c. % agree for every statement, split by experience (for a heatmap)
agree_by_experience <- likert_long %>%
  filter(!is.na(score)) %>%
  group_by(label, events_played) %>%
  summarise(pct_agree = mean(score >= 4), n = n(), .groups = "drop")
agree_by_age <- likert_long %>%
  filter(!is.na(score)) %>%
  group_by(label, age_group) %>%
  summarise(pct_agree = mean(score >= 4), n = n(), .groups = "drop")
write_csv(agree_by_experience, file.path(output_dir, "tables", "agree_by_experience.csv"))
write_csv(agree_by_age,        file.path(output_dir, "tables", "agree_by_age.csv"))

# 4d. Are the group differences real or just noise?
#     Kruskal-Wallis compares groups on 0-10 scores without assuming a bell
#     curve. p < 0.05 is the usual "probably a real difference" line.
#     With only 86 people, treat these as hints, not proof.
kruskal.test(satisfaction ~ events_played, data = df)
kruskal.test(satisfaction ~ age_group,     data = df)
kruskal.test(recommend    ~ events_played, data = df)


# ---- 5. KEY DRIVERS: what moves overall satisfaction? -----------------------

# For each statement, how strongly does agreement go together with overall
# satisfaction? Spearman correlation: 0 = no link, 1 = perfect link.
drivers <- likert_long %>%
  filter(!is.na(score)) %>%
  group_by(item, label) %>%
  summarise(link_to_satisfaction = cor(score, satisfaction, method = "spearman"),
            .groups = "drop") %>%
  left_join(select(likert_summary, item, pct_agree), by = "item") %>%
  arrange(desc(link_to_satisfaction))
print(drivers)
write_csv(drivers, file.path(output_dir, "tables", "satisfaction_drivers.csv"))


# ---- 6. MOTIVATIONS (check-all-that-apply question) -------------------------

# One cell can hold several answers separated by "; ".
# separate_rows() splits them so each answer gets its own row.
reasons_long <- df %>%
  select(respondent_id, events_played, age_group, reasons) %>%
  separate_rows(reasons, sep = ";\\s*") %>%
  mutate(reasons = str_trim(reasons))

reasons_by_experience <- reasons_long %>%
  count(events_played, reasons) %>%
  left_join(count(df, events_played, name = "group_n"), by = "events_played") %>%
  mutate(pct = n / group_n)
print(reasons_by_experience)

reasons_per_person <- reasons_long %>% count(respondent_id) %>% summarise(avg = mean(n))
print(reasons_per_person)
write_csv(reasons_by_experience, file.path(output_dir, "tables", "reasons_by_experience.csv"))


# ---- 7. THEMATIC ANALYSIS OF WRITTEN COMMENTS -------------------------------

# Approach: a "codebook" of themes, each with keywords (a regular expression).
# A comment can match several themes. This is a FIRST PASS: always read the
# matched quotes (saved to CSV) to check the keywords did the right thing.
# "|" in a pattern means OR.  "\\b" means "word boundary".

liked_codebook <- tribble(
  ~theme,                               ~pattern,
  "Competition & strong fields",        "compet|challeng|field|high level|the test|nerves|winning",
  "Courses & venues",                   "course|venue|olcc|oswego|emerald|condition|set ?up|pin location|location|facilit",
  "Well run & professional",            "organi[sz]|well run|well set up|professional|how the tournament|easy sign|atmosphere",
  "Staff, volunteers & officials",      "staff|volunteer|starter|official|oga team|service|scorer",
  "Friends, family & meeting people",   "friend|people|\\bson\\b|meeting|father|being with|respectful",
  "Value & affordability",              "value|afford|entry fee|money",
  "Food, prizes & extras",              "food|lunch|buffet|tee prize|dressed up"
)

# Improvement ideas + extra comments are combined: they were used the same way.
suggest_codebook <- tribble(
  ~theme,                               ~pattern,
  "Praise / no change needed",          "^nothing|keep (up|doing)|great job|well done|don'?t change|already|felt premier|feel premier|are (great|fine|premier)|hard to find|solid|thank|enjoy|love playing|great (experience|tournament|work)|wonderful job|best|good tournament|looks good|well run|good the way|no changes|nothing to offer|no additional|treated very well|serve their purpose|anything i can think",
  "Venue choice & course quality",      "better courses?|more .*courses|other courses|top courses|top-level venues|exclusive|premier (golf )?course|championship golf courses|venue selection|change the venues|portland|south of|central oregon|creekside|tournament of champions|clubs to host|open their courses|qualifier",
  "Course setup & difficulty",          "yard|longer|set ?ups? (were|to)|tough|walkable|hilly|wasn'?t in the best shape",
  "Pace of play & on-course ops",       "pace|drop zone|long wait|40 ?mph|rain storm",
  "Communication & logistics",          "information|more info|sooner|parking|hard card|pairings|survey is not|getting the schedule",
  "Prizes, payouts & swag",             "payout|winnings|tee prize|swag|head ?cover|towel|hoodie|bag tag|tee gift|clothing",
  "Atmosphere & presentation",          "awards? ceremony|scoreboard|leaderboard|\\bmedia\\b|energy|exciting|cup liner|attention to detail|starters",
  "Food & hospitality",                 "food|lunch|brownie|voucher|catered",
  "Format, rules & points",             "chapman|\\bformat|performance point|hudson|cart sharing|wrong scoring|by handicap",
  "Scheduling & entry process",         "weekend|weekday|summer|bank card|charged|oversub|handicap index|money on the books",
  "Women golfers",                      "women golfers|more women"
)

# Helper: match every comment against every theme.
# crossing() makes every combination of (comment x theme), then we keep matches.
code_comments <- function(data, text_col, codebook) {
  data %>%
    select(respondent_id, events_played, age_group, nps_group, text = {{ text_col }}) %>%
    filter(!is.na(text)) %>%
    crossing(codebook) %>%
    filter(str_detect(str_to_lower(text), pattern)) %>%
    select(-pattern)
}

liked_coded <- code_comments(df, liked_best, liked_codebook)

suggest_text <- df %>%
  mutate(suggestion = str_c(coalesce(improve, ""), " ", coalesce(comments, "")) %>% str_squish(),
         suggestion = na_if(suggestion, ""))
suggest_coded <- code_comments(suggest_text, suggestion, suggest_codebook)

# Count people per theme (distinct() so nobody is counted twice per theme)
theme_counts <- function(coded, n_answered) {
  coded %>%
    distinct(respondent_id, theme) %>%
    count(theme, name = "people") %>%
    mutate(pct_of_commenters = people / n_answered) %>%
    arrange(desc(people))
}
n_liked   <- sum(!is.na(df$liked_best))
n_suggest <- sum(!is.na(suggest_text$suggestion))

liked_themes   <- theme_counts(liked_coded,   n_liked)
suggest_themes <- theme_counts(suggest_coded, n_suggest)
print(liked_themes)
print(suggest_themes)

# Comments that matched NO theme - read these and add keywords if needed!
uncoded_liked   <- df %>% filter(!is.na(liked_best), !respondent_id %in% liked_coded$respondent_id) %>% pull(liked_best)
uncoded_suggest <- suggest_text %>% filter(!is.na(suggestion), !respondent_id %in% suggest_coded$respondent_id) %>% pull(suggestion)
print(uncoded_liked)
print(uncoded_suggest)

write_csv(liked_themes,   file.path(output_dir, "tables", "themes_liked_best.csv"))
write_csv(suggest_themes, file.path(output_dir, "tables", "themes_suggestions.csv"))
write_csv(liked_coded,    file.path(output_dir, "tables", "quotes_liked_best_by_theme.csv"))
write_csv(suggest_coded,  file.path(output_dir, "tables", "quotes_suggestions_by_theme.csv"))


# ---- 8. CHARTS ---------------------------------------------------------------

# One shared look for every chart, so the deck feels consistent.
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

# 8a. KPI scorecard (big numbers drawn as a chart)
kpi_tiles <- tibble(
  metric = c("Net Promoter Score", "Avg. satisfaction", "Avg. value rating", "Likely to return"),
  value  = c(sprintf("%+d", kpis$nps),
             sprintf("%.1f / 10", kpis$avg_satisfaction),
             sprintf("%.1f / 10", kpis$avg_value),
             scales::percent(kpis$pct_return_9_10)),
  note   = c(sprintf("%s promoters, %s detractors",
                     scales::percent(kpis$pct_promoters), scales::percent(kpis$pct_detractors, 1)),
             sprintf("%s rated it 9 or 10", scales::percent(kpis$pct_sat_9_10)),
             sprintf("%s rated it 9 or 10", scales::percent(kpis$pct_value_9_10)),
             "scored 9-10 on returning"),
  x = 1:4
)
p_kpi <- ggplot(kpi_tiles, aes(x = x, y = 1)) +
  geom_tile(fill = oga_teal, width = 0.94, height = 0.9) +
  geom_text(aes(label = value),  colour = "white", size = 13, fontface = "bold", nudge_y = 0.1) +
  geom_text(aes(label = metric), colour = "white", size = 5.2, nudge_y = 0.3) +
  geom_text(aes(label = note),   colour = "#DDEDEC", size = 3.8, nudge_y = -0.22) +
  labs(caption = sprintf("Based on %d survey responses. NPS = %% promoters (9-10) minus %% detractors (0-6).", n_resp)) +
  theme_void(base_size = 14) +
  theme(plot.background = element_rect(fill = "white", colour = NA),
        plot.caption = element_text(colour = "grey45", size = 10, hjust = 0.5))
save_chart(p_kpi, "01_kpi_scorecard", height = 3)

# 8b. Agreement with every statement, as a 100% stacked bar
agree_stack <- likert_summary %>%
  select(label, Disagree = pct_disagree, Neutral = pct_neutral, Agree = pct_agree) %>%
  pivot_longer(-label, names_to = "response", values_to = "pct") %>%
  mutate(response = factor(response, levels = c("Disagree", "Neutral", "Agree")),
         label    = factor(label, levels = rev(likert_summary$label)))

p_agree <- ggplot(agree_stack, aes(x = pct, y = label, fill = response)) +
  geom_col(width = 0.7, position = position_stack(reverse = TRUE)) +
  geom_text(data = filter(agree_stack, response == "Agree"),
            aes(x = 1 - 0.02, label = scales::percent(pct, 1)),
            hjust = 1, colour = "white", fontface = "bold", size = 4.5) +
  scale_fill_manual(values = c(Disagree = oga_red, Neutral = oga_grey, Agree = oga_teal), name = NULL) +
  scale_x_continuous(labels = scales::percent, expand = expansion(mult = c(0, 0.03))) +
  labs(title = "Strong agreement across every part of the experience",
       subtitle = "\"Felt like a premier championship\" is the one clear soft spot",
       x = NULL, y = NULL,
       caption = "Agree = Agree + Strongly Agree. Blanks excluded.") +
  theme_oga
save_chart(p_agree, "02_agreement_all_statements")

# 8c. Cross-tab: headline scores by experience level
exp_long <- by_experience %>%
  mutate(group = str_c(events_played, "\n(n=", n, ")")) %>%
  select(group, `Avg. satisfaction` = avg_satisfaction, `Avg. value` = avg_value) %>%
  pivot_longer(-group, names_to = "metric", values_to = "score") %>%
  mutate(group = fct_inorder(group))

p_exp <- ggplot(exp_long, aes(x = group, y = score, fill = metric)) +
  geom_col(position = position_dodge(0.75), width = 0.7) +
  geom_text(aes(label = sprintf("%.1f", score)), position = position_dodge(0.75),
            vjust = -0.4, size = 4.5, fontface = "bold") +
  scale_fill_manual(values = c(oga_teal, oga_light), name = NULL) +
  scale_y_continuous(limits = c(0, 10.5), breaks = c(0, 5, 10)) +
  labs(title = "Satisfaction and value by championship experience",
       subtitle = sprintf("NPS: first-timers %+d | 2-5 events %+d | 5+ events %+d",
                          by_experience$nps[1], by_experience$nps[2], by_experience$nps[3]),
       x = NULL, y = "Average score (0-10)") +
  theme_oga + theme(panel.grid.major.y = element_line(colour = "grey90"))
save_chart(p_exp, "03_scores_by_experience")

# 8d. Cross-tab heatmap: % agree by experience group
heat_levels <- likert_summary$label
p_heat <- agree_by_experience %>%
  mutate(label = factor(label, levels = rev(heat_levels))) %>%
  ggplot(aes(x = events_played, y = label, fill = pct_agree)) +
  geom_tile(colour = "white", linewidth = 1.5) +
  geom_text(aes(label = scales::percent(pct_agree, 1),
                colour = pct_agree > 0.85), size = 4.8, fontface = "bold") +
  scale_fill_gradient(low = "#F2E3DF", high = oga_teal, limits = c(0.5, 1), oob = scales::squish) +
  scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = "grey15"), guide = "none") +
  scale_x_discrete(position = "top",
                   labels = function(x) str_c(x, " (n=", table(df$events_played)[x], ")")) +
  labs(title = "% who agree, by how many OGA events they played this year",
       x = NULL, y = NULL, fill = NULL) +
  theme_oga + theme(legend.position = "none", panel.grid = element_blank())
save_chart(p_heat, "04_agreement_heatmap_by_experience")

# 8e. Same heatmap by age
p_heat_age <- agree_by_age %>%
  mutate(label = factor(label, levels = rev(heat_levels))) %>%
  ggplot(aes(x = age_group, y = label, fill = pct_agree)) +
  geom_tile(colour = "white", linewidth = 1.5) +
  geom_text(aes(label = scales::percent(pct_agree, 1),
                colour = pct_agree > 0.85), size = 4.8, fontface = "bold") +
  scale_fill_gradient(low = "#F2E3DF", high = oga_teal, limits = c(0.5, 1), oob = scales::squish) +
  scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = "grey15"), guide = "none") +
  scale_x_discrete(position = "top",
                   labels = function(x) str_c(x, " (n=", table(df$age_group)[x], ")")) +
  labs(title = "% who agree, by age group",
       subtitle = sprintf("NPS: Under 55 %+d | 55-64 %+d | 65+ %+d",
                          by_age$nps[1], by_age$nps[2], by_age$nps[3]),
       x = NULL, y = NULL) +
  theme_oga + theme(legend.position = "none", panel.grid = element_blank())
save_chart(p_heat_age, "05_agreement_heatmap_by_age")

# 8f. Driver chart: importance (link to satisfaction) vs performance (% agree)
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
  labs(title = "What drives overall satisfaction?",
       x = "Performance: % who agree", y = "Importance: link to overall satisfaction",
       caption = "Importance = Spearman correlation between each statement and the 0-10 satisfaction score.") +
  theme_oga + theme(panel.grid.major.y = element_line(colour = "grey92"))
save_chart(p_drivers, "06_satisfaction_drivers")

# 8g. Themes: what people liked best
p_liked <- liked_themes %>%
  mutate(theme = fct_reorder(theme, people)) %>%
  ggplot(aes(x = people, y = theme)) +
  geom_col(fill = oga_teal, width = 0.7) +
  geom_text(aes(label = str_c(people, "  (", scales::percent(pct_of_commenters, 1), ")")),
            hjust = -0.1, size = 4.5) +
  scale_x_continuous(expand = expansion(mult = c(0, 0.25))) +
  labs(title = "What players liked best",
       subtitle = sprintf("Themes coded from %d written answers (one answer can touch several themes)", n_liked),
       x = "Number of respondents", y = NULL) +
  theme_oga
save_chart(p_liked, "07_themes_liked_best")

# 8h. Themes: suggestions (praise shown in grey so it doesn't hide the asks)
p_suggest <- suggest_themes %>%
  mutate(theme = fct_reorder(theme, people),
         is_praise = theme == "Praise / no change needed") %>%
  ggplot(aes(x = people, y = theme, fill = is_praise)) +
  geom_col(width = 0.7) +
  geom_text(aes(label = people), hjust = -0.3, size = 4.5) +
  scale_fill_manual(values = c(`TRUE` = oga_grey, `FALSE` = oga_teal), guide = "none") +
  scale_x_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(title = "Where players see room to improve",
       subtitle = sprintf("Improvement ideas + additional comments, %d people wrote something", n_suggest),
       x = "Number of respondents", y = NULL) +
  theme_oga
save_chart(p_suggest, "08_themes_suggestions")

# 8i. Motivations by experience
p_reasons <- reasons_by_experience %>%
  filter(reasons != "Other") %>%
  mutate(reasons = fct_reorder(reasons, pct)) %>%
  ggplot(aes(x = pct, y = reasons, fill = events_played)) +
  geom_col(position = position_dodge(0.8), width = 0.75) +
  geom_text(aes(label = scales::percent(pct, 1)), position = position_dodge(0.8),
            hjust = -0.15, size = 3.6) +
  scale_fill_manual(values = c("#C9E1E0", oga_light, oga_teal), name = NULL) +
  scale_x_continuous(labels = scales::percent, limits = c(0, 1.08)) +
  labs(title = "Why they play, by experience level",
       subtitle = "% of each group selecting the reason (multiple answers allowed)",
       x = NULL, y = NULL) +
  theme_oga
save_chart(p_reasons, "09_reasons_by_experience")


# ---- 9. ADD SLIDES TO A COPY OF THE POWERPOINT ------------------------------

# We never overwrite the original deck - we save a new file.
deck <- read_pptx(deck_file)

# Helper: one slide = title + chart + a one-line takeaway
add_chart_slide <- function(deck, title, chart_name, takeaway, img_h = 4.86) {
  title_style <- fp_text(font.size = 26, bold = TRUE, color = oga_teal, font.family = "Calibri")
  body_style  <- fp_text(font.size = 15, color = "#333333", font.family = "Calibri")
  img_path    <- file.path(output_dir, "charts", paste0(chart_name, ".png"))
  deck %>%
    add_slide(layout = "Blank", master = "Office Theme") %>%
    ph_with(fpar(ftext(title, title_style)),
            location = ph_location(left = 0.4, top = 0.3, width = 9.2, height = 0.7)) %>%
    ph_with(external_img(img_path, width = 9.0, height = img_h),
            location = ph_location(left = 0.5, top = 1.1, width = 9.0, height = img_h)) %>%
    ph_with(fpar(ftext(takeaway, body_style)),
            location = ph_location(left = 0.4, top = 1.25 + img_h, width = 9.2, height = 1.0))
}

# Takeaway sentences are built from the numbers, so they update if data changes.
top_driver <- drivers$label[1]
premier    <- filter(likert_summary, item == "premier_feel")
first_t    <- filter(by_experience, events_played == "This was my first time")

deck <- deck %>%
  add_chart_slide("Championship Survey: Headline Metrics", "01_kpi_scorecard",
                  sprintf("An NPS of %+d is exceptional (above +50 is generally considered excellent). %s of players rated overall satisfaction 9 or 10.",
                          kpis$nps, scales::percent(kpis$pct_sat_9_10)),
                  img_h = 2.7) %>%
  add_chart_slide("How Players Rated Each Part of the Experience", "02_agreement_all_statements",
                  sprintf("Only %s agree the event felt like a premier championship; %s were neutral. Presentation, awards and atmosphere are the biggest opportunity.",
                          scales::percent(premier$pct_agree, 1), scales::percent(premier$pct_neutral, 1))) %>%
  add_chart_slide("What Drives Overall Satisfaction", "06_satisfaction_drivers",
                  sprintf("'%s' has the strongest link to overall satisfaction. Items in the upper-left are the best places to invest.", top_driver)) %>%
  add_chart_slide("First-Timers vs. Regulars", "03_scores_by_experience",
                  sprintf("%s of respondents were first-timers (avg. satisfaction %.1f, NPS %+d). Keeping them coming back grows the field.",
                          scales::percent(kpis$pct_first_timers), first_t$avg_satisfaction, first_t$nps)) %>%
  add_chart_slide("Agreement by Experience Level", "04_agreement_heatmap_by_experience",
                  sprintf("First-timers give the lowest marks for registration (%s) and pre-event info (%s). A short 'first championship' guide could close that gap.",
                          scales::percent(filter(agree_by_experience, events_played == "This was my first time", label == "Registration was easy")$pct_agree, 1),
                          scales::percent(filter(agree_by_experience, events_played == "This was my first time", label == "Clear info before the event")$pct_agree, 1))) %>%
  add_chart_slide("Agreement by Age Group", "05_agreement_heatmap_by_age",
                  sprintf("The 55-64 group is the least enthusiastic (NPS %+d vs. %+d for 65+), with the biggest dips on staff helpfulness and results. Small groups: treat as a signal to watch, not proof.",
                          by_age$nps[2], by_age$nps[3])) %>%
  add_chart_slide("Why Players Enter", "09_reasons_by_experience",
                  "Competitive golf is the near-universal draw; playing the course and benchmarking their game come next.") %>%
  add_chart_slide("What Players Liked Best", "07_themes_liked_best",
                  sprintf("Competition and the courses dominate: %s of written answers mention competition, %s mention courses/venues.",
                          scales::percent(liked_themes$pct_of_commenters[liked_themes$theme == "Competition & strong fields"], 1),
                          scales::percent(liked_themes$pct_of_commenters[liked_themes$theme == "Courses & venues"], 1))) %>%
  add_chart_slide("Where Players See Room to Improve", "08_themes_suggestions",
                  "Many simply said 'keep doing what you're doing.' The most common asks: venue choice & course quality, atmosphere & presentation (awards, leaderboards), and format/points rules.")

out_deck <- file.path(output_dir, "Championship Survey Response - with analysis.pptx")
print(deck, target = out_deck)
message("Done! Charts, tables and the updated deck are in: ", normalizePath(output_dir))
