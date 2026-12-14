# =============================================================================
#  OGA Women's Interclub Survey (2026) - Analysis of the WRITTEN responses
# -----------------------------------------------------------------------------
#  Uses the same keyword-codebook method as the Championship and Tour scripts
#  (see "GUIDE - How the survey script works.md", Section 7).
#
#  Written questions analysed:
#    liked_best  - What things did you like best?
#    improve     - What is one thing we should change or improve?
#                  (+ "Any additional feedback", combined, as before)
#    recruit     - What would help bring more women into Interclub Play?
#
#  New in this script:
#    * one codebook PER QUESTION, all coded with one helper function
#    * "satisfaction gap": do people who raise a theme rate the season lower?
#    * themes split by how many seasons people have played
# =============================================================================


# ---- 0. SETTINGS -------------------------------------------------------------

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


# ---- 1. LOAD + 2. CLEAN ------------------------------------------------------

raw <- read_excel(survey_file)
dim(raw)   # 73 rows x 23 columns

df <- raw %>%
  rename(
    seasons      = starts_with("How many seasons"),
    satisfaction = starts_with("OGA Women's Interclub"),
    recommend    = starts_with("How likely is it that you would recommend"),
    liked_best   = starts_with("What things did you like best"),
    improve      = starts_with("What is one thing we should change"),
    recruit      = starts_with("What would help bring more women"),
    comments     = starts_with("Any additional feedback")
  ) %>%
  mutate(
    respondent_id = row_number(),
    seasons = factor(seasons, levels = c("This was my first Season", "2-3 Seasons",
                                         "4-6 Seasons", "6 + Seasons"))
  )

clean_text <- function(x) {
  x %>%
    str_replace_all("_x000D_|\r|\n", " ") %>%
    str_replace_all("[‘’]", "'") %>%      # curly apostrophes -> straight
    str_replace_all("[“”]", "\"") %>%     # curly quotes -> straight
    str_squish()
}

# Answers that say nothing at all. ("Not sure" is NOT in this list for the
# recruiting question - lots of "not sure" is a finding in itself.)
non_answer <- "^(n/?a|na|x|\\?+|no|nope|none|no comment|unknown|-)\\.?$"

df <- df %>%
  mutate(across(c(liked_best, improve, recruit, comments), clean_text),
         across(c(liked_best, improve, recruit, comments),
                ~ if_else(str_detect(str_to_lower(.x), non_answer) | .x == "", NA_character_, .x)),
         # improvement ideas + extra feedback, combined like the other surveys
         suggestion = str_squish(str_c(coalesce(improve, ""), " ", coalesce(comments, ""))),
         suggestion = na_if(suggestion, ""))


# ---- 3. CODEBOOKS (one per question) ----------------------------------------
# Each pattern is a regular expression: "|" = OR, "\\b" = word edge.
# Built by reading every answer. Re-read the quotes CSVs after each run!

liked_codebook <- tribble(
  ~theme,                               ~pattern,
  "Playing a variety of courses",       "course|coures|tracks|different clubs|going to the different|visiting other",
  "Meeting people & friendship",        "meet|people|friends|my girls|other women golfers|seeing players|interaction|visiting after|hearing about|learn about their",
  "Match play & team format",           "match play|format|partner|team|2-person|four-ball|competing for my club",
  "Competition",                        "compet|higher level|championship event|better than me",
  "Fun",                                "\\bfun\\b|blast|enjoy",
  "Good value / price",                 "price|affordable",
  "Well organized",                     "organi[sz]|rules being implemented|range balls"
)

improve_codebook <- tribble(
  ~theme,                               ~pattern,
  "Praise / keep it going",             "keep it (going|up)|good job|great job|love it|thank|continue what|wonderful|great program|always fun|it was fun|had a blast|appreciate|amazing|^nothing|can'?t think|nothing i can",
  "Pace of play",                       "pace|slow|pick ?up|5-hour|out of (the )?hole|give putts|marshal|less time|to long of a round",
  "Match play rules & player etiquette","match play|rules|not very friendly|intimidated|too tight|\\bmean\\b|negativity|slope|refused|ladies should be fun",
  "Handicaps & fair match-ups",         "handicap|pops|bracket|even out|divisions|line ?ups|entries in each|coordinates their own team|tee assignments",
  "Home-course advantage",              "home team|home course|neutral golf",
  "Tee times & shotgun starts",         "shotgun|tee times?|tee off|starting times|morning|lunch hour",
  "Communication & information",        "communicat|information|notif|captains? (a little|share)|delivering|advise both|secure dates|text rather",
  "Golf Genius, scores & results",      "golf genius|\\bgg\\b|results|scores|post|website|hole by hole",
  "Skill-prize gift cards not received","gift card|\\$ won|kp winner|skills event",
  "Courses & venues",                   "well maintained|more courses|better golf courses|private clubs|rotate|eugene|new and better courses|has a range|pre-practice|mid valley region",
  "Cost (carts, fees)",                 "car fees|cost of (the )?cart|green fees|pay more",
  "Food, water & hospitality",          "lunch|buffet|food|water|registration tables|get together after|cart situation",
  "More events / weekends",             "weekend|couple more events|sub for another",
  "Branding & recognition",             "social media|logo|gear|directors meeting"
)

recruit_codebook <- tribble(
  ~theme,                                ~pattern,
  "Not sure / no ideas",                 "not (really )?sure|unsure|don'?t know|can'?t think|can really think|no hope",
  "Explain match play & build confidence", "match play|\\bformat|intimidat|confiden|comfortable|hesitant|good enough|stressful|training|knowledge about|how it works|rules",
  "Promotion & advertising",             "advertis|promot|media|flyers|exposure|word of mouth|photos|golf pro|presentation|celebrate",
  "Clear info & how to join",            "web ?page|step by step|communicat|information|club communication|earlier scheduling",
  "Handicap matching & closer matches",  "handicap|closer matches|subdivide",
  "Lower cost",                          "price|cost|green fees",
  "Tee times & scheduling",              "weekend|tee times|heat of|scheduling|go south",
  "Courses & location",                  "courses|region|proximity|private club",
  "Club membership & demographics",      "membership|\\baging|younger|full time|small women|dwindled",
  "Rewards & social perks",              "rewards|banquet|dinner|sleeve of balls|variety of games",
  "Our club is already doing well",      "doesn'?t have a problem|fair amount of players|actively pursue|recruit within|it is great"
)


# ---- 4. CODE THE COMMENTS ---------------------------------------------------

# Same helper as the other scripts: pair every comment with every theme,
# keep the pairs where a keyword appears.
code_comments <- function(data, text_col, codebook, question_name) {
  data %>%
    select(respondent_id, seasons, satisfaction, recommend, text = {{ text_col }}) %>%
    filter(!is.na(text)) %>%
    crossing(codebook) %>%
    filter(str_detect(str_to_lower(text), pattern)) %>%
    select(-pattern) %>%
    mutate(question = question_name)
}

coded <- bind_rows(
  code_comments(df, liked_best, liked_codebook,   "Liked best"),
  code_comments(df, suggestion, improve_codebook, "Change or improve"),
  code_comments(df, recruit,    recruit_codebook, "Bring more women in")
) %>%
  distinct(question, respondent_id, theme, .keep_all = TRUE)   # count each person once per theme

answered <- tibble(
  question = c("Liked best", "Change or improve", "Bring more women in"),
  n_answered = c(sum(!is.na(df$liked_best)), sum(!is.na(df$suggestion)), sum(!is.na(df$recruit)))
)

theme_counts <- coded %>%
  count(question, theme, name = "people") %>%
  left_join(answered, by = "question") %>%
  mutate(pct_of_answers = people / n_answered) %>%
  arrange(question, desc(people))
print(theme_counts, n = 50)

write_csv(theme_counts, file.path(output_dir, "tables", "theme_counts_all_questions.csv"))
write_csv(coded %>% arrange(question, theme), file.path(output_dir, "tables", "quotes_by_theme.csv"))

# What did each codebook miss? Read these and add keywords if needed.
uncoded <- function(text_col, q) {
  df %>% filter(!is.na({{ text_col }}),
                !respondent_id %in% coded$respondent_id[coded$question == q]) %>%
    pull({{ text_col }})
}
print(uncoded(liked_best, "Liked best"))
print(uncoded(suggestion, "Change or improve"))
print(uncoded(recruit,    "Bring more women in"))


# ---- 5. CROSS-TABS ON THE THEMES --------------------------------------------

# 5a. Satisfaction gap: average 0-10 season satisfaction of people who raised
#     each improvement theme, compared with everyone who did not.
overall_sat <- mean(df$satisfaction)
sat_gap <- coded %>%
  filter(question == "Change or improve") %>%
  group_by(theme) %>%
  summarise(people = n(),
            avg_sat_raised = mean(satisfaction),
            avg_sat_others = mean(df$satisfaction[!df$respondent_id %in% respondent_id]),
            .groups = "drop") %>%
  mutate(gap = avg_sat_raised - avg_sat_others) %>%
  filter(people >= 4) %>%                 # too few people = too noisy to show
  arrange(gap)
print(sat_gap)
write_csv(sat_gap, file.path(output_dir, "tables", "satisfaction_gap_by_theme.csv"))

# 5b. Themes by seasons played: does what newcomers say differ from veterans?
season_sizes <- df %>% filter(!is.na(suggestion)) %>% count(seasons, name = "group_n")
improve_by_season <- coded %>%
  filter(question == "Change or improve", theme != "Praise / keep it going") %>%
  count(theme, seasons) %>%
  left_join(season_sizes, by = "seasons") %>%
  mutate(pct = n / group_n)
write_csv(improve_by_season, file.path(output_dir, "tables", "improve_themes_by_seasons.csv"))


# ---- 6. CHARTS ---------------------------------------------------------------

theme_oga <- theme_minimal(base_size = 15) +
  theme(panel.grid.minor   = element_blank(),
        panel.grid.major.y = element_blank(),
        plot.title         = element_text(face = "bold", size = 18),
        plot.subtitle      = element_text(colour = "grey35", size = 13),
        plot.title.position = "plot",
        plot.caption       = element_text(colour = "grey45", size = 10),
        legend.position    = "top",
        plot.background    = element_rect(fill = "white", colour = NA))

save_chart <- function(plot, name, width = 10, height = 5.4) {
  ggsave(file.path(output_dir, "charts", paste0(name, ".png")),
         plot, width = width, height = height, dpi = 200)
}

# One function draws the theme bar chart for any question
theme_bar_chart <- function(q, title, grey_theme = NA) {
  n_ans <- answered$n_answered[answered$question == q]
  theme_counts %>%
    filter(question == q) %>%
    mutate(theme = fct_reorder(theme, people),
           grey  = theme %in% grey_theme) %>%
    ggplot(aes(x = people, y = theme, fill = grey)) +
    geom_col(width = 0.7) +
    geom_text(aes(label = str_c(people, "  (", scales::percent(pct_of_answers, 1), ")")),
              hjust = -0.1, size = 4.2) +
    scale_fill_manual(values = c(`FALSE` = oga_teal, `TRUE` = oga_grey), guide = "none") +
    scale_x_continuous(expand = expansion(mult = c(0, 0.28))) +
    labs(title = title,
         subtitle = sprintf("From %d written answers; one answer can mention several themes", n_ans),
         x = "Number of respondents", y = NULL) +
    theme_oga + theme(axis.text.y = element_text(size = 12.5))
}

save_chart(theme_bar_chart("Liked best", "What players liked best about Interclub"),
           "01_themes_liked_best")
save_chart(theme_bar_chart("Change or improve", "What players would change or improve",
                           grey_theme = "Praise / keep it going"),
           "02_themes_change_or_improve", height = 6)
save_chart(theme_bar_chart("Bring more women in", "What would bring more women into Interclub?",
                           grey_theme = c("Not sure / no ideas", "Our club is already doing well")),
           "03_themes_bring_more_women")

# Satisfaction gap chart
p_gap <- sat_gap %>%
  mutate(theme = fct_reorder(theme, gap),
         dir   = if_else(gap < 0, "lower", "higher")) %>%
  ggplot(aes(x = gap, y = theme, fill = dir)) +
  geom_col(width = 0.65) +
  geom_vline(xintercept = 0, colour = "grey30") +
  geom_text(aes(label = sprintf("%s  (n=%d)", if_else(abs(gap) < 0.05, "0.0", sprintf("%+.1f", gap)), people),
                hjust = if_else(gap < 0, 1.1, -0.1)), size = 4) +
  scale_fill_manual(values = c(lower = oga_red, higher = oga_teal), guide = "none") +
  scale_x_continuous(expand = expansion(mult = 0.35)) +
  labs(title = "Which complaints come from the least satisfied players?",
       subtitle = sprintf("Season satisfaction of people raising each theme vs. everyone else (avg. %.1f / 10)",
                          overall_sat),
       x = "Difference in average satisfaction (points out of 10)", y = NULL,
       caption = "Themes raised by at least 4 people. Small groups: read as signals, not proof.") +
  theme_oga + theme(axis.text.y = element_text(size = 12.5))
save_chart(p_gap, "04_satisfaction_gap_by_theme")

# Top improvement themes by seasons played (heatmap)
top_improve <- theme_counts %>%
  filter(question == "Change or improve", theme != "Praise / keep it going") %>%
  slice_max(people, n = 6, with_ties = FALSE) %>% pull(theme)

p_season <- improve_by_season %>%
  filter(theme %in% top_improve) %>%
  complete(theme, seasons, fill = list(pct = 0)) %>%
  mutate(theme = factor(theme, levels = rev(top_improve))) %>%
  ggplot(aes(x = seasons, y = theme, fill = pct)) +
  geom_tile(colour = "white", linewidth = 1.5) +
  geom_text(aes(label = scales::percent(pct, 1), colour = pct > 0.2), size = 4.6, fontface = "bold") +
  scale_fill_gradient(low = "#F4F4F4", high = oga_teal, limits = c(0, 0.4), oob = scales::squish) +
  scale_colour_manual(values = c(`TRUE` = "white", `FALSE` = "grey20"), guide = "none") +
  scale_x_discrete(position = "top",
                   labels = function(x) str_c(str_replace(x, "This was my first Season", "First season"),
                                              "\n(n=", season_sizes$group_n[match(x, season_sizes$seasons)], ")")) +
  labs(title = "Top improvement themes by seasons played",
       subtitle = "% of each group who raised the theme", x = NULL, y = NULL) +
  theme_oga + theme(legend.position = "none", panel.grid = element_blank())
save_chart(p_season, "05_improve_themes_by_seasons")

message("Done! Charts and tables are in: ", output_dir)
