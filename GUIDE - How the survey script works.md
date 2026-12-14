---
output:
  pdf_document: default
  html_document: default
---
# A Beginner's Guide to `championship_survey_analysis.R`

This guide walks through the script the way a teacher would: what each part does, *why* it is written that way, and how to reuse it for next year's survey. Keep the script open next to this guide. The section numbers here match the `# ---- N.` headers in the script.

---

## Before you start: five ideas that explain most of the script

**1. A data frame is a spreadsheet.** Each **row** is one person who answered the survey, and each **column** is one question. In the script, `df` is the main data frame.

**2. `<-` means "store this under a name."**
```r
n_resp <- nrow(df)      # count the rows and store the answer as n_resp
```
Read `<-` out loud as "gets": *n_resp gets the number of rows in df.*

**3. The pipe `%>%` means "and then."** Rather than nesting functions inside each other, you chain steps from top to bottom:
```r
df %>%
  filter(age_group == "65+") %>%     # keep only 65+ ...and then
  summarise(avg = mean(satisfaction)) # work out their average satisfaction
```
Read it as: *take df, **and then** keep the 65+ rows, **and then** average their satisfaction.*

**4. The six verbs (from the dplyr package) that do almost all the work:**

| Verb | What it does | Excel equivalent |
|---|---|---|
| `filter()` | keep only some rows | AutoFilter |
| `select()` | keep only some columns | hide columns |
| `mutate()` | add or change a column | write a new formula column |
| `group_by()` + `summarise()` | calculate per group | Pivot table |
| `arrange()` | sort | Sort A→Z |
| `count()` | count rows per category | COUNTIF |

**5. `#` starts a comment.** R ignores everything after a `#` on that line. The comments are notes for humans, so read them.

---

## Section 0 – Settings

```r
library(readxl)
library(tidyverse)
library(officer)
library(ggrepel)
```
A **package** is a toolbox someone else wrote. You `install.packages()` it **once** per computer (that line is commented out in the script) and then `library()` it **every time** you run the script.

- `readxl` reads Excel files
- `tidyverse` is a bundle: `dplyr` (data verbs), `ggplot2` (charts), `stringr` (text), `tidyr` (reshaping)
- `officer` edits PowerPoint
- `ggrepel` keeps chart labels from overlapping

```r
survey_file <- "/Users/millen/Desktop/Survey Responses/Championship Survey Response.xlsx"
```
**This is the first thing to change next year.** Point it at the new file. On a Mac you can get a file's path by right-clicking it in Finder, holding **Option**, and choosing **Copy "…" as Pathname**.

The colour codes (`"#01605F"`) are hex colours that match the teal in your existing deck. Change them once here and every chart updates.

---

## Section 1 – Load the data

```r
raw <- read_excel(survey_file)
dim(raw)     # rows and columns
names(raw)   # the column headers
```
Run these lines one at a time and look at what prints. That habit of checking each step before moving on matters more than anything else in this guide.

---

## Section 2 – Clean the data (the most important section)

Real survey exports are messy. This section fixes four problems.

### 2a. The column names are whole sentences
`"Overall, considering both the quality and cost, how would you rate the value of the Championship?"` is painful to type. `rename()` gives it a short name:
```r
rename(value = starts_with("Overall, considering both"))
```
The pattern is `new_name = old_name`. `starts_with()` matches the column by its first few words, so you don't have to type the whole question (or get the odd `&nbsp;` at the end exactly right).

> **Reusing next year:** if a question's wording changes, this is where the script breaks. The error will say something like *"Can't select columns that don't exist"*. Fix it by updating the words inside `starts_with("...")`.

### 2b. A lookup table for chart labels
`tribble()` builds a small table by hand, row by row. It pairs each short code name (`info_clear`) with a readable chart label ("Clear info before the event").

### 2c. Turning words into numbers
You can't average the word "Agree", so each answer becomes 1–5:
```r
likert_levels <- c("Strongly Disagree", "Disagree", "Neutral", "Agree", "Strongly Agree")
match("Agree", likert_levels)   # returns 4, because "Agree" is 4th in the list
```
`across()` does this to all 8 agree/disagree columns at once, and `.names = "{.col}_score"` makes new columns such as `info_clear_score` while leaving the originals alone.

Next, the script **groups** some answers:
- `factor(..., levels = ...)` sets the order categories appear in. Without it, R sorts alphabetically and "2 - 5 times" would come before "This was my first time".
- `case_when()` is a multi-step IF statement. Each line reads *"if this is true ~ use this value"*:
```r
nps_group = case_when(
  recommend >= 9 ~ "Promoter",
  recommend >= 7 ~ "Passive",
  TRUE           ~ "Detractor"     # TRUE = "everything else"
)
```
- **Why combine the age groups?** Only 5 people were aged 25–39. A percentage based on 5 people swings 20 points if one person changes their answer, so it's merged with 40–54 into "Under 55". **Rule of thumb: don't report a group with fewer than about 10–15 people on its own.**

### 2d. Cleaning the written answers
The export contains junk like `_x000D_` (a leftover line break) and `‚Äô` (an apostrophe that got garbled). `str_replace_all()` is find-and-replace. Answers like "N/a", "Idk" and "-" are changed to `NA` (R's word for *blank*) so they don't count as real comments.

The `non_answer` pattern is a **regular expression** (regex), a mini-language for describing text. You only need four symbols:

| Symbol | Meaning | Example |
|---|---|---|
| `\|` | OR | `"food\|lunch"` matches either word |
| `^` / `$` | start / end of the text | `"^no$"` matches *only* "no", not "nothing" |
| `?` | the previous character is optional | `"n/?a"` matches "na" and "n/a" |
| `\\b` | word edge | `"\\bson\\b"` matches "son" but not "season" |

---

## Section 3 – Key metrics

```r
kpis <- df %>% summarise(
  nps = round(100 * (mean(nps_group == "Promoter") - mean(nps_group == "Detractor"))),
  ...
)
```
**Trick worth learning:** `nps_group == "Promoter"` gives TRUE/FALSE for each person. R treats TRUE as 1 and FALSE as 0, so `mean()` of TRUE/FALSE values **is the percentage that are TRUE**. You'll see `mean(something >= 9)` all over the script; it means "% of people who scored 9 or more".

**Net Promoter Score (NPS)** = % Promoters (9–10) − % Detractors (0–6). It runs from −100 to +100. Anything above +50 is generally considered excellent, and your score is **+79**.

### Wide vs. long data (`pivot_longer`)
The survey arrives **wide**, with one column per statement. ggplot and `group_by` work best with **long** data, where one row is one person × one statement:

```
WIDE                                   LONG
id  info_clear  registration    →      id  item          score
1   5           4                      1   info_clear    5
                                       1   registration  4
```
After pivoting, `group_by(item)` calculates every statement in one go.

**"Top-2 box"** = % who chose Agree *or* Strongly Agree (`score >= 4`). It's the standard way to summarise agree/disagree questions on a slide.

---

## Section 4 – Cross-tabulations

A cross-tab answers the question *"does group A answer differently from group B?"*

The script writes a **function**, `segment_scores()`, because it runs the same summary twice (by experience, then by age). A function is a recipe you write once and reuse:
```r
segment_scores <- function(data, group_col) {
  data %>% group_by({{ group_col }}) %>% summarise(...)
}
segment_scores(df, events_played)
segment_scores(df, age_group)
```
The `{{ }}` (pronounced "curly-curly") tells dplyr: *"use whichever column I pass in."*

`table()` + `prop.table(..., margin = 1)` builds a classic count table and turns it into **row percentages**, so each row adds up to 100%.

### Is the difference real? (`kruskal.test`)
With 86 responses, some differences will happen by chance. The Kruskal-Wallis test returns a **p-value**:
- p < 0.05 → the difference is probably real
- p > 0.05 → it could easily be chance

In your data every p-value was above 0.05 (for example, satisfaction by age: p = 0.38). The age and experience differences are therefore **worth watching but not proven**, and the slides word them that way. Be honest about this when presenting.

---

## Section 5 – Key drivers

The question here is *"of all the things we asked about, which one moves overall satisfaction the most?"* For each statement, `cor(score, satisfaction, method = "spearman")` measures how closely the two rise together. 0 means no relationship and 1 means a perfect one. Spearman is used rather than the default because the scores are ranked categories, not precise measurements.

The chart plots **importance** (that correlation) against **performance** (% agree). The top-left corner, *important but scoring lower*, is where improvements pay off most. For you, that corner holds **"Felt like a premier championship."**

> Correlation is not causation. It shows what goes together, which is a strong hint about where to look, but it doesn't prove the cause.

---

## Section 6 – "Check all that apply" questions

The motivations question puts several answers in one cell: `"Enjoy a round of competitive golf; To play the golf course"`.
```r
separate_rows(reasons, sep = ";\\s*")
```
This splits that cell into **two rows** for the same person, which lets you `count()` each reason. Percentages are divided by the number of **people** in each group, not the number of answers, so they can add up to more than 100%. That's expected for multi-select questions.

---

## Section 7 – Thematic analysis of written comments

This is **keyword coding**, a fast and transparent first pass:

1. A **codebook** (a `tribble`) lists each theme with keywords: `"Food & hospitality" = "food|lunch|brownie|voucher|catered"`.
2. `crossing()` pairs **every comment with every theme**. 78 comments × 11 themes = 858 pairs.
3. `filter(str_detect(...))` keeps only the pairs where a keyword appears.
4. `distinct(respondent_id, theme)` makes sure a person who mentions "lunch" twice is counted once.

**Your job as the analyst (don't skip this):**
- Open `output/tables/quotes_suggestions_by_theme.csv` and **read the quotes in each theme**. Keywords make mistakes. For example, "information" contains the letters "format", which is why the pattern uses `\\bformat`.
- The script prints the comments that matched **no theme**. Read them and add keywords if a theme is missing.
- Adjust the codebook, re-run, and repeat until it looks right. Real qualitative researchers work the same way.

The improvement question and "additional comments" are combined, because people used both boxes for suggestions.

---

## Section 8 – Charts (ggplot2)

Every ggplot chart is built from the same layers, joined with `+`:
```r
ggplot(data, aes(x = pct, y = label, fill = response)) +   # 1. data + which column goes where
  geom_col() +                                              # 2. the shape (bars)
  scale_fill_manual(values = ...) +                          # 3. colours
  labs(title = "...") +                                      # 4. titles
  theme_oga                                                  # 5. overall look
```
- `aes()` ("aesthetics") maps **columns to visual properties**: x, y, colour, fill.
- `geom_col` = bars, `geom_point` = dots, `geom_tile` = heatmap squares, `geom_text` = labels.
- `theme_oga` is defined once and added to every chart so they look consistent.
- `fct_reorder(theme, people)` sorts the bars by size. Always sort bar charts. It makes them much easier to read.
- `save_chart()` is a small helper that saves each chart as a PNG at the right size for a slide.

**Easiest way to learn this section:** change one thing (a colour, a title, `size = 4` → `size = 6`), re-run just that chart, and see what changed.

---

## Section 9 – Adding slides to PowerPoint (officer)

```r
deck <- read_pptx(deck_file)                         # open the original
deck <- deck %>% add_chart_slide(title, chart, takeaway)
print(deck, target = "output/...with analysis.pptx")  # save as a NEW file
```
The original deck is **never overwritten**. `ph_location(left, top, width, height)` positions things in **inches** from the top-left corner of a 10 × 7.5 inch slide.

The takeaway sentences use `sprintf()` to insert numbers into text:
```r
sprintf("An NPS of %+d is exceptional", 79)   # → "An NPS of +79 is exceptional"
```
`%d` = whole number, `%+d` = with a + or − sign, `%.1f` = one decimal place, `%s` = text. Because the numbers come from the data, the sentences update automatically next year. **Two exceptions:** the "Why Players Enter" sentence and part of the "Room to Improve" sentence are fixed wording. Re-read those after re-running.

---

## Re-running this next year: checklist

1. Export the new survey to Excel.
2. Update `survey_file` (and `deck_file`) in Section 0.
3. Run the script **one section at a time** (highlight the lines and press Cmd+Enter). Read what prints after each section.
4. If Section 2 errors, a question's wording changed. Update the `starts_with("...")` text.
5. If a new answer option appears (for example a new age band), update the `factor(levels = ...)` or `case_when()` lines.
6. Read the theme quotes CSVs and adjust the keyword codebook.
7. Re-read the slide takeaway sentences and edit any fixed wording that no longer fits.

## When something goes wrong

| Error message says… | It usually means… |
|---|---|
| `could not find function "%>%"` | you didn't run the `library()` lines |
| `there is no package called 'xyz'` | run `install.packages("xyz")` once |
| `Can't select columns that don't exist` / `object 'x' not found` | a column name or question wording changed |
| `path does not exist` | the file path in Section 0 is wrong |
| A chart has `NA` as a category | an answer value didn't match your `levels` or `case_when` list |

**Tip:** paste the exact error message into a search engine (or ask Claude). Almost every R error has been asked about before.
