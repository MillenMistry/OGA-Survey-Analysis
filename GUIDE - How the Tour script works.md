# A Beginner's Guide to `tour_survey_analysis.R`

**Read the Championship guide first** (`GUIDE - How the survey script works.md`). The Tour script is built on the same skeleton, with the same section numbers, the same helper functions and the same chart style. This guide covers only **what's different and new**, plus a few lessons this dataset teaches especially well.

> **Lesson #1 of reusing code:** two different surveys, one structure. When you write next year's script for any survey, copy one of these files and change Sections 0, 2 and 7 first. Sections 3–8 mostly keep working because they rely on the short column names you create in Section 2, not the original question wording.

---

## Section 0 – Settings: what changed

Only three things: `survey_file`, `deck_file`, and `output_dir <- "output_tour"`. Results go into their own folder, so the Championship outputs are never overwritten. **Always give each analysis its own output folder.**

---

## Section 2 – Cleaning: three new lessons

### Lesson A: when two questions disagree, pick one and write down why
The Tour export has **two** "how many events" questions:
- *"How many OGA championships/events have you participated in…"*
- *"How many times have you participated in any OGA events…"*

A quick cross-tab, `table(raw[[2]], raw[[3]])`, showed that 22 people said "More than 5 times" on one and "This is the first time" on the other. Both can't be true. The script keeps the first one, because that's the one your deck charts as "OGA Tour events", and drops the other:
```r
select(-`Additional comments`, -events_any)
```
The **comment right below it in the code** explains the decision. When you make a judgment call in code, leave a note so future-you knows why.

### Lesson B: "N/A" answers become blanks automatically
The skill-shot and skins questions include *"N/A (did not take part)"*. Because that phrase isn't in `likert_levels`, `match()` returns `NA` for it:
```r
match("N/A (did not take part)", likert_levels)   # NA
```
That's exactly what you want: people who didn't play the skins game shouldn't count as disagreeing with it. Later, `filter(!is.na(score))` leaves them out of the percentages. Sometimes the simplest code handles an edge case for free, but **check that it did**: the `n` column in `agreement_summary.csv` shows 91 people for skins rather than 98.

### Lesson C: merge small groups and say so
Only 3 people were first-timers and 7 had played once, so they become one group, **"1 event" (n=10)**. Only 5 people were under 40, so they join 40–54 as **"Under 55"**. This is the same rule as before: groups smaller than about 10–15 give jumpy percentages.

### Yes/No questions → TRUE/FALSE
```r
winter_yes = winter == "Yes"
```
This creates a TRUE/FALSE column. As in the Championship guide, `mean(winter_yes)` then gives the **% who said yes** directly.

---

## Section 4 – Cross-tabs: when a difference *is* real

In the Championship survey, every p-value was above 0.05, so none of the group differences were proven. The Tour data has two clear ones:

| Test | p-value | Plain English |
|---|---|---|
| Points importance by events played | 0.0000002 | Without question, regulars care far more about Tour points |
| Winter interest by age (`chisq.test`) | 0.013 | Younger players are clearly keener on a winter series |
| Satisfaction by events played or age | 0.26 / 0.66 | No real difference, could easily be chance |

`chisq.test()` (chi-squared) is the test for **two categorical questions**, like age group × yes/no. `kruskal.test()` is for **a category × a 0–10 score**. The warning *"Chi-squared approximation may be incorrect"* means some cells have small counts. It's a caution, not an error.

How to read `2.026e-07`: that's scientific notation for 0.0000002026. The `e-07` means "move the decimal point 7 places left."

---

## Section 5 – Drivers: choosing what to leave out

```r
filter(!is.na(score), item != "points_matter")
```
*"Earning points matters to me"* describes the **player's attitude**, not the **quality of the event**, so it doesn't belong in a "what drives satisfaction" chart. `!=` means "is not equal to." Deciding what to leave out matters as much as the code that does the calculation.

---

## Section 6 – A helper function for any "check all that apply" question

The Championship script split the motivations question inline. The Tour survey has **two** multi-select questions (reasons and new formats), so the code became a reusable function:
```r
multi_select_pct <- function(data, col, group_col) { ... }

multi_select_pct(df, reasons, exp_group)   # reasons, by experience
multi_select_pct(df, formats, age_group)   # formats, by age
```
**Rule of thumb:** if you copy and paste the same block of code twice, turn it into a function. You fix bugs in one place, and the code reads like a sentence.

There's a small trick for "overall" numbers with a function that expects a group: give everyone the same group.
```r
multi_select_pct(mutate(df, all = "All"), formats, all)
```

`str_detect(df$formats, "Scramble|Shamble|Foursome")` returns TRUE for anyone who ticked at least one new format, and `mean()` of that gives the **52% open to a new format**.

---

## Section 7 – Themes: a different survey needs a different codebook

The codebook pattern is identical, but the **keywords are completely new**. Tour players talk about payouts, pro-shop credit, shotgun starts, weekends and pace of play, which rarely came up in the Championship comments. That's why the codebook isn't reused: **the themes come from reading the comments, not from a template.**

Two keyword traps this dataset caught, both worth remembering:
- `"tent"` (for "a tent and starter table") also matched "consis**tent**". The fix is `"\\btent\\b"`, where `\\b` means the word has to stand alone.
- `"couldn't fill"` was meant for "couldn't register, field full" but matched a comment about Tour points. It was removed.

You only find these by **reading the quotes CSV** after every run.

---

## Section 8 – Charts: new chart types

- **`facet_wrap(~ split, scales = "free_x")`** draws small side-by-side panels, one per value of `split`. It shows "By events played" and "By age" in one image (`04_nps_by_group`, `08_winter_interest`). `scales = "free_x"` lets each panel have its own x-axis categories.
- **`make_heatmap()`** is the heatmap code from the Championship script turned into a function, since this script draws it twice. The `group_sizes` argument adds "(n=…)" to each column header.
- **`position_stack(vjust = 0.5)`** puts labels in the **middle** of each stacked segment (the points chart).

---

## Section 9 – PowerPoint: a bug worth learning from

The first version of `add_chart_slide()` worked out the picture's width from its height, assuming every chart was 10 × 5.4 inches. The scorecard (10 × 3) and the points chart (10 × 4) came out **squashed**. The fix: every chart is saved 10 inches wide, so on the slide each is 9 inches wide and its height is 0.9 × the saved height:

| Saved as | `img_h` on slide |
|---|---|
| 10 × 5.4 (default) | 4.86 (default) |
| 10 × 4 | 3.6 |
| 10 × 3 | 2.7 |

**If you change a chart's `height =` in `save_chart()`, change its `img_h` too.** This kind of bug produces no error message. You only spot it by looking at the output.

The takeaway sentences pull numbers from the data with `sprintf()`, as before. The "Top asks" sentence on the last slide is fully automatic: it takes the three biggest non-praise themes with `slice_head(n = 3)`.

---

## Section 10 – Bonus: `redraw_count_chart()`

Your original deck's registration chart has the "47" **inside** the bar, the same issue as the staff chart in the Championship deck. This function re-draws any simple count chart in the deck's style with every label **above** its bar:
```r
redraw_count_chart(raw, `Registration was easy to complete.`, likert_levels,
                   title = "On average, registration was easy to complete.",
                   x_title = "Registration was easy to complete.",
                   file_name = "registration_labels_on_top")
```
To redo another chart, call it again with a different column and titles. Backticks (`` ` ``) let you use a column name that contains spaces and punctuation.

---

## Next-year checklist (same as before, plus two)

1. Update the paths in Section 0.
2. Run section by section. Fix any `starts_with("...")` in Section 2 whose question wording changed.
3. Re-check whether both "how many events" questions are still there and still disagree.
4. Re-check group sizes (`table(df$exp_group)`, `table(df$age_group)`) and merge again if any group is under ~10–15.
5. Read the quotes CSVs and update the codebook.
6. Open the new deck and **look at every new slide** for squashed images and out-of-date wording.
