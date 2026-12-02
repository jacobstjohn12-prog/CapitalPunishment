# Is death-penalty opinion independent of race?

**Jacob St John**\
December 2, 2026

``` r
knitr::opts_chunk$set(echo = TRUE, message = FALSE, warning = FALSE,
                      fig.width = 7, fig.height = 4.3)
source(file = "fisherXY.R")
library(dplyr)
library(ggplot2)
library(knitr)
library(foreign)

GSS <- droplevels(read.dta(file = "GSS2016.dta"))

# Large sample. Only the two variables in the question are kept, so a
# person drops out only when race or cappun is missing.
most <- GSS %>%
  select(race, cappun) %>%
  na.omit()

# Smaller sample. The same two variables are still the ones in the table.
# The extra columns are kept only so that na.omit can drop anyone who
# missed one of them. gunlaw, tvhours, owngun, wordsum, and bigbang were
# asked of part of the 2016 sample, and bigbang was asked of 340 people.
long_vars <- c("sex", "race", "cappun", "degree", "relig", "gunlaw",
               "tvhours", "owngun", "age", "wordsum", "bible", "bigbang")
long <- GSS %>%
  select(all_of(long_vars)) %>%
  na.omit()

opinion_plot <- function(df, subtitle) {
  dd <- df %>%
    count(race, cappun, name = "count") %>%
    group_by(race) %>%
    mutate(percent = 100 * count / sum(count)) %>%
    ungroup()
  ggplot(dd, aes(x = race, y = percent, fill = cappun)) +
    geom_col(position = position_dodge(width = 0.72), width = 0.66) +
    geom_text(aes(label = sprintf("%.1f%%", percent)),
              position = position_dodge(width = 0.72),
              vjust = -0.35, size = 3.2) +
    scale_x_discrete(labels = c(white = "White", black = "Black", other = "Other")) +
    scale_fill_manual(values = c(favor = "#4C78A8", oppose = "#F58518"),
                      labels = c(favor = "Favor", oppose = "Oppose")) +
    scale_y_continuous(limits = c(0, 100), expand = expansion(mult = c(0, 0.02))) +
    labs(title = "Death-penalty opinion within each race group",
         subtitle = subtitle,
         x = "Race",
         y = "Percent of the race group",
         fill = "Death penalty") +
    theme_bw()
}
```

# Introduction

The file is the 2016 General Social Survey, the NORC cross-section of
adults in the United States. It has 2,867 respondents. The two variables
in the question are `race` and `cappun`. Race is recorded in three
groups: white, black, and other. Cappun is the death-penalty item: favor
or oppose the death penalty for persons convicted of murder. Everyone in
the file has a race code. Cappun is missing for 172 people, so the
comparison uses the 2,695 people who answered it. Those 172 are 4.9% of
the white respondents (103 of 2,100), 8.6% of the black respondents (42
of 490), and 9.7% of the other group (27 of 277).

The question is whether the death-penalty answer is independent of race.
Under independence, the percent who favor the death penalty is the same
for white, black, and other respondents. If that common percent fails,
the next question is which groups differ from which. The same two
variables are then tabulated a second time on a shorter list of people:
everyone who also answered sex, degree, religion, the gun-law item,
television hours, gun ownership, age, the vocabulary score, the Bible
item, and the big-bang item. Requiring all of those answers leaves 309
people. The second table is still race by death-penalty opinion. The
extra answers only decide who stays in it.

# Methods

This is a bivariate analysis of two categorical variables. Race has
three levels. Cappun has two, favor and oppose. Nothing is binned. The
data step is the choice of columns before `na.omit`. Keeping only race
and cappun leaves 2,695 rows. Keeping the twelve-column list leaves 309.
The loss is concentrated in items that were asked of a subset of the
ballots. After cappun, degree, and religion are required, 2,679 people
remain. Requiring the gun-law item leaves 1,742. Television hours, gun
ownership, and the vocabulary score then leave 821. The Bible item
leaves 816. The big-bang item was asked of 340 people, and requiring it
leaves 309.

The picture is a grouped bar chart. Each bar is the percent of that race
group giving that answer, so the two bars for a race add to 100. The
same scale, 0 to 100, is used for both samples. The numbers with the
picture are the counts, the percent within race (row percent), and the
percent within each death-penalty answer (column percent). The row
percent is the favor rate inside a race group, which is the rate the
question asks for. The column percent describes the race mix of the
favor group and of the oppose group.

The test on the full 3 by 2 table is Pearson's chi-square. The
hypotheses are

- H0: race and death-penalty opinion are independent. The probability of
  favoring the death penalty is the same for white, black, and other
  respondents.
- Ha: that probability is different for at least one race group.

Under H0 the statistic is compared with a chi-square distribution on
(3 - 1) x (2 - 1) = 2 degrees of freedom. The decision uses a 0.05
significance level. The follow-up, which group differs from which, is
Fisher's exact test on each pair of race groups. `fisherXY` walks
through every pair of levels and prints the 2 by 2 table, the p-value,
the odds ratio, and a 95% confidence interval. Cappun has one pair of
levels, so each call prints three tests: white against black, white
against other, and black against other. The odds ratio is the odds of
favoring the death penalty in the first race group divided by those odds
in the second.

Chi-square fits this table because both variables are categorical and
the expected count in every cell is above 5, in the large sample and in
the 309-person sample. Fisher is the right follow-up for a pair of
groups because it gives the odds ratio and the interval, and it stays
valid if a cell in a pair were small. Each respondent is one row. The
tests use the counts as they stand. The GSS is a complex sample with a
weight, and this report uses the unweighted counts, which is the
comparison set up in the supplied code.

# Results

## Descriptive Results

### Graphical Descriptive Results

The large sample is the 2,695 people with both race and cappun.
Independence would put the favor bars at the same height.

``` r
opinion_plot(most, "GSS 2016, 2,695 respondents who answered race and cappun")
```

![Percent favoring and opposing the death penalty, within race. GSS
2016, the 2,695 respondents who answered both
items.](FinalReport_files/figure-markdown/plot-most-1.png)

The favor bars are not level. The white favor bar is the tall one, a
little under two-thirds of that group. The black favor bar is the short
one, under half of that group, and the black oppose bar is taller than
the black favor bar. The other group sits between them, with favor still
the taller of its two bars. That ordering is the departure from the
null: equal favor rates would have made the three blue bars the same
height.

### Numerical Descriptive Results

``` r
tab_most <- xtabs(~ race + cappun, data = most)
tab_most
```

    ##        cappun
    ## race    favor oppose
    ##   white  1300    697
    ##   black   191    257
    ##   other   138    112

``` r
round(100 * prop.table(tab_most, 1), 1)
```

    ##        cappun
    ## race    favor oppose
    ##   white  65.1   34.9
    ##   black  42.6   57.4
    ##   other  55.2   44.8

``` r
round(100 * prop.table(tab_most, 2), 1)
```

    ##        cappun
    ## race    favor oppose
    ##   white  79.8   65.4
    ##   black  11.7   24.1
    ##   other   8.5   10.5

Of 1,997 white respondents, 1,300 favor the death penalty (65.1%) and
697 oppose it (34.9%). Of 448 black respondents, 191 favor it (42.6%)
and 257 oppose it (57.4%). Of 250 respondents in the other group, 138
favor it (55.2%) and 112 oppose it (44.8%). Across all 2,695 answers,
1,629 favor it (60.4%).

The gap in favor rates is 22.5 percentage points between white and black
respondents, 9.9 points between white respondents and the other group,
and 12.6 points between the other group and black respondents. White
respondents are 74.1% of this sample, 79.8% of the favor answers, and
65.4% of the oppose answers. Black respondents are 16.6% of the sample,
11.7% of the favor answers, and 24.1% of the oppose answers. The other
group is 9.3% of the sample and stays near that share in both answers
(8.5% of favor, 10.5% of oppose).

## Now with the longer variable list

Requiring a complete row on sex, race, cappun, degree, relig, gunlaw,
tvhours, owngun, age, wordsum, bible, and bigbang leaves 309 people. The
white favor rate in this slice is 65.1%, the same figure as in the large
sample. The black and other bars move up toward it, on much smaller
bases.

``` r
opinion_plot(long, "309 respondents with complete answers on the longer variable list")
```

![The same within-race percentages, restricted to the 309 respondents
with complete answers on the longer
list.](FinalReport_files/figure-markdown/plot-long-1.png)

The three favor bars are close: all of them sit a little above or a
little below 60. The white oppose bar is still the shorter white bar.
For black respondents and for the other group, favor is still ahead of
oppose, by a smaller margin than in the large sample. With 46 black
respondents and 28 in the other group, a few people move a bar by
several points. The picture is consistent with a small gap and
consistent with no gap.

``` r
tab_long <- xtabs(~ race + cappun, data = long)
tab_long
```

    ##        cappun
    ## race    favor oppose
    ##   white   153     82
    ##   black    27     19
    ##   other    16     12

``` r
round(100 * prop.table(tab_long, 1), 1)
```

    ##        cappun
    ## race    favor oppose
    ##   white  65.1   34.9
    ##   black  58.7   41.3
    ##   other  57.1   42.9

``` r
round(100 * prop.table(tab_long, 2), 1)
```

    ##        cappun
    ## race    favor oppose
    ##   white  78.1   72.6
    ##   black  13.8   16.8
    ##   other   8.2   10.6

White respondents: 153 of 235 favor (65.1%). Black respondents: 27 of 46
favor (58.7%). Other: 16 of 28 favor (57.1%). The slice overall is 196
of 309 in favor (63.4%). The white share of this slice is 76.1%. The
column split is close to that share in both answers, 78.1% of favor and
72.6% of oppose, because the within-race rates are close to each other.

## Inferential Results

For the 2,695-person table the null is a common favor rate for the three
race groups, and the alternative is that at least one group differs. The
chi-square test is on the whole table. The three Fisher tests then
separate the pairs.

``` r
chisq.test(tab_most)
```

    ## 
    ##  Pearson's Chi-squared test
    ## 
    ## data:  tab_most
    ## X-squared = 80.4, df = 2, p-value < 2.2e-16

``` r
round(chisq.test(tab_most)$expected, 1)
```

    ##        cappun
    ## race     favor oppose
    ##   white 1207.1  789.9
    ##   black  270.8  177.2
    ##   other  151.1   98.9

``` r
round(chisq.test(tab_most)$stdres, 2)
```

    ##        cappun
    ## race    favor oppose
    ##   white  8.35  -8.35
    ##   black -8.44   8.44
    ##   other -1.78   1.78

``` r
fisherXY(most$cappun, most$race, printAll = TRUE)
```

    ## 
    ## contingency table:
    ##         y
    ## x        white black other
    ##   favor   1300   191   138
    ##   oppose   697   257   112
    ## 
    ## ***All 2X2 tests****
    ## 
    ## [1] "favor"  "oppose"
    ## [1] "white" "black"
    ##         y
    ## x        white black
    ##   favor   1300   191
    ##   oppose   697   257
    ## 
    ##  Fisher's Exact Test for Count Data
    ## 
    ## data:  fTempTable
    ## p-value < 2.2e-16
    ## alternative hypothesis: true odds ratio is not equal to 1
    ## 95 percent confidence interval:
    ##  2.026182 3.110228
    ## sample estimates:
    ## odds ratio 
    ##   2.508637 
    ## 
    ## 
    ## [1] "favor"  "oppose"
    ## [1] "white" "other"
    ##         y
    ## x        white other
    ##   favor   1300   138
    ##   oppose   697   112
    ## 
    ##  Fisher's Exact Test for Count Data
    ## 
    ## data:  fTempTable
    ## p-value = 0.002607
    ## alternative hypothesis: true odds ratio is not equal to 1
    ## 95 percent confidence interval:
    ##  1.148878 1.990665
    ## sample estimates:
    ## odds ratio 
    ##   1.513507 
    ## 
    ## 
    ## [1] "favor"  "oppose"
    ## [1] "black" "other"
    ##         y
    ## x        black other
    ##   favor    191   138
    ##   oppose   257   112
    ## 
    ##  Fisher's Exact Test for Count Data
    ## 
    ## data:  fTempTable
    ## p-value = 0.001564
    ## alternative hypothesis: true odds ratio is not equal to 1
    ## 95 percent confidence interval:
    ##  0.4362024 0.8338638
    ## sample estimates:
    ## odds ratio 
    ##  0.6036291

The chi-square statistic is 80.4 on 2 degrees of freedom. Under a common
favor rate, a value this large is far into the tail: R reports the
p-value as less than 2.2 x 10\^-16. At the 0.05 level, reject H0.
Death-penalty opinion and race are associated in this sample.

The expected counts under independence are 1,207.1, 270.8, and 151.1 in
the favor row and 789.9, 177.2, and 98.9 in the oppose row. The smallest
is 98.9, so the chi-square approximation is on solid ground. The
standardized residuals show where the table departs from those expected
counts. The white favor cell is high, residual +8.35, and the black
favor cell is low, residual -8.44. The other group's favor residual is
-1.78, a smaller departure. The oppose residuals are the same numbers
with the sign flipped, because each race group has two cells that add to
a fixed count.

The Fisher tests name the pairs. White against black: odds ratio 2.51,
95% interval 2.03 to 3.11, p-value reported as less than 2.2 x 10\^-16.
The odds that a white respondent favors the death penalty are about two
and a half times the odds that a black respondent favors it, and the
interval lies entirely above 1. White against other: odds ratio 1.51,
interval 1.15 to 1.99, p = 0.0026. Black against other: odds ratio 0.60,
interval 0.44 to 0.83, p = 0.0016. That last ratio is below 1, so the
black favor odds are the lower of those two groups. All three intervals
exclude 1, and all three p-values are below 0.003. Splitting 0.05 across
the three pairs (0.05 / 3 = 0.017) still leaves each one under the
cutoff. Every pair differs.

## Longer list, 309 people

The hypotheses are the same statement, now about the 309 people who
answered the longer list.

``` r
chisq.test(tab_long)
```

    ## 
    ##  Pearson's Chi-squared test
    ## 
    ## data:  tab_long
    ## X-squared = 1.2063, df = 2, p-value = 0.5471

``` r
round(chisq.test(tab_long)$expected, 1)
```

    ##        cappun
    ## race    favor oppose
    ##   white 149.1   85.9
    ##   black  29.2   16.8
    ##   other  17.8   10.2

``` r
fisherXY(long$cappun, long$race, printAll = TRUE)
```

    ## 
    ## contingency table:
    ##         y
    ## x        white black other
    ##   favor    153    27    16
    ##   oppose    82    19    12
    ## 
    ## ***All 2X2 tests****
    ## 
    ## [1] "favor"  "oppose"
    ## [1] "white" "black"
    ##         y
    ## x        white black
    ##   favor    153    27
    ##   oppose    82    19
    ## 
    ##  Fisher's Exact Test for Count Data
    ## 
    ## data:  fTempTable
    ## p-value = 0.4065
    ## alternative hypothesis: true odds ratio is not equal to 1
    ## 95 percent confidence interval:
    ##  0.6473193 2.6173335
    ## sample estimates:
    ## odds ratio 
    ##    1.31167 
    ## 
    ## 
    ## [1] "favor"  "oppose"
    ## [1] "white" "other"
    ##         y
    ## x        white other
    ##   favor    153    16
    ##   oppose    82    12
    ## 
    ##  Fisher's Exact Test for Count Data
    ## 
    ## data:  fTempTable
    ## p-value = 0.4112
    ## alternative hypothesis: true odds ratio is not equal to 1
    ## 95 percent confidence interval:
    ##  0.5737771 3.3217008
    ## sample estimates:
    ## odds ratio 
    ##   1.397487 
    ## 
    ## 
    ## [1] "favor"  "oppose"
    ## [1] "black" "other"
    ##         y
    ## x        black other
    ##   favor     27    16
    ##   oppose    19    12
    ## 
    ##  Fisher's Exact Test for Count Data
    ## 
    ## data:  fTempTable
    ## p-value = 1
    ## alternative hypothesis: true odds ratio is not equal to 1
    ## 95 percent confidence interval:
    ##  0.3677138 3.0510591
    ## sample estimates:
    ## odds ratio 
    ##   1.064868

The chi-square statistic is 1.21 on 2 degrees of freedom, and the
p-value is 0.55. At the 0.05 level, do not reject H0. The expected
counts are 149.1, 29.2, and 17.8 in the favor row and 85.9, 16.8, and
10.2 in the oppose row. The smallest is 10.2, which is still above 5, so
the chi-square approximation is acceptable here too. It has little power
with 46 and 28 people in two of the groups.

The three Fisher intervals all contain 1. White against black: odds
ratio 1.31, interval 0.65 to 2.62, p = 0.41. White against other: odds
ratio 1.40, interval 0.57 to 3.32, p = 0.41. Black against other: odds
ratio 1.06, interval 0.37 to 3.05, p = 1. Equal odds are inside each
interval, and so is an odds ratio as large as the 2.5 from the full
sample. The 309-person table cannot separate those two descriptions.

# Discussion and Conclusion

In the sample that answers the question, the 2,695 people who were asked
race and the death penalty, the favor rate is 65.1% for white
respondents, 55.2% for the other group, and 42.6% for black respondents.
The chi-square test rejects a common rate, and each pair of groups
differs on its own Fisher test. The largest contrast is white against
black, an odds ratio of about 2.5. The other group falls between them
and is distinguishable from both.

The 172 people who left cappun blank are too few, and too evenly spread,
to build that gap. They are 103 white, 42 black, and 27 in the other
group. If every one of those 42 black respondents had favored the death
penalty, the black favor rate would be 233 of 490, or 47.6%. If every
one of the 103 white respondents had opposed it, the white favor rate
would be 1,300 of 2,100, or 61.9%. The white rate would still be the
higher one.

The 309-person table is the same cross-classification after most of the
file has been set aside. Gun-law opinion, television hours, gun
ownership, and the vocabulary score each remove on the order of a
thousand people, and the big-bang item removes everyone except the
ballot that carried it. What remains still has a white favor rate of
65.1%. The black rate is 58.7% on 46 people and the other rate is 57.1%
on 28 people. The chi-square p-value is 0.55, and each Fisher interval
runs from well below 1 to well above 1. That result belongs to this
short list. It is the large table that has the counts behind the three
rates.

Race and a survey answer about the death penalty are associated in the
2016 file. A person's race is fixed before the interview, and the
interview answer does not assign it. The table holds neither region, nor
politics, nor religion, nor age, nor contact with the courts fixed, and
any of those can sit inside the association. What the table supports is
the comparison that was asked: in this survey, the percent who favor the
death penalty for murder is highest among white respondents, lowest
among black respondents, and in between for the other group.
