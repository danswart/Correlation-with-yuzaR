# yuzaR YT video    https://www.youtube.com/watch?v=ffhQil7KhSo

# Load libraries

# library(vroom)
# library(shiny)
# library(bslib)
# library(tidyverse) # for "aes()"
# library(palmerpenguins)
# library(ggpmisc)
# library(ggExtra)
# library(PerformanceAnalytics)
# library(GGally)
# library(ggstatsplot)

# Load data locally
df1 <- vroom::vroom(file = "SCUC Snapshots 1995 to 2023-LONG.csv")


# Pivot wider for pairwise comparisons
dfw <- df1 |>
  tidyr::pivot_wider(
    id_cols = year, # Use 'year' as the unique identifier
    names_from = grouping, # Each unique value in 'grouping' becomes a new column
    values_from = value, # Fill those columns with values from 'value'
    values_fn = list(value = ~ .x[1]) # For duplicates, take the first value
  ) |>
  dplyr::arrange(year)


# chart.Correlation(iris[, 1:3])

PerformanceAnalytics::chart.Correlation(dfw[, 1:5])


# install.packages("GGally")

GGally::ggpairs(
  iris,
  columns = 1:3,
  ggplot2::aes(colour = Species),
  lower = list(continuous = "smooth"),
  upper = list(continuous = GGally::wrap("cor", method = "pearson"))
)


GGally::ggpairs(
  dfw,
  columns = c(
    "Average Years of Experience",
    "SAT-Mean Total Score",
    "Asian",
    "White",
    "Hispanic",
    "African American"
  ),
  # aes(colour = ),
  title = "GGally and ggpairs Demo",
  lower = list(continuous = "smooth"),
  upper = list(continuous = GGally::wrap("cor", method = "pearson"))
)


ggstatsplot::ggcorrmat(
  dfw,
  cor.vars = c(
    "Average Years of Experience",
    "Number of Students Per Teacher",
    "Asian",
    "White",
    "African American",
    "Hispanic"
  ),
  cor.vars.names = NULL,
  matrix.type = "upper",
  type = "parametric",
  tr = 0.2,
  partial = FALSE,
  digits = 2L,
  sig.level = 0.05,
  conf.level = 0.95,
  bf.prior = 0.707,
  p.adjust.method = "holm",
  pch = "cross",
  ggcorrplot.args = list(
    method = "square",
    outline.color = "black",
    pch.cex = 14
  ),
  package = "RColorBrewer",
  palette = "Dark2",
  colors = c("#E69F00", "white", "#009E73"),
  ggtheme = ggstatsplot::theme_ggstatsplot(),
  ggplot.component = NULL,
  title = "GGstatsplot Demo",
  subtitle = NULL,
  caption = NULL
)


# For two variables only

ggstatsplot::ggscatterstats(
  dfw,
  x = `Number of Students Per Teacher`,
  y = `SAT-Mean Total Score`,
  type = "parametric",
  conf.level = 0.95,
  bf.prior = 0.707,
  bf.message = TRUE,
  tr = 0.2,
  digits = 2L,
  results.subtitle = TRUE,
  label.var = NULL,
  label.expression = NULL,
  marginal = TRUE,
  point.args = list(size = 3, alpha = 0.4, stroke = 0),
  point.width.jitter = 0,
  point.height.jitter = 0,
  point.label.args = list(size = 3, max.overlaps = 1e+06),
  smooth.line.args = list(
    linewidth = 1.5,
    color = "blue",
    method = "lm",
    formula = y ~
      x
  ),
  xsidehistogram.args = list(fill = "#009E73", color = "black", na.rm = TRUE),
  ysidehistogram.args = list(fill = "#D55E00", color = "black", na.rm = TRUE),
  xlab = NULL,
  ylab = NULL,
  title = "ggstatsplot Demo",
  subtitle = NULL,
  caption = NULL,
  ggtheme = ggstatsplot::theme_ggstatsplot(),
  ggplot.component = NULL
)

#####  EXAMINE EACH COLUMN (using $)

# # See all column names first:
# base::names(df1) # or base::colnames(df)
#
# base::names(dfw) # or base::colnames(df)
#
#
# # Access individual columns by column name using $
#
# df1$grouping # Show all values in the 'grouping' column
#
# dfw$year # Show all values in the 'year' column
#
#
# #####  Examining Each Row (cannot use $)
# #####  The $ operator is for columns only.
# #####  For rows, use bracket notation:
#
# # Access a single row (returns a data frame with 1 row):
# df1[1, ] # First row, all columns
# df1[2, ] # Second row, all columns
# df1[10, ] # Tenth row, all columns
#
# # Access a specific cell (row, column):
# df1[1, 2] # Row 1, Column 2
# df1[30, "grouping"] # Row 5, column named "grouping"
#
# # Loop through ALL rows:
# for (i in 1:base::nrow(df1)) {
#   base::print(df1[i, ])
# }
#
#
# # Access a single row (returns a data frame with 1 row):
# dfw[1, ] # First row, all columns - USUALLY A HEADER
# dfw[2, ] # Second row, all columns
# dfw[10, ] # Tenth row, all columns
#
# # Access a specific cell (row, column):
# dfw[1, 2] # Row 1, Column 2
# dfw[5, 'Total Students in District'] # Row 5, column named "'Total Students in District'
#
# # Loop through all rows:
# for (i in 1:base::nrow(dfw)) {
#   base::print(dfw[i, ])
# }

# unique(df1$grouping)
#  [1] "Total Students in District"
#  [2] "Total Number of Schools"
#  [3] "Attendance Rate"
#  [4] "Completion Rate"
#  [5] "Annual Graduate Count"
#  [6] "Annual RHSP-DAP-FHSP-E-FHSP-DLA Graduate Count"
#  [7] "4-Year Longitudinal Graduation Rate"
#  [8] "5-Year Longitudinal Graduation Rate"
#  [9] "6-Year Longitudinal Graduation Rate"
# [10] "Annual Dropout Rate"
# [11] "Annual Dropout Rate Gr 9-12"
# [12] "Four-year Dropout Rate"
# [13] "Exit-Level Cumulative Pass Rate"
# [14] "Instructional"
# [15] "Central Administrative"
# [16] "Campus Administrative-School Leadership"
# [17] "Plant Services"
# [18] "Other Operating"
# [19] "Non-Operating"
# [20] "Total Expenditures"
# [21] "Total Instructional Expenditures"
# [22] "Total Instructional ExpendPer Pupil"
# [23] "Total Operating Expenditures"
# [24] "Total Operating Expend Per Pupil"
# [25] "Regular Education"
# [26] "Un-Allocated Expenditures"
# [27] "Special Education"
# [28] "Compensatory-Accelerated Education"
# [29] "Bilingual-ESL Education"
# [30] "Career and Technology Education"
# [31] "Gifted and Talented Education"
# [32] "Athletics-Related Activities"
# [33] "High School Allotment"
# [34] "Prekindergarten"
# [35] "Fund Balance-EOY"
# [36] "Fund Balance of Budget"
# [37] "Percent Tested"
# [38] "Percent At Or Above Criterion"
# [39] "SAT-Mean Total Score"
# [40] "ACT-Mean Composite Score"
# [41] "Number of Students Per Total Staff"
# [42] "Number of Students Per Teacher"
# [43] "Total Staff FTE"
# [44] "Total Teacher FTE"
# [45] "Average Central Administr Salary"
# [46] "Average School Administr Salary"
# [47] "Average Profess Support Staff Salary"
# [48] "Average Teacher Salary"
# [49] "Minority"
# [50] "School Administrative"
# [51] "Professional Support Staff"
# [52] "Teachers"
# [53] "Educational Aides"
# [54] "Auxiliary Staff"
# [55] "White"
# [56] "Hispanic"
# [57] "African American"
# [58] "American Indian"
# [59] "Asian"
# [60] "Pacific Islander"
# [61] "2 or More Races"
# [62] "Economically Disadvantaged"
# [63] "SDAA Met ARD"
# [64] "All Subjects"
# [65] "Reading-ELA"
# [66] "Writing"
# [67] "Mathematics"
# [68] "Science"
# [69] "Social Studies"
# [70] "English Language Learners (ELL)"
# [71] "Career and Technology Ed"
# [72] "Gifted and Talented Ed"
# [73] "State"
# [74] "Local and Other"
# [75] "Federal"
# [76] "Taxable Value Per Pupil"
# [77] "Locally Adopted Tax Rate"
# [78] "Total Revenue"
# [79] "Total Revenue Per Pupil"
# [80] "Total Operating Revenue"
# [81] "Total Other Revenue"
# [82] "Two or More Races"
# [83] "With 5 or Fewer Years Experience"
# [84] "Average Years of Experience"
# [85] "With Advanced Degrees"
# [86] "Teacher Turnover Rate"
# [87] "Compensatory Education"
# [88] "Other Education-Includes G and T"
