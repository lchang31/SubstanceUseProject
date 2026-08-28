# Substance Use Disorder Survey Analysis
# Generated for Qualtrics export: Substance Use Disorder_August 27, 2026_13.37.csv
# Analysis: ordinal repeated-measures Likert data

# ---- 1. Load data ----
file <- "Substance Use Disorder_August 27, 2026_13.37.csv"
dat_raw <- read.csv(file, stringsAsFactors = FALSE, check.names = FALSE)

qcols <- paste0("QID43_", 1:26)
item_labels <- c(
  "Female", "Male", "Under 30", "Over 65", "Non-English primary language",
  "Did not graduate high school", "No college degree", "Unemployed",
  "Food insecurity", "Unhoused", "No private transportation",
  "Lacks health insurance", "Frequent ED use", "Impoverished area",
  "Single/lives alone", "Married with kids", "Prior incarceration",
  "History of mental illness", "American Indian/Alaska Native", "Asian",
  "Black", "Hispanic/Latino", "Native Hawaiian/Pacific Islander", "White",
  "Prior trauma", "Religious"
)

likert_levels <- c(
  "Strongly disagree", "Somewhat disagree", "Neither agree nor disagree",
  "Somewhat agree", "Strongly agree"
)

# Qualtrics exports contain two metadata rows. Rather than assume row numbers,
# retain only rows containing at least one valid Likert response.
has_rating <- apply(dat_raw[qcols], 1, function(z) any(z %in% likert_levels, na.rm = TRUE))
dat <- dat_raw[has_rating, qcols, drop = FALSE]

# Convert Likert responses to ordered scores 1-5.
score_one <- function(x) match(x, likert_levels)
score <- as.data.frame(lapply(dat, score_one))
names(score) <- qcols
cat("Respondents with rating data:", nrow(score), "\n")
cat("Complete on all 26 items:", sum(complete.cases(score)), "\n")

# ---- 2. Domain definitions ----
domains <- list(
  Sex = c(1, 2),
  Age = c(3, 4),
  Language = 5,
  Education = c(6, 7),
  `Economic / material hardship` = c(8, 9, 14),
  Housing = 10,
  Transportation = 11,
  `Health insurance` = 12,
  `Family / social` = c(15, 16),
  `Race / ethnicity` = c(19, 20, 21, 22, 23, 24),
  `Other clinical/social risk factors` = c(13, 17, 18, 25),
  Religion = 26
)

item_domain <- rep(NA_character_, 26)
for (d in names(domains)) item_domain[domains[[d]]] <- d

# ---- 3. Descriptive results ----
desc_list <- lapply(seq_along(qcols), function(i) {
  x <- score[[qcols[i]]]
  rawx <- dat[[qcols[i]]]
  ok <- !is.na(x)
  tab <- table(factor(rawx[ok], levels = likert_levels))
  n <- sum(ok)
  data.frame(
    Domain = item_domain[i],
    Characteristic = item_labels[i],
    N = n,
    Mean = mean(x[ok]),
    SD = sd(x[ok]),
    Median = median(x[ok]),
    Q1 = as.numeric(quantile(x[ok], .25)),
    Q3 = as.numeric(quantile(x[ok], .75)),
    Disagree_n = tab[1] + tab[2],
    Disagree_pct = 100 * (tab[1] + tab[2]) / n,
    Neutral_n = tab[3],
    Neutral_pct = 100 * tab[3] / n,
    Agree_n = tab[4] + tab[5],
    Agree_pct = 100 * (tab[4] + tab[5]) / n,
    Strongly_disagree_n = tab[1],
    Somewhat_disagree_n = tab[2],
    Neither_n = tab[3],
    Somewhat_agree_n = tab[4],
    Strongly_agree_n = tab[5],
    stringsAsFactors = FALSE
  )
})
descriptive <- do.call(rbind, desc_list)

# ---- 4. Paired Wilcoxon helper + matched-pairs rank-biserial effect size ----
rank_biserial_paired <- function(a, b) {
  keep <- complete.cases(a, b)
  d <- a[keep] - b[keep]
  d <- d[d != 0]
  if (length(d) == 0) return(NA_real_)
  r <- rank(abs(d), ties.method = "average")
  wplus <- sum(r[d > 0])
  wminus <- sum(r[d < 0])
  (wplus - wminus) / (wplus + wminus)
}

wilcox_pair <- function(i, j) {
  a <- score[[qcols[i]]]
  b <- score[[qcols[j]]]
  keep <- complete.cases(a, b)
  wt <- suppressWarnings(wilcox.test(a[keep], b[keep], paired = TRUE,
                                     exact = FALSE, correct = FALSE))
  data.frame(
    Comparison = paste(item_labels[i], "vs", item_labels[j]),
    Item1 = item_labels[i], Item2 = item_labels[j],
    N_pairs = sum(keep),
    W = unname(wt$statistic),
    p_raw = wt$p.value,
    Rank_biserial_r = rank_biserial_paired(a, b),
    Median1 = median(a[keep]), Median2 = median(b[keep]),
    Mean1 = mean(a[keep]), Mean2 = mean(b[keep]),
    stringsAsFactors = FALSE
  )
}

# ---- 5. Omnibus/domain tests and Holm-corrected post-hoc tests ----
omnibus <- list()
pairwise <- list()

# Overall Friedman across all 26 characteristics (complete cases only)
cc_all <- score[complete.cases(score), , drop = FALSE]
ft_all <- friedman.test(as.matrix(cc_all))
k_all <- ncol(cc_all); n_all <- nrow(cc_all)
omnibus[[length(omnibus)+1]] <- data.frame(
  Domain = "All 26 characteristics", k_items = k_all, N_complete = n_all,
  Test = "Friedman", Statistic = unname(ft_all$statistic), df = unname(ft_all$parameter),
  p_value = ft_all$p.value,
  Kendalls_W = unname(ft_all$statistic) / (n_all * (k_all - 1)),
  stringsAsFactors = FALSE
)

for (d in names(domains)) {
  inds <- domains[[d]]
  if (length(inds) == 1) {
    omnibus[[length(omnibus)+1]] <- data.frame(
      Domain=d, k_items=1, N_complete=sum(!is.na(score[[qcols[inds]]])),
      Test="Descriptive only", Statistic=NA, df=NA, p_value=NA, Kendalls_W=NA
    )
  } else if (length(inds) == 2) {
    z <- wilcox_pair(inds[1], inds[2])
    z$Domain <- d
    z$p_holm_within_domain <- z$p_raw
    pairwise[[length(pairwise)+1]] <- z
    omnibus[[length(omnibus)+1]] <- data.frame(
      Domain=d, k_items=2, N_complete=z$N_pairs,
      Test="Wilcoxon signed-rank", Statistic=z$W, df=NA,
      p_value=z$p_raw, Kendalls_W=NA
    )
  } else {
    m <- score[qcols[inds]]
    m <- m[complete.cases(m), , drop=FALSE]
    ft <- friedman.test(as.matrix(m))
    k <- ncol(m); n <- nrow(m)
    omnibus[[length(omnibus)+1]] <- data.frame(
      Domain=d, k_items=k, N_complete=n,
      Test="Friedman", Statistic=unname(ft$statistic), df=unname(ft$parameter),
      p_value=ft$p.value,
      Kendalls_W=unname(ft$statistic)/(n*(k-1))
    )
    
    cmb <- combn(inds, 2)
    prs <- lapply(seq_len(ncol(cmb)), function(j) wilcox_pair(cmb[1,j], cmb[2,j]))
    pr <- do.call(rbind, prs)
    pr$Domain <- d
    pr$p_holm_within_domain <- p.adjust(pr$p_raw, method="holm")
    pairwise[[length(pairwise)+1]] <- pr
  }
}

domain_tests <- do.call(rbind, omnibus)
pairwise_tests <- do.call(rbind, pairwise)

# Reorder pairwise columns
pairwise_tests <- pairwise_tests[c(
  "Domain","Comparison","Item1","Item2","N_pairs","W","p_raw",
  "p_holm_within_domain","Rank_biserial_r","Median1","Median2","Mean1","Mean2"
)]

# ---- 6. Save tables ----
write.csv(descriptive, "descriptive_results_R.csv", row.names = FALSE)
write.csv(domain_tests, "domain_tests_R.csv", row.names = FALSE)
write.csv(pairwise_tests, "pairwise_tests_R.csv", row.names = FALSE)

# Publication-oriented compact table
publication_table <- descriptive[c("Domain","Characteristic","N","Median","Q1","Q3","Agree_pct")]
publication_table$Median_IQR <- paste0(publication_table$Median, " (",
                                       publication_table$Q1, "-", publication_table$Q3, ")")
publication_table$Agree_pct <- round(publication_table$Agree_pct, 1)
publication_table <- publication_table[c("Domain","Characteristic","N","Median_IQR","Agree_pct")]
write.csv(publication_table, "publication_descriptive_table_R.csv", row.names = FALSE)

cat("\nOverall/domain tests:\n")
print(domain_tests)
cat("\nPairwise tests with Holm correction:\n")
print(pairwise_tests)


## Graphs
# ============================================================
# 7. PAIRED COMPARISON GRAPHS
# ============================================================

library(ggplot2)
library(dplyr)
library(tidyr)

# Pastel palette
pastel_1 <- "#A8D8C8"
pastel_2 <- "#F4C2B8"
pastel_line <- "#B7B7B7"


# ------------------------------------------------------------
# Helper: create respondent-level paired slope plot
# ------------------------------------------------------------
make_paired_plot <- function(i, j, title_text) {
  
  plot_df <- data.frame(
    respondent = seq_len(nrow(score)),
    Item1 = score[[qcols[i]]],
    Item2 = score[[qcols[j]]]
  ) %>%
    filter(complete.cases(.))
  
  long_df <- plot_df %>%
    pivot_longer(
      cols = c(Item1, Item2),
      names_to = "Item",
      values_to = "Likert"
    ) %>%
    mutate(
      Item = factor(
        Item,
        levels = c("Item1", "Item2"),
        labels = c(item_labels[i], item_labels[j])
      )
    )
  
  # paired Wilcoxon statistics
  test_result <- wilcox_pair(i, j)
  
  subtitle_text <- paste0(
    "Paired Wilcoxon p = ",
    format.pval(test_result$p_raw, digits = 3, eps = 0.001),
    "; rank-biserial r = ",
    round(test_result$Rank_biserial_r, 2),
    "; n = ",
    test_result$N_pairs
  )
  
  p <- ggplot(
    long_df,
    aes(
      x = Item,
      y = Likert,
      group = respondent
    )
  ) +
    geom_line(
      color = pastel_line,
      alpha = 0.45,
      linewidth = 0.6
    ) +
    
    geom_point(
      aes(fill = Item),
      shape = 21,
      size = 3,
      color = "grey30"
    ) +
    
    scale_fill_manual(
      values = c(
        pastel_1,
        pastel_2
      )
    ) +
    
    scale_y_continuous(
      breaks = 1:5,
      limits = c(0.8, 5.2),
      labels = c(
        "Strongly disagree",
        "Somewhat disagree",
        "Neutral",
        "Somewhat agree",
        "Strongly agree"
      )
    ) +
    
    labs(
      title = title_text,
      subtitle = subtitle_text,
      x = NULL,
      y = "Likert response"
    ) +
    
    theme_minimal(base_size = 12) +
    
    theme(
      legend.position = "none",
      panel.grid.major.x = element_blank(),
      panel.grid.minor = element_blank(),
      plot.title = element_text(face = "bold")
    )
  
  return(p)
}


# ------------------------------------------------------------
# Create paired graphs
# ------------------------------------------------------------

p_sex <- make_paired_plot(
  1, 2,
  "Paired Comparison: Female vs Male"
)

p_age <- make_paired_plot(
  4, 3,
  "Paired Comparison: Over 65 vs Under 30"
)

p_education <- make_paired_plot(
  7, 6,
  "Paired Comparison: No College Degree vs Did Not Graduate High School"
)

p_family <- make_paired_plot(
  16, 15,
  "Paired Comparison: Married With Kids vs Single/Lives Alone"
)


# ------------------------------------------------------------
# PRINT GRAPHS TO RSTUDIO PLOTS WINDOW
# ------------------------------------------------------------

print(p_sex)
print(p_age)
print(p_education)
print(p_family)


# ------------------------------------------------------------
# SAVE INDIVIDUAL FIGURES
# ------------------------------------------------------------

ggsave(
  "paired_sex.png",
  plot = p_sex,
  width = 7,
  height = 6,
  dpi = 300
)

ggsave(
  "paired_age.png",
  plot = p_age,
  width = 7,
  height = 6,
  dpi = 300
)

ggsave(
  "paired_education.png",
  plot = p_education,
  width = 8,
  height = 6,
  dpi = 300
)

ggsave(
  "paired_family.png",
  plot = p_family,
  width = 8,
  height = 6,
  dpi = 300
)


# ============================================================
# 8. DIRECTION-OF-CHANGE GRAPHS
# ============================================================

direction_summary <- function(i, j, domain_name) {
  
  a <- score[[qcols[i]]]
  b <- score[[qcols[j]]]
  
  keep <- complete.cases(a, b)
  a <- a[keep]
  b <- b[keep]
  
  diff <- b - a
  
  data.frame(
    Domain = domain_name,
    Direction = c(
      paste0(item_labels[j], " lower"),
      "Same rating",
      paste0(item_labels[j], " higher")
    ),
    Count = c(
      sum(diff < 0),
      sum(diff == 0),
      sum(diff > 0)
    )
  ) %>%
    mutate(
      Percent = 100 * Count / sum(Count)
    )
}


direction_data <- bind_rows(
  
  direction_summary(
    1, 2,
    "Sex"
  ),
  
  direction_summary(
    4, 3,
    "Age"
  ),
  
  direction_summary(
    7, 6,
    "Education"
  ),
  
  direction_summary(
    16, 15,
    "Family / social"
  )
)


p_direction <- ggplot(
  direction_data,
  aes(
    x = Domain,
    y = Percent,
    fill = Direction
  )
) +
  
  geom_col(
    position = "stack",
    width = 0.7
  ) +
  
  geom_text(
    aes(
      label = ifelse(
        Percent >= 8,
        paste0(round(Percent, 1), "%"),
        ""
      )
    ),
    position = position_stack(vjust = 0.5),
    size = 3.5
  ) +
  
  scale_fill_manual(
    values = c(
      "#F4C2B8",
      "#D9D9D9",
      "#A8D8C8",
      "#F4C2B8",
      "#D9D9D9",
      "#A8D8C8",
      "#F4C2B8",
      "#D9D9D9",
      "#A8D8C8",
      "#F4C2B8",
      "#D9D9D9",
      "#A8D8C8"
    )
  ) +
  
  scale_y_continuous(
    limits = c(0, 100),
    labels = function(x) paste0(x, "%")
  ) +
  
  labs(
    title = "Direction of Within-Respondent Rating Differences",
    subtitle = "Percentage of respondents rating the paired characteristic lower, the same, or higher",
    x = NULL,
    y = "Respondents (%)",
    fill = "Direction"
  ) +
  
  theme_minimal(base_size = 12) +
  
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.major.x = element_blank(),
    legend.position = "bottom"
  )


print(p_direction)


ggsave(
  "paired_direction_summary.png",
  plot = p_direction,
  width = 9,
  height = 6,
  dpi = 300
)


# ============================================================
# 9. OPTIONAL: COMBINE FOUR PAIRED GRAPHS
# ============================================================

# Install once if needed:
# install.packages("patchwork")

if (requireNamespace("patchwork", quietly = TRUE)) {
  
  library(patchwork)
  
  combined_paired <-
    (p_sex | p_age) /
    (p_education | p_family)
  
  print(combined_paired)
  
  ggsave(
    "paired_comparisons_combined.png",
    plot = combined_paired,
    width = 13,
    height = 10,
    dpi = 300
  )
}

