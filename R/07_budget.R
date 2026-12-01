# =============================================================
# Project 3 — Step 7: Allocate the $1,000,000 marketing budget
# Input : data/segments.rds, data/predictions.rds, output/segment_table.rds
# Output: output/segment_evidence.rds, output/budget_table.rds,
#         output/figures/budget_shares.png
# =============================================================

library(tidyverse)

segments <- readRDS("data/segments.rds") %>%
  left_join(select(readRDS("data/predictions.rds"), household_id, p_return),
            by = "household_id")
segment_table <- readRDS("output/segment_table.rds")

budget <- 1e6
chosen_cutoff <- 0.9     # from Step 6: p_return < 0.9 = flagged at risk

# ---- 1. Evidence per segment ---------------------------------
# quarter_value: what the household spent in an average 3-month period
#   of Jan-Sep (= monetary / 3). Used as the value at stake next quarter.
# expected_loss: quarter_value x (1 - predicted return probability),
#   i.e. revenue the model expects to lose if nothing changes.
# growth_gap: how far the segment's average spend is below the loyal
#   core's. A rough ceiling on how much more these customers COULD buy.
core_mean <- mean(segments$monetary[segments$segment == "Loyal high-value core"])

segment_evidence <- segments %>%
  mutate(quarter_value = monetary / 3,
         expected_loss = (1 - p_return) * quarter_value) %>%
  group_by(segment) %>%
  summarise(
    customers            = n(),
    predicted_return     = mean(p_return),
    observed_return      = mean(retained),
    mean_spend_9m        = mean(monetary),
    total_spend_9m       = sum(monetary),
    expected_loss        = sum(expected_loss),
    loss_per_customer    = expected_loss / customers,
    flagged_at_risk      = sum(p_return < chosen_cutoff),
    growth_gap_per_customer = pmax(core_mean - mean_spend_9m, 0),
    median_categories    = median(category_count),
    .groups = "drop"
  ) %>%
  mutate(
    pct_customers = customers / sum(customers),
    pct_revenue   = total_spend_9m / sum(total_spend_9m),
    pct_expected_loss = expected_loss / sum(expected_loss)
  )

segment_evidence %>% print(width = Inf)

# ---- 2. Allocation (strategy: maximize long-term value) -------
# Change these four numbers to test other strategies; they must sum to 1.
allocation_share <- c(
  "Loyal high-value core"     = 0.32,  # protect 83% of revenue, efficiently
  "Steady mid-value regulars" = 0.38,  # largest growth opportunity
  "Fading mid-value regulars" = 0.22,  # highest risk per valuable customer
  "Occasional light shoppers" = 0.08   # low-cost, automated contact only
)
stopifnot(isTRUE(all.equal(sum(allocation_share), 1)))

justification <- c(
  "Loyal high-value core" =
    "83% of revenue, so losing even part of their spending is costly; but 99% return anyway, so money buys protection, not extra returns. Spend less per customer than their size implies; no blanket discounts.",
  "Steady mid-value regulars" =
    "Second-largest group, 97% return, and they buy ~61 categories vs 115 for the core: about $1,700 of 9-month spend below the core. Biggest room to grow, so the largest (and most experimental) share.",
  "Fading mid-value regulars" =
    "Same value as steady regulars but spending fell in Jul-Sep; lowest return among valuable customers (91%) and the highest expected loss per customer, about 2x the other groups. Small group, so high spend per customer.",
  "Occasional light shoppers" =
    "15% of customers but 1% of revenue; 76% return. The model flags 70% of them, but each is worth little, so expensive outreach would not pay back. Keep cheap automated contact rather than zero."
)

action <- setNames(segment_table$marketing_action, segment_table$segment)

budget_table <- segment_evidence %>%
  mutate(
    allocation        = allocation_share[as.character(segment)] * budget,
    pct_budget        = allocation / budget,
    # intensity > 1: segment gets more than its share of customers
    intensity_index   = pct_budget / pct_customers,
    marketing_action  = action[as.character(segment)],
    justification     = justification[as.character(segment)]
  ) %>%
  select(segment, customers, pct_customers, predicted_return,
         mean_spend_9m, pct_revenue, loss_per_customer, pct_expected_loss,
         marketing_action, allocation, pct_budget, intensity_index,
         justification)

budget_table %>%
  select(segment, customers, predicted_return, pct_revenue,
         allocation, pct_budget, intensity_index) %>%
  bind_rows(tibble(segment = "Total", customers = sum(budget_table$customers),
                   allocation = sum(budget_table$allocation),
                   pct_budget = sum(budget_table$pct_budget)))

# ---- 3. Compare with simpler rules ---------------------------
# What would naive allocations have done?
alternatives <- segment_evidence %>%
  transmute(segment,
            equal_split        = 0.25,
            by_customers       = pct_customers,
            by_revenue         = pct_revenue,
            by_predicted_return = predicted_return * customers /
              sum(predicted_return * customers),
            by_expected_loss   = pct_expected_loss,
            our_plan           = allocation_share[as.character(segment)]) %>%
  mutate(across(-segment, ~ scales::dollar(.x * budget)))
alternatives

# ---- 4. Figure -----------------------------------------------
budget_plot <- budget_table %>%
  select(segment, `Customers` = pct_customers, `Revenue` = pct_revenue,
         `Expected loss` = pct_expected_loss, `Budget` = pct_budget) %>%
  pivot_longer(-segment, names_to = "measure", values_to = "share") %>%
  mutate(measure = factor(measure, levels = c("Customers", "Revenue",
                                              "Expected loss", "Budget"))) %>%
  ggplot(aes(share, fct_rev(segment), fill = measure)) +
  geom_col(position = position_dodge(width = 0.8), width = 0.75) +
  scale_x_continuous(labels = scales::percent) +
  scale_fill_manual(values = c("Customers" = "#bdbdbd", "Revenue" = "#6baed6",
                               "Expected loss" = "#fd8d3c", "Budget" = "#08519c")) +
  labs(title = "How the budget compares with each segment's size, value, and risk",
       x = "Share of total", y = NULL, fill = NULL) +
  theme_minimal() +
  theme(legend.position = "bottom")
budget_plot

# ---- 5. Save -------------------------------------------------
saveRDS(segment_evidence, "output/segment_evidence.rds")
saveRDS(budget_table,     "output/budget_table.rds")
saveRDS(alternatives,     "output/budget_alternatives.rds")
ggsave("output/figures/budget_shares.png", budget_plot, width = 9, height = 5, dpi = 150)
