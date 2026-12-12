# =============================================================================
# DMV Final Project - Seller life cycle on Olist
# Builds the seller-order table and runs the four core analyses.
# Uses the objects already in your Rmd: orders, order_items, order_reviews,
# sellers, customers (read with read.csv). Run chunk by chunk.
# =============================================================================
library(tidyverse)
library(lubridate)
library(scales)

# ---- 0. Dates as date-times (UTC avoids the daylight-saving NA problem) ----
orders <- orders %>%
  mutate(across(c(order_purchase_timestamp, order_approved_at,
                  order_delivered_carrier_date, order_delivered_customer_date,
                  order_estimated_delivery_date),
                ~ as.POSIXct(as.character(.x), format = "%Y-%m-%d %H:%M:%S", tz = "UTC")))

order_items <- order_items %>%
  mutate(shipping_limit_date = as.POSIXct(as.character(shipping_limit_date),
                                          format = "%Y-%m-%d %H:%M:%S", tz = "UTC"))

# ---- 1. One review per order (latest answer) --------------------------------
reviews_one <- order_reviews %>%
  mutate(review_answer_timestamp = as.POSIXct(as.character(review_answer_timestamp),
                                              format = "%Y-%m-%d %H:%M:%S", tz = "UTC")) %>%
  arrange(order_id, desc(review_answer_timestamp)) %>%
  distinct(order_id, .keep_all = TRUE) %>%
  select(order_id, review_score)

# ---- 2. SELLER-ORDER table: one row per seller per order ---------------------
# An order with 2 sellers becomes 2 rows (one per seller). Items are summed first.
seller_orders <- order_items %>%
  group_by(seller_id, order_id) %>%
  summarise(items          = n(),
            revenue        = sum(price),
            freight        = sum(freight_value),
            shipping_limit = max(shipping_limit_date),
            .groups = "drop") %>%
  left_join(orders %>% select(order_id, customer_id, order_status,
                              order_purchase_timestamp, order_delivered_carrier_date,
                              order_delivered_customer_date, order_estimated_delivery_date),
            by = "order_id")

stopifnot(nrow(seller_orders) == nrow(distinct(order_items, seller_id, order_id)))

# Order number per seller, computed on the FULL history (before filtering the window),
# so a seller who started in 2016 does not get "order 1" again in January 2017.
seller_orders <- seller_orders %>%
  arrange(seller_id, order_purchase_timestamp) %>%
  group_by(seller_id) %>%
  mutate(seller_order_no  = row_number(),
         seller_first_sale = min(order_purchase_timestamp),
         seller_last_sale  = max(order_purchase_timestamp)) %>%
  ungroup()

# Is the order shared with other sellers? (reviews can only be attributed if not)
sellers_per_order <- order_items %>% group_by(order_id) %>%
  summarise(n_sellers = n_distinct(seller_id), .groups = "drop")

seller_orders <- seller_orders %>%
  left_join(sellers_per_order, by = "order_id") %>%
  left_join(reviews_one, by = "order_id") %>%
  left_join(sellers %>% select(seller_id, seller_state), by = "seller_id") %>%
  left_join(customers %>% select(customer_id, customer_state), by = "customer_id") %>%
  mutate(
    single_seller   = n_sellers == 1,
    review_for_seller = if_else(single_seller, review_score, NA_real_),
    low_review      = review_for_seller <= 2,
    late_handover   = order_delivered_carrier_date > shipping_limit,
    late_delivery   = as_date(order_delivered_customer_date) > as_date(order_estimated_delivery_date),
    bad_carrier_date = order_delivered_carrier_date < order_purchase_timestamp,
    purchase_month  = floor_date(order_purchase_timestamp, "month"),
    order_no_band   = cut(seller_order_no, breaks = c(0, 5, 10, 20, 50, 100, Inf),
                          labels = c("1-5", "6-10", "11-20", "21-50", "51-100", "100+"))
  )

# Analysis window: Jan 2017 - Aug 2018
seller_orders_win <- seller_orders %>%
  filter(order_purchase_timestamp >= as.POSIXct("2017-01-01", tz = "UTC"),
         order_purchase_timestamp <  as.POSIXct("2018-09-01", tz = "UTC"))

# Delivered and with valid carrier date: used for handover/delivery analyses
seller_orders_del <- seller_orders_win %>%
  filter(order_status == "delivered", !is.na(order_delivered_carrier_date),
         !is.na(order_delivered_customer_date), !bad_carrier_date)

c(all = nrow(seller_orders), window = nrow(seller_orders_win), delivered = nrow(seller_orders_del))


# =============================================================================
# A. CONCENTRATION - how dependent is Olist on few sellers?
# =============================================================================
seller_revenue <- seller_orders_win %>%
  group_by(seller_id) %>%
  summarise(revenue = sum(revenue), orders = n(), .groups = "drop") %>%
  arrange(desc(revenue)) %>%
  mutate(rank = row_number(),
         share_sellers = rank / n(),
         cum_share_revenue = cumsum(revenue) / sum(revenue))

seller_revenue %>% summarise(
  sellers = n(),
  sellers_for_80pct = min(rank[cum_share_revenue >= 0.8]),
  top_1pct_share = sum(revenue[rank <= ceiling(0.01 * n())]) / sum(revenue),
  share_under_10_orders = mean(orders < 10)
)

# Gini coefficient of seller revenue (0 = equal, 1 = one seller has everything)
gini <- function(x) { x <- sort(x); n <- length(x); sum((2 * seq_len(n) - n - 1) * x) / (n * sum(x)) }
gini(seller_revenue$revenue)

ggplot(seller_revenue, aes(share_sellers, cum_share_revenue)) +
  geom_line(color = "#2A9D8F", linewidth = 1.2) +
  geom_abline(linetype = "dashed", color = "grey60") +
  scale_x_continuous(labels = percent) + scale_y_continuous(labels = percent) +
  labs(title = "Revenue concentration across sellers",
       subtitle = "Jan 2017 – Aug 2018; dashed line = equal distribution",
       x = "Share of sellers (largest first)", y = "Cumulative share of revenue") +
  theme_minimal(base_size = 14) +
  theme(plot.title = element_text(face = "bold", size = 18),
        plot.subtitle = element_text(color = "grey40", margin = margin(b = 12)),
        panel.grid.minor = element_blank())


# =============================================================================
# B. LEARNING CURVE - do sellers get better with experience?
# =============================================================================
# Fixed group: sellers with at least 50 orders, so every band has the same sellers
experienced <- seller_orders %>% count(seller_id) %>% filter(n >= 50) %>% pull(seller_id)

learning <- seller_orders_del %>%
  filter(seller_id %in% experienced) %>%
  group_by(order_no_band) %>%
  summarise(seller_orders = n(),
            late_handover = mean(late_handover),
            late_delivery = mean(late_delivery),
            low_review    = mean(low_review, na.rm = TRUE),
            .groups = "drop")
learning

learning %>%
  pivot_longer(c(late_handover, late_delivery, low_review), names_to = "measure") %>%
  ggplot(aes(order_no_band, value, color = measure, group = measure)) +
  geom_line(linewidth = 1.2) + geom_point(size = 2.5) +
  scale_color_manual(values = c(late_handover = "#2A9D8F", late_delivery = "#E76F51",
                                low_review = "#264653"),
                     labels = c("Late delivery", "Late handover", "1–2 star review"), name = NULL) +
  scale_y_continuous(labels = percent) +
  labs(title = "Do sellers improve with experience?",
       subtitle = "Sellers with 50+ orders; x = the seller's own order number",
       x = "Seller's order number", y = "Share of orders") +
  theme_minimal(base_size = 14) +
  theme(plot.title = element_text(face = "bold", size = 18),
        plot.subtitle = element_text(color = "grey40", margin = margin(b = 12)),
        panel.grid.minor = element_blank(), legend.position = "top")

# Calendar check: later orders also happen later in time. Compare within the same months.
learning_model <- glm(late_handover ~ log(seller_order_no) + factor(purchase_month),
                      data = seller_orders_del %>% filter(seller_id %in% experienced),
                      family = binomial)
summary(learning_model)$coefficients["log(seller_order_no)", ]


# =============================================================================
# C. EARLY WARNING - do problems in the first orders predict inactivity?
# =============================================================================
# Sellers who started before 2018 (so they had time to sell)
# "Inactive" = no sale from May 2018 onwards (test other cut-offs too)
cutoff <- as.POSIXct("2018-05-01", tz = "UTC")

seller_profile <- seller_orders %>%
  filter(seller_first_sale < as.POSIXct("2018-01-01", tz = "UTC")) %>%
  group_by(seller_id, seller_state) %>%
  summarise(first_sale = min(seller_first_sale),
            total_orders = n(),
            inactive = max(seller_last_sale) < cutoff,
            .groups = "drop")

first10 <- seller_orders %>%
  filter(seller_order_no <= 10, order_status == "delivered",
         !is.na(order_delivered_carrier_date), !bad_carrier_date) %>%
  group_by(seller_id) %>%
  summarise(first10_orders        = n(),
            first10_late_handover = mean(late_handover),
            first10_late_delivery = mean(late_delivery, na.rm = TRUE),
            first10_low_review    = mean(low_review, na.rm = TRUE),
            .groups = "drop")

early_warning <- seller_profile %>%
  inner_join(first10, by = "seller_id") %>%
  filter(first10_orders >= 5)

early_warning %>%
  group_by(inactive) %>%
  summarise(sellers = n(),
            late_handover_first10 = mean(first10_late_handover),
            late_delivery_first10 = mean(first10_late_delivery, na.rm = TRUE),
            low_review_first10    = mean(first10_low_review, na.rm = TRUE),
            .groups = "drop")

inactivity_model <- glm(inactive ~ first10_late_handover + first10_low_review + seller_state_grp,
                        data = early_warning %>%
                          mutate(seller_state_grp = fct_lump_n(seller_state, 5)),
                        family = binomial)
summary(inactivity_model)


# =============================================================================
# D. SUPPLY vs DEMAND - where are customers under-served by local sellers?
# =============================================================================
demand <- seller_orders_win %>% distinct(order_id, customer_state) %>%
  count(state = customer_state, name = "orders") %>% mutate(customer_share = orders / sum(orders))

supply <- seller_orders_win %>% distinct(seller_id, seller_state) %>%
  count(state = seller_state, name = "sellers") %>% mutate(seller_share = sellers / sum(sellers))

delivery_by_state <- seller_orders_del %>%
  filter(single_seller) %>%
  group_by(state = customer_state) %>%
  summarise(median_delivery_days = median(as.numeric(difftime(order_delivered_customer_date,
                                                              order_purchase_timestamp, units = "days"))),
            share_local_seller = mean(seller_state == customer_state),
            median_freight = median(freight),
            .groups = "drop")

supply_demand <- demand %>%
  left_join(supply, by = "state") %>%
  left_join(delivery_by_state, by = "state") %>%
  mutate(sellers = replace_na(sellers, 0), seller_share = replace_na(seller_share, 0),
         supply_demand_ratio = seller_share / customer_share) %>%
  arrange(desc(orders))
print(supply_demand, n = Inf)

cor(supply_demand$supply_demand_ratio, supply_demand$median_delivery_days,
    method = "spearman", use = "complete.obs")


# ---- Export for Tableau -----------------------------------------------------
dir.create("data/clean", recursive = TRUE, showWarnings = FALSE)
write_csv(seller_orders_win, "data/clean/seller_orders.csv")      # 1 row per seller x order
write_csv(seller_revenue,    "data/clean/seller_revenue.csv")     # 1 row per seller
write_csv(early_warning,     "data/clean/seller_early_warning.csv")
write_csv(supply_demand,     "data/clean/supply_demand_by_state.csv")
