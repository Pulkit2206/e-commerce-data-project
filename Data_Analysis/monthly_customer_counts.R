library(dplyr)

# Count each customer once per calendar month.
# Input: order-level data with user_id and order_datetime columns.
monthly_customer_counts <- function(orders) {
  required <- c("user_id", "order_datetime")
  if (!all(required %in% names(orders))) {
    stop("orders must contain user_id and order_datetime")
  }

  orders %>%
    dplyr::filter(!is.na(user_id), !is.na(order_datetime)) %>%
    dplyr::mutate(month = lubridate::floor_date(
      lubridate::ymd_hms(order_datetime), unit = "month"
    )) %>%
    dplyr::group_by(month) %>%
    dplyr::summarise(customers = dplyr::n_distinct(user_id), .groups = "drop")
}
