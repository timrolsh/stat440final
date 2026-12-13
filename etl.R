library(tidyverse)
library(httr)
library(jsonlite)

coins = c("BTC", "ETH", "SOL", "XRP", "DOGE", "BNB")
month_start = as.numeric(as.POSIXct("2026-11-01 00:00:00", tz = "UTC"))
month_end = as.numeric(as.POSIXct("2026-12-01 00:00:00", tz = "UTC"))

# binance vision 1 minute spot klines/candles
binance_cols = c("open_time", "open", "high", "low", "close", "volume", "close_time", "quote_volume", "n_trades", "taker_base_volume", "taker_quote_volume", "ignore")

binance_1m = tibble()
for (symbol in coins) {
  url = paste0("https://data.binance.vision/data/spot/monthly/klines/", symbol, "USDT/1m/", symbol, "USDT-1m-2026-11.zip")
  coin_data = read_csv(url, col_names = binance_cols, show_col_types = FALSE) |>
    mutate(coin = symbol)
  binance_1m = bind_rows(binance_1m, coin_data)
}

# 15-min up and down crypto market on Polymarket
window_starts = seq(month_start, month_end - 900, by = 900)

slug_grid = tibble(coin = rep(coins, each = length(window_starts)), start = rep(window_starts, times = length(coins))) |>
  mutate(slug = paste0(str_to_lower(coin), "-updown-15m-", start))

all_slugs = slug_grid$slug
polymarket_raw = tibble()
for (i in seq(1, length(all_slugs), by = 50)) {
  batch = all_slugs[i:min(i + 49, length(all_slugs))]
  url = paste0("https://gamma-api.polymarket.com/events?limit=50&", paste0("slug=", batch, collapse = "&"))
  events = GET(url) |>
    content(as = "text", encoding = "UTF-8") |>
    fromJSON(flatten = TRUE)
  if (length(events) == 0) {
    next
  }

  # each event has one market; its first outcome price is "1" if Up won
  outcome_prices = c()
  for (market in events$markets) {
    outcome_prices = c(outcome_prices, market$outcomePrices[1])
  }

  batch_data = tibble(
    slug = events$slug,
    volume = events$volume,
    outcome_prices = outcome_prices
  )
  polymarket_raw = bind_rows(polymarket_raw, batch_data)
}

# binance: microseconds -> seconds -> map to polymarket 15-minute window id
candles_15m = binance_1m |>
  mutate(
    seconds = open_time %/% 1e6,
    start = (seconds %/% 900) * 900
  ) |>
  arrange(coin, seconds) |>
  group_by(coin, start) |>
  # each window has 15 one-minute rows: the close of minute 5, 10 and 14 is 10, 5 and 1 minutes before the window closes
  summarize(
    open = open[1],
    high = max(high),
    low = min(low),
    price_10_before = close[5],
    price_5_before = close[10],
    price_1_before = close[14],
    close = close[n()],
    quote_volume = sum(quote_volume),
    .groups = "drop"
  )

# polymarket: pull coin, window start and winner out of the raw text fields
polymarket = polymarket_raw |>
  mutate(
    coin = str_to_upper(str_extract(slug, "^[a-z]+")),
    start = as.numeric(str_extract(slug, "[0-9]+$")),
    pm_winner = if_else(str_detect(outcome_prices, '^\\["1"'), "Up", "Down"),
    volume = if_else(is.na(volume), 0, volume)
  ) |>
  select(coin, start, pm_winner, volume)

# join on (coin, start) so each market has the binance prices from its window
markets = inner_join(polymarket, candles_15m, by = c("coin", "start")) |>
  mutate(
    hour_utc = (start %% 86400) %/% 3600,
    day = as.Date(as.POSIXct(start, tz = "UTC"))
  ) |>
  select(coin, start, day, hour_utc, pm_winner, binance_open = open, price_10_before, price_5_before, price_1_before, binance_close = close, volume) |>
  arrange(coin, start)

# save to disk
dir.create("app/data", recursive = TRUE, showWarnings = FALSE)
write_csv(candles_15m, "app/data/candles_15m.csv")
write_csv(markets, "app/data/markets.csv")

print(paste("Binance 1m rows:", nrow(binance_1m)))
print(paste("Binance 15m windows:", nrow(candles_15m)))
print(paste("Polymarket markets:", nrow(polymarket), "of", nrow(slug_grid), "slugs"))
print(paste("Joined markets:", nrow(markets)))
