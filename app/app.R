library(shiny)
library(tidyverse)
library(DT)
library(maps)

markets = read_csv("data/markets.csv", show_col_types = FALSE)
candles = read_csv("data/candles_15m.csv", show_col_types = FALSE) |>
  mutate(day = as.Date(as.POSIXct(start, tz = "UTC")))

coins = c("BTC", "ETH", "SOL", "XRP", "DOGE", "BNB")
coin_names = c(BTC = "Bitcoin", ETH = "Ethereum", SOL = "Solana", XRP = "XRP", DOGE = "Dogecoin", BNB = "BNB")
coin_colors = c(BTC = "#E69F00", ETH = "#0072B2", SOL = "#CC79A7", XRP = "#000000", DOGE = "#009E73", BNB = "#D55E00")

# polymarket trading restrictions, from docs.polymarket.com/api-reference/geoblock
status_levels = c("Blocked (OFAC sanctions)", "Close-only (website + API)", "Close-only (website only)", "Partly restricted", "Open")
country_status = tibble(
  region = c(
    "Iran", "Syria", "Cuba", "North Korea",
    "Argentina", "Australia", "Belarus", "Belgium", "Burundi", "Brazil", "Central African Republic", "Democratic Republic of the Congo", "Ethiopia",
    "France", "Germany", "Iraq", "Italy", "Lebanon", "Libya", "Myanmar", "New Zealand", "Nicaragua", "Poland", "Russia", "Singapore", "Somalia",
    "Slovakia", "Slovenia", "South Sudan", "Sudan", "Taiwan", "Thailand", "UK", "USA", "Venezuela", "Yemen", "Zimbabwe",
    "Ireland", "Japan", "Malta", "Netherlands", "South Korea",
    "Canada", "Ukraine"
  ),
  status = c(
    rep("Blocked (OFAC sanctions)", 4),
    rep("Close-only (website + API)", 33),
    rep("Close-only (website only)", 5),
    rep("Partly restricted", 2)
  )
)

world = map_data("world") |>
  filter(region != "Antarctica") |>
  left_join(country_status, by = "region") |>
  mutate(status = factor(if_else(is.na(status), "Open", status), levels = status_levels))

status_colors = c(
  "Blocked (OFAC sanctions)" = "#8B0000",
  "Close-only (website + API)" = "#E07B7B",
  "Close-only (website only)" = "#F2C49B",
  "Partly restricted" = "#F5E6A8",
  "Open" = "#D9E8D2"
)

# financial hubs and their utc offset in november
hubs = tibble(
  hub = c("New York", "Sao Paulo", "London", "Frankfurt", "Dubai", "Singapore", "Hong Kong", "Tokyo", "Seoul", "Sydney"),
  lat = c(40.71, -23.55, 51.51, 50.11, 25.20, 1.35, 22.32, 35.68, 37.57, -33.87),
  long = c(-74.01, -46.63, -0.13, 8.68, 55.27, 103.82, 114.17, 139.69, 126.98, 151.21),
  utc_offset = c(-5, -3, 0, 1, 4, 8, 8, 9, 9, 11),
  status = c(
    "Close-only (website + API)", "Close-only (website + API)", "Close-only (website + API)", "Close-only (website + API)", "Open",
    "Close-only (website + API)", "Open", "Close-only (website only)", "Close-only (website only)", "Close-only (website + API)"
  )
)

checkpoint_levels = c("At start", "10 min before", "5 min before", "1 min before")

ui = fluidPage(
  titlePanel("Crypto Pricing Analysis, November 2026"),

  sidebarLayout(
    sidebarPanel(
      width = 3,
      checkboxGroupInput("coins", "Coins", choices = coins, selected = coins, inline = TRUE),
      dateRangeInput("dates", "Dates (UTC)", start = "2026-11-01", end = "2026-11-30", min = "2026-11-01", max = "2026-11-30"),
      selectInput("interval", "Candle size (price chart)", choices = c("15 minutes" = 900, "1 hour" = 3600, "4 hours" = 14400, "1 day" = 86400), selected = 3600),
      radioButtons("source", "Volume source (map)", choices = c("Binance spot" = "binance", "Polymarket 15-min markets" = "polymarket")),
      hr(),
      p("Sources: Binance Vision 1-minute klines; Polymarket Gamma API 15-minute Up/Down markets.", style = "font-size: 85%; color: #666;")
    ),

    mainPanel(
      width = 9,
      tabsetPanel(
        tabPanel(
          "Tables",
          br(),
          h4("How each coin did"),
          textInput("search", "Search coins", placeholder = "e.g. sol, bitcoin"),
          DTOutput("coin_table"),
          br(),
          h4("Volume by hour of day"),
          DTOutput("hour_table")
        ),

        tabPanel(
          "Visualizations",
          br(),
          h4("Price, indexed to 100 at the start of the selected dates"),
          plotOutput("price_plot", height = "380px"),
          strong(textOutput("price_summary")),
          br(), br(),
          h4("How early does Binance spot reveal the Polymarket winner?"),
          p("Guess Up if the Binance price is at or above the window's opening price, Down otherwise, and check against the market's result."),
          plotOutput("convergence_plot", height = "380px"),
          strong(textOutput("convergence_summary"))
        ),

        tabPanel(
          "Map",
          br(),
          h4("Who is at work when the volume happens?"),
          p("Bubble = share of the selected volume that trades during each hub's local 9:00 to 17:00. ", "Country color = Polymarket's trading restrictions."),
          plotOutput("hub_map", height = "440px"),
          strong(textOutput("map_summary"))
        )
      )
    )
  )
)

server = function(input, output, session) {

  # binance 15 min candles for the selected coins and dates
  sel_candles = reactive({
    req(input$coins, input$dates)
    candles |>
      filter(coin %in% input$coins, day >= input$dates[1], day <= input$dates[2])
  })

  # polymarket markets for the selected coins and dates
  sel_markets = reactive({
    req(input$coins, input$dates)
    markets |>
      filter(coin %in% input$coins, day >= input$dates[1], day <= input$dates[2])
  })

  # one row per coin: binance price stats + polymarket market stats
  coin_stats = reactive({
    price_stats = sel_candles() |>
      arrange(coin, start) |>
      group_by(coin) |>
      summarize(
        start_price = round(open[1], 4),
        end_price = round(close[n()], 4),
        change_pct = round((end_price / start_price - 1) * 100, 1),
        high = round(max(high), 4),
        low = round(min(low), 4),
        binance_musd = round(sum(quote_volume) / 1e6, 1)
      )
    pm_stats = sel_markets() |>
      group_by(coin) |>
      summarize(
        markets = n(),
        up_pct = round(mean(pm_winner == "Up") * 100, 1),
        polymarket_musd = round(sum(volume) / 1e6, 2)
      )
    left_join(price_stats, pm_stats, by = "coin") |>
      mutate(pm_per_binance_bps = round(polymarket_musd / binance_musd * 1e4, 1)) |>
      arrange(change_pct)
  })

  # share of each hour's volume, one table per source
  binance_hours = reactive({
    sel_candles() |>
      mutate(hour = (start %% 86400) %/% 3600) |>
      group_by(hour) |>
      summarize(vol = sum(quote_volume)) |>
      mutate(share = vol / sum(vol) * 100)
  })

  pm_hours = reactive({
    sel_markets() |>
      group_by(hour = hour_utc) |>
      summarize(vol = sum(volume)) |>
      mutate(share = vol / sum(vol) * 100)
  })

  # tables tab
  output$coin_table = renderDT({
    d = coin_stats()
    if (input$search != "") {
      d = d |>
        filter(str_detect(str_to_lower(paste(coin, coin_names[coin])), fixed(str_to_lower(input$search))))
    }
    d |>
      rename(
        Coin = coin,
        `Start price` = start_price,
        `End price` = end_price,
        `Change %` = change_pct,
        High = high,
        Low = low,
        `Binance volume ($M)` = binance_musd,
        `Polymarket markets` = markets,
        `Up won %` = up_pct,
        `Polymarket volume ($M)` = polymarket_musd,
        `Polymarket per Binance (bps)` = pm_per_binance_bps
      )
  }, rownames = FALSE, options = list(dom = "t", pageLength = 6, scrollX = TRUE))

  output$hour_table = renderDT({
    inner_join(binance_hours(), pm_hours(), by = "hour", suffix = c("_binance", "_pm")) |>
      mutate(
        new_york = paste0((hour - 5) %% 24, ":00"),
        hour = paste0(hour, ":00"),
        vol_binance = round(vol_binance / 1e6, 1),
        share_binance = round(share_binance, 1),
        vol_pm = round(vol_pm / 1e3, 1),
        share_pm = round(share_pm, 1)
      ) |>
      select(
        `Hour (UTC)` = hour,
        `New York time` = new_york,
        `Binance volume ($M)` = vol_binance,
        `Binance share %` = share_binance,
        `Polymarket volume ($K)` = vol_pm,
        `Polymarket share %` = share_pm
      )
  }, rownames = FALSE, options = list(pageLength = 24, scrollX = TRUE))

  # visualizations tab
  output$price_plot = renderPlot({
    interval = as.numeric(input$interval)
    d = sel_candles() |>
      mutate(bucket = (start %/% interval) * interval) |>
      group_by(coin, bucket) |>
      summarize(open = open[1], close = close[n()], .groups = "drop") |>
      group_by(coin) |>
      mutate(index = close / open[1] * 100) |>
      ungroup() |>
      mutate(time = as.POSIXct(bucket, tz = "UTC"))
    ggplot(d, aes(x = time, y = index, color = coin)) +
      geom_line(linewidth = 0.7) +
      scale_color_manual(values = coin_colors) +
      labs(x = NULL, y = "Price index (start = 100)", color = "Coin") +
      theme_minimal(base_size = 14)
  })

  output$price_summary = renderText({
    s = coin_stats()
    best = s |> slice_max(change_pct, n = 1)
    worst = s |> slice_min(change_pct, n = 1)
    n_down = sum(s$change_pct < 0)
    paste0(
      "From ", format(input$dates[1], "%b %d"), " to ", format(input$dates[2], "%b %d"),
      ", the best performer was ", best$coin[1], " (", best$change_pct[1], "%) and the worst was ",
      worst$coin[1], " (", worst$change_pct[1], "%). ",
      n_down, " of ", nrow(s), " selected coins fell."
    )
  })

  # one row per market per checkpoint, with binance's guess at that moment
  checkpoints = reactive({
    sel_markets() |>
      mutate(price_at_start = binance_open) |>
      pivot_longer(c(price_at_start, price_10_before, price_5_before, price_1_before), names_to = "checkpoint", values_to = "price") |>
      mutate(
        checkpoint = case_when(
          checkpoint == "price_at_start" ~ "At start",
          checkpoint == "price_10_before" ~ "10 min before",
          checkpoint == "price_5_before" ~ "5 min before",
          TRUE ~ "1 min before"
        ),
        checkpoint = factor(checkpoint, levels = checkpoint_levels),
        spot_guess = if_else(price >= binance_open, "Up", "Down"),
        correct = spot_guess == pm_winner,
        move_so_far = price / binance_open - 1,
        final_move = binance_close / binance_open - 1
      )
  })

  output$convergence_plot = renderPlot({
    d = checkpoints() |>
      group_by(coin, checkpoint) |>
      summarize(correct_pct = mean(correct) * 100, .groups = "drop")
    ggplot(d, aes(x = checkpoint, y = correct_pct, color = coin, group = coin)) +
      geom_line(linewidth = 0.7) +
      geom_point(size = 2.5) +
      scale_color_manual(values = coin_colors) +
      coord_cartesian(ylim = c(40, 100)) +
      labs(x = "When you look at Binance spot", y = "% of markets guessed right", color = "Coin") +
      theme_minimal(base_size = 14)
  })

  output$convergence_summary = renderText({
    d = checkpoints()
    correct = d |>
      group_by(checkpoint) |>
      summarize(correct_pct = round(mean(correct) * 100, 1))
    r = d |>
      filter(checkpoint != "At start") |>
      group_by(checkpoint) |>
      summarize(r = round(cor(move_so_far, final_move), 2))
    paste0(
      "Across ", format(nrow(sel_markets()), big.mark = ","), " markets, the spot guess was right ",
      correct$correct_pct[1], "% of the time at the start (a coin flip), ",
      correct$correct_pct[2], "% 10 minutes before close, ",
      correct$correct_pct[3], "% 5 minutes before and ",
      correct$correct_pct[4], "% 1 minute before. ",
      "The correlation between the move so far and the full 15-minute move rises from r = ",
      r$r[1], " to ", r$r[2], " to ", r$r[3], "."
    )
  })

  # map tab
  source_label = reactive({
    if_else(input$source == "binance", "Binance spot", "Polymarket 15-min")
  })

  # share of the selected volume that trades during each hub's local 9:00 to 17:00
  hub_shares = reactive({
    if (input$source == "binance") {
      hv = binance_hours()
    } else {
      hv = pm_hours()
    }
    shares = c()
    for (offset in hubs$utc_offset) {
      local_hour = (hv$hour + offset) %% 24
      shares = c(shares, sum(hv$share[local_hour >= 9 & local_hour < 17]))
    }
    hubs |> mutate(share = shares)
  })

  output$hub_map = renderPlot({
    h = hub_shares()
    ggplot() +
      geom_polygon(data = world, aes(x = long, y = lat, group = group, fill = status), color = "white", linewidth = 0.1) +
      geom_point(data = h, aes(x = long, y = lat, size = share), color = "#1F3A5F", alpha = 0.75) +
      geom_text(data = h, aes(x = long, y = lat, label = paste0(hub, " ", round(share), "%")), vjust = -1.3, size = 3.6) +
      scale_fill_manual(values = status_colors, drop = FALSE) +
      scale_size_continuous(range = c(3, 12), guide = "none") +
      coord_cartesian(xlim = c(-130, 170), ylim = c(-50, 70)) +
      labs(x = NULL, y = NULL, fill = "Polymarket access") +
      theme_minimal(base_size = 13) +
      theme(legend.position = "bottom", axis.text = element_blank(), panel.grid = element_blank())
  })

  output$map_summary = renderText({
    top = hub_shares() |> slice_max(share, n = 1)
    paste0(
      round(top$share[1]), "% of ", source_label(), " volume for the selected coins trades during ",
      top$hub[1], " business hours. Polymarket status there: ", top$status[1], "."
    )
  })
}

shinyApp(ui = ui, server = server)
