# Monthly Budget Dashboard for Wells Fargo CSV exports
# Run:  install.packages(c("shiny", "bslib", "dplyr", "plotly", "DT"))
#       shiny::runApp("app.R")

library(shiny)
library(bslib)
library(dplyr)
library(plotly)
library(DT)

# ---- Settings you can edit ---------------------------------------------------

default_goals <- c(entertainment = 250, generosity = 500, groceries = 800,
                   home = 1600, other = 250, subscription = 200, travel = 600)
categories <- names(default_goals)
giving_goals <- "generosity"              # targets to reach rather than limits to stay under
all_choices <- c(categories, "exclude")   # "exclude" = not counted as spending

# Checked from top to bottom; the first match wins. Anything unmatched is "other".
keyword_rules <- c(
  exclude       = "ONLINE TRANSFER.*(SAVINGS|CHECKING)|RECURRING TRANSFER.*(SAVINGS|CHECKING)|SAVE AS YOU GO|CREDIT CARD.*(PAYMENT|AUTO ?PAY|EPAY)|CARDMEMBER SERV|CHASE CREDIT CRD|DISCOVER E-PAYMENT|AMEX EPAYMENT|CAPITAL ONE.*PMT",
  generosity    = "CHURCH|TITHE|MISSION|DONAT|CHARITY|GOFUNDME|COMPASSION INT|WORLD VISION|RED CROSS",
  subscription  = "NETFLIX|SPOTIFY|HULU|DISNEY ?(PLUS|\\+)|HBO|YOUTUBE|APPLE\\.COM/BILL|AMAZON PRIME|PRIME VIDEO|AUDIBLE|PATREON|ADOBE|ICLOUD|PEACOCK|PARAMOUNT|FITNESS|GYM",
  entertainment = "UBER ?\\* ?EATS|DOORDASH|GRUBHUB|RESTAURANT|BREW|\\bBAR\\b|PIZZA|PAPA MURPHY|COFFEE|CAFE|CARIBOU|STARBUCKS|DUNKIN|MCDONALD|DAIRY QUEEN|CREAMERY|JERSEY MIKE|CHIPOTLE|CULVER|CHICK-FIL|TACO|KITCHEN|RICE BOWL|GRILL|\\bBUN\\b|BOUTIQUE|CINEMA|THEAT|TICKETMASTER|\\bREDS\\b|\\bSTELLA\\b|BOUND\\*",
  groceries     = "ALDI|CUB FOODS|TRADER JOE|WHOLE ?F(OO)?DS|HY-?VEE|KOWALSKI|LUNDS|COSTCO WHSE|SAMS ?CLUB|WAL-?MART|WM SUPERCENTER|FRESH THYME|GROCER",
  travel        = "AIRLINE|DELTA AIR|SUN COUNTRY|SOUTHWES|UNITED \\d|AIRBNB|VRBO|HOTEL|MARRIOTT|HILTON|\\bUBER\\b|\\bLYFT\\b|SHELL|HOLIDAY STATION|KWIK TRIP|SPEEDWAY|EXXON|CASEY|\\bBP\\b|PARKING|\\bTOLL",
  home          = "MORTGAGE|\\bRENT\\b|XCEL|CENTERPOINT|DAKOTA ELECTRIC|COMCAST|XFINITY|CENTURYLINK|VERIZON|T-MOBILE|AT&T|WATER|UTILIT|HOME DEPOT|LOWE'?S|MENARDS|\\bHOA\\b|INSURANCE"
)

rules_file <- "merchant_rules.csv"   # your saved category corrections

cat_labels <- tools::toTitleCase(all_choices)
names(all_choices) <- cat_labels

# ---- Data helpers ------------------------------------------------------------

money <- function(x) paste0(ifelse(round(x, 2) < 0, "-$", "$"),
                            formatC(abs(x), format = "f", digits = 2, big.mark = ","))

parse_amount <- function(x) {
  x <- trimws(x)
  neg <- grepl("^\\(.*\\)$", x)
  n <- suppressWarnings(as.numeric(gsub("[$,()+ ]", "", x)))
  ifelse(neg, -abs(n), n)
}

parse_date <- function(x) {
  x <- trimws(x)
  out <- rep(as.Date(NA), length(x))
  iso <- grepl("^\\d{4}-\\d{2}-\\d{2}$", x)
  long <- grepl("^\\d{1,2}/\\d{1,2}/\\d{4}$", x)
  short <- grepl("^\\d{1,2}/\\d{1,2}/\\d{2}$", x)
  out[iso] <- as.Date(x[iso], "%Y-%m-%d")
  out[long] <- as.Date(x[long], "%m/%d/%Y")
  out[short] <- as.Date(x[short], "%m/%d/%y")
  out
}

clean_description <- function(x) {
  x <- gsub("\\s+", " ", trimws(x))
  x <- sub("^(RECURRING PAYMENT|PURCHASE( WITH CASH BACK \\$ ?[0-9.]+)?) (AUTHORIZED )?ON \\d{2}/\\d{2} ", "", x, ignore.case = TRUE)
  x <- sub(" [SP]\\d{9,} CARD \\d{4}$", "", x, ignore.case = TRUE)
  x
}

# Stable name for a merchant, ignoring store numbers and reference codes
merchant_key <- function(x) {
  x <- toupper(x)
  x <- gsub("\\S*(\\d|XXX)\\S*", " ", x)
  x <- trimws(gsub("\\s+", " ", x))
  # Checks and cash withdrawals can be for anything, so they get no shared name
  x[grepl("^(CHECK\\b|ATM\\b|CASHED CHECK|WITHDRAWAL)", x)] <- ""
  x
}

# Reads both layouts: no header (Date, Amount, *, Check #, Description)
# and a header row with Date / Description / Amount columns.
read_wells_fargo <- function(path) {
  raw <- read.csv(path, header = FALSE, colClasses = "character",
                  fill = TRUE, strip.white = TRUE, fileEncoding = "UTF-8-BOM")
  first <- toupper(trimws(unlist(raw[1, ])))
  if (all(c("DATE", "DESCRIPTION", "AMOUNT") %in% first)) {
    cols <- match(c("DATE", "AMOUNT", "DESCRIPTION"), first)
    raw <- raw[-1, , drop = FALSE]
  } else {
    if (ncol(raw) < 5) stop("This doesn't look like a Wells Fargo CSV export.")
    cols <- c(1, 2, 5)
    # Add check numbers so individual checks can be told apart
    is_check <- grepl("^CHECK$", trimws(raw[[5]]), ignore.case = TRUE) & nzchar(trimws(raw[[4]]))
    raw[[5]][is_check] <- paste0("CHECK #", trimws(raw[[4]])[is_check])
  }
  df <- data.frame(date = parse_date(raw[[cols[1]]]),
                   amount = parse_amount(raw[[cols[2]]]),
                   description = clean_description(raw[[cols[3]]]))
  bad <- is.na(df$date) | is.na(df$amount)
  if (all(bad)) stop("No readable transactions found. Check that this is the CSV download.")
  structure(df[!bad, ], skipped = sum(bad))
}

categorize <- function(desc, saved) {
  result <- rep("other", length(desc))
  done <- rep(FALSE, length(desc))
  for (i in seq_along(keyword_rules)) {
    hit <- !done & grepl(keyword_rules[i], desc, ignore.case = TRUE, perl = TRUE)
    result[hit] <- names(keyword_rules)[i]
    done <- done | hit
  }
  keys <- merchant_key(desc)
  m <- match(keys, saved$merchant)
  m[keys == ""] <- NA
  result[!is.na(m)] <- saved$category[m[!is.na(m)]]
  result
}

load_saved <- function() {
  if (file.exists(rules_file)) read.csv(rules_file, colClasses = "character")
  else data.frame(merchant = character(), category = character())
}

# ---- Look and feel -----------------------------------------------------------

ink <- "#17212B"; muted <- "#5F6B76"; accent <- "#1F5F8B"
good <- "#2E7D5B"; warn <- "#B7791F"; bad <- "#B83B3B"

theme <- bs_theme(version = 5, bg = "#FFFFFF", fg = ink, primary = accent,
  base_font = font_collection("system-ui", "-apple-system", "Segoe UI", "Roboto", "sans-serif"))

css <- "
body{background:#F3F5F7}
.wrap{max-width:1280px;margin:0 auto;padding:8px 4px 32px}
.head h1{font-size:1.65rem;font-weight:700;margin:8px 0 0}
.head p,.sub{color:#5F6B76;margin:0}
.kpis{display:grid;grid-template-columns:repeat(auto-fit,minmax(190px,1fr));gap:14px;margin:18px 0}
.kpi{background:#fff;border-radius:12px;padding:16px 18px;box-shadow:0 1px 3px #0000000f}
.kpi .label{font-size:.82rem;color:#5F6B76}
.kpi .value{font-size:1.75rem;font-weight:700;font-variant-numeric:tabular-nums}
.kpi .note{font-size:.8rem;color:#5F6B76}
.card{border:0;border-radius:12px;box-shadow:0 1px 3px #0000000f}
.card-header{background:#fff;border:0;font-weight:650;padding-top:16px}
.brow{padding:9px 0;border-bottom:1px solid #EDF0F2}
.brow:last-child{border:0}
.btop{display:flex;justify-content:space-between;gap:12px;flex-wrap:wrap;font-variant-numeric:tabular-nums}
.bname{font-weight:600;text-transform:capitalize}
.track{position:relative;height:10px;background:#E8ECEF;border-radius:6px;margin:6px 0 4px;overflow:hidden}
.fill{height:100%;border-radius:6px}
.mark{position:absolute;top:0;bottom:0;width:2px;background:#17212B}
.bbot{display:flex;justify-content:space-between;font-size:.8rem;color:#5F6B76}
.empty{background:#fff;border-radius:12px;padding:48px 24px;text-align:center;margin-top:24px}
"

ui <- page_sidebar(
  theme = theme, window_title = "Monthly Budget", fillable = FALSE,
  sidebar = sidebar(
    width = 280,
    fileInput("file", "Wells Fargo CSV", accept = ".csv"),
    uiOutput("month_ui"),
    accordion(open = FALSE,
      accordion_panel("Monthly goals",
        lapply(categories, function(k)
          numericInput(paste0("goal_", k), tools::toTitleCase(k), default_goals[[k]], min = 0, step = 25))
      )
    ),
    downloadButton("download", "Download categorized CSV", class = "btn-outline-primary")
  ),
  tags$head(tags$style(HTML(css))),
  div(class = "wrap",
    uiOutput("header"),
    conditionalPanel("!output.loaded",
      div(class = "empty", h4("Upload your Wells Fargo CSV to begin"),
          p(class = "sub", "Deposits, refunds and other money received are removed automatically."))),
    conditionalPanel("output.loaded",
      uiOutput("kpis"),
      layout_columns(col_widths = breakpoints(sm = 12, xl = c(7, 5)),
        card(card_header("Spending vs. goal"), uiOutput("bars")),
        div(
          card(card_header("Running total"), plotlyOutput("pace", height = "270px")),
          card(card_header("Top places you spent"), plotlyOutput("merchants", height = "300px"))
        )
      ),
      card(
        card_header("Transactions"),
        p(class = "sub", "To fix a category: click one or more rows, pick the right category, then Apply. Choose Exclude to leave something out of your totals."),
        div(class = "d-flex flex-wrap gap-3 align-items-end",
          selectInput("new_cat", "New category", all_choices, width = "200px"),
          div(class = "mb-3", actionButton("apply", "Apply", class = "btn-primary")),
          div(class = "mb-2", checkboxInput("remember", "Remember for these merchants", TRUE, width = "280px"))
        ),
        DTOutput("table")
      )
    )
  )
)

# ---- Server ------------------------------------------------------------------

server <- function(input, output, session) {
  data <- reactiveVal(NULL)
  file_dates <- reactiveVal(NULL)
  removed <- reactiveVal(list(n = 0, total = 0, skipped = 0))

  observeEvent(input$file, {
    df <- tryCatch(read_wells_fargo(input$file$datapath), error = function(e) {
      showNotification(conditionMessage(e), type = "error", duration = 10); NULL })
    req(df)
    # Money out is negative in Wells Fargo exports; positive rows are money received.
    received <- df$amount > 0
    spend <- df[df$amount < 0, ]
    if (nrow(spend) == 0) {
      showNotification("No outgoing payments found in this file.", type = "error"); return()
    }
    removed(list(n = sum(received), total = sum(df$amount[received]), skipped = attr(df, "skipped")))
    spend$amount <- -spend$amount
    spend$category <- categorize(spend$description, load_saved())
    spend <- spend[order(spend$date), ]
    spend$id <- seq_len(nrow(spend))
    data(spend)
    file_dates(spend$date)
  })

  output$loaded <- reactive(!is.null(data()))
  outputOptions(output, "loaded", suspendWhenHidden = FALSE)

  output$month_ui <- renderUI({
    d <- file_dates()   # changes only on upload, so edits keep your chosen period
    req(d)
    months <- sort(unique(format(d, "%Y-%m")), decreasing = TRUE)
    labels <- format(as.Date(paste0(months, "-01")), "%B %Y")
    # A one-month statement often spills a few days into the next month
    selected <- if (diff(range(d)) <= 35) "all" else months[1]
    selectInput("month", "Period", c("All dates in file" = "all", setNames(months, labels)), selected)
  })
  view <- reactive({
    req(data(), input$month)
    df <- data()
    # Ignore a period left over from a previously uploaded file
    if (input$month != "all") req(input$month %in% format(df$date, "%Y-%m"))
    if (input$month != "all") df <- df[format(df$date, "%Y-%m") == input$month, ]
    df
  })

  # Goals are monthly, so scale them when several months are shown together
  n_months <- reactive({
    d <- view()$date
    if (length(d) == 0 || diff(range(d)) <= 35) 1 else length(unique(format(d, "%Y-%m")))
  })

  goals <- reactive({
    g <- sapply(categories, function(k) {
      v <- input[[paste0("goal_", k)]]
      if (is.null(v) || is.na(v)) 0 else max(v, 0)
    })
    g * n_months()
  })

  summary_df <- reactive({
    df <- view() |> filter(category != "exclude")
    spent <- sapply(categories, function(k) sum(df$amount[df$category == k]))
    data.frame(category = categories, spent = spent, goal = goals()) |>
      mutate(left = goal - spent,
             share = if (sum(spent) > 0) spent / sum(spent) else 0,
             goal_share = if (sum(goal) > 0) goal / sum(goal) else 0)
  })

  output$header <- renderUI({
    if (is.null(data()) || is.null(input$month)) return(div(class = "head", h1("Monthly Budget")))
    d <- view()$date; req(length(d) > 0)
    r <- removed()
    ex <- view() |> filter(category == "exclude")
    div(class = "head", h1("Monthly Budget"),
      p(paste(format(min(d), "%b %d, %Y"), "to", format(max(d), "%b %d, %Y"))),
      p(class = "small", paste0(
        "Removed from the whole file: ", r$n, " incoming payments (", money(r$total), ").",
        if (nrow(ex)) paste0(" Excluded in this period: ", nrow(ex), " transfers or other items (", money(sum(ex$amount)), ").") else "",
        if (r$skipped) paste0(" Skipped ", r$skipped, " unreadable rows.") else "",
        if (n_months() > 1) paste0(" Goals are multiplied by ", n_months(), " months.") else "")))
  })

  output$kpis <- renderUI({
    s <- summary_df()
    spent <- sum(s$spent); goal <- sum(s$goal); left <- goal - spent
    over <- s[round(s$left, 2) < 0 & !s$category %in% giving_goals, ]
    worst <- if (nrow(over)) over[which.min(over$left), ] else NULL
    kpi <- function(label, value, note, colour = ink)
      div(class = "kpi", div(class = "label", label),
          div(class = "value", style = paste0("color:", colour), value), div(class = "note", note))
    div(class = "kpis",
      kpi("Total spent", money(spent), paste(sum(view()$category != "exclude"), "payments")),
      kpi("Budget", money(goal), "Sum of category goals"),
      kpi(if (round(left, 2) >= 0) "Left to spend" else "Over budget", money(abs(left)),
          if (goal > 0) sprintf("%.0f%% of budget used", 100 * spent / goal) else "No goal set",
          if (round(left, 2) >= 0) good else bad),
      kpi("Categories over goal", nrow(over),
          if (is.null(worst)) "Every category is within goal"
          else paste0("Biggest: ", worst$category, ", ", money(-worst$left), " over"),
          if (nrow(over)) bad else good))
  })

  output$bars <- renderUI({
    s <- summary_df() |> arrange(left)   # most over budget first
    tagList(lapply(seq_len(nrow(s)), function(i) {
      r <- s[i, ]
      over <- round(r$left, 2) < 0
      used <- if (r$goal > 0) r$spent / r$goal else if (r$spent > 0) Inf else 0
      colour <- if (over) bad else if (used >= 0.9) warn else good
      # When over, the bar is full and the black line shows where the goal sits
      width <- if (over) 100 else 100 * used
      giving <- r$category %in% giving_goals
      if (giving) colour <- if (used >= 1) good else accent
      if (giving) width <- min(100, 100 * used)
      status <- if (giving) {
                  if (over) paste("\u2713 goal met,", money(-r$left), "extra")
                  else if (round(r$left, 2) == 0) "\u2713 goal met"
                  else paste(money(r$left), "to go")
                } else if (over) paste("▲", money(-r$left), "over")
                else if (used >= 0.9) paste("●", money(r$left), "left, close to goal")
                else paste("✓", money(r$left), "left")
      div(class = "brow",
        div(class = "btop", span(class = "bname", r$category),
            span(tags$b(money(r$spent)), span(class = "text-muted", paste(" of", money(r$goal))))),
        div(class = "track",
          div(class = "fill", style = sprintf("width:%.1f%%;background:%s", width, colour)),
          if (over && !giving && r$goal > 0) div(class = "mark", style = sprintf("left:%.1f%%", 100 / used))),
        div(class = "bbot",
            span(style = paste0("font-weight:600;color:", colour), status),
            span(sprintf("%.1f%% of spending (goal %.1f%%)", 100 * r$share, 100 * r$goal_share))))
    }))
  })

  tidy_plot <- function(p) p |>
    layout(font = list(family = "system-ui, sans-serif", color = muted, size = 12),
           paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)") |>
    config(displayModeBar = FALSE)

  output$pace <- renderPlotly({
    df <- view() |> filter(category != "exclude")
    validate(need(nrow(df) > 0, "No spending in this period."))
    days <- data.frame(date = seq(min(df$date), max(df$date), by = "day"))
    daily <- df |> group_by(date) |> summarise(amount = sum(amount))
    days <- left_join(days, daily, by = "date")
    days$total <- cumsum(coalesce(days$amount, 0))
    budget <- sum(goals())
    plot_ly(days, x = ~date) |>
      add_trace(y = ~total, type = "scatter", mode = "lines", name = "Spent",
                line = list(color = accent, width = 3, shape = "hv"),
                fill = "tozeroy", fillcolor = "rgba(31,95,139,0.10)",
                hovertemplate = "%{x|%b %d}: $%{y:,.2f}<extra></extra>") |>
      add_trace(y = rep(budget, nrow(days)), type = "scatter", mode = "lines", name = "Budget",
                line = list(color = ink, width = 1.5, dash = "dash"),
                hovertemplate = "Budget: $%{y:,.2f}<extra></extra>") |>
      layout(xaxis = list(title = "", tickformat = "%b %d"),
             yaxis = list(title = "", tickprefix = "$", tickformat = ",.0f", rangemode = "tozero"),
             legend = list(orientation = "h", y = 1.15), margin = list(l = 55, r = 10, t = 10, b = 30)) |>
      tidy_plot()
  })

  output$merchants <- renderPlotly({
    top <- view() |> filter(category != "exclude") |>
      mutate(merchant = merchant_key(description),
             merchant = ifelse(merchant == "", description, merchant)) |>
      group_by(merchant) |> summarise(total = sum(amount), n = n()) |>
      slice_max(total, n = 8, with_ties = FALSE) |>
      mutate(label = make.unique(ifelse(nchar(merchant) > 24, paste0(substr(merchant, 1, 23), "…"), merchant)))
    validate(need(nrow(top) > 0, "No spending in this period."))
    plot_ly(top, x = ~total, y = ~reorder(label, total), type = "bar", orientation = "h",
            marker = list(color = accent), text = money(top$total), textposition = "outside",
            cliponaxis = FALSE, textangle = 0,
            hovertext = paste0(top$merchant, "<br>", money(top$total), " across ", top$n, " payment(s)"),
            hoverinfo = "text") |>
      layout(xaxis = list(visible = FALSE, range = c(0, max(top$total) * 1.3)),
             yaxis = list(title = ""), margin = list(l = 10, r = 10, t = 5, b = 5)) |>
      tidy_plot()
  })

  output$table <- renderDT({
    df <- view()
    datatable(
      data.frame(Date = df$date, Description = df$description, Amount = df$amount,
                 Category = tools::toTitleCase(df$category)),
      rownames = FALSE, selection = "multiple",
      class = "hover row-border",
      options = list(pageLength = 15, order = list(list(0, "desc")), scrollX = TRUE)
    ) |> formatCurrency("Amount")
  })

  observeEvent(input$apply, {
    rows <- input$table_rows_selected
    if (!length(rows)) { showNotification("Click at least one row first."); return() }
    picked <- view()[rows, ]
    df <- data()
    keys <- merchant_key(picked$description)
    keys <- unique(keys[keys != ""])
    target <- df$id %in% picked$id
    if (input$remember) target <- target | merchant_key(df$description) %in% keys
    df$category[target] <- input$new_cat
    data(df)
    if (input$remember && length(keys)) {
      saved <- load_saved() |> filter(!merchant %in% keys)
      saved <- rbind(saved, data.frame(merchant = keys, category = input$new_cat))
      ok <- tryCatch({ write.csv(saved, rules_file, row.names = FALSE); TRUE },
                     error = function(e) FALSE, warning = function(w) FALSE)
      if (!ok) showNotification("Updated, but the rule couldn't be saved to disk.", type = "warning")
    }
    showNotification(paste("Updated", sum(target), "transaction(s)."), type = "message")
  })

  output$download <- downloadHandler(
    filename = function() paste0("budget_", if (is.null(input$month)) "data" else input$month, ".csv"),
    content = function(file) {
      df <- view()
      write.csv(df[, c("date", "description", "amount", "category")], file, row.names = FALSE)
    }
  )
}

shinyApp(ui, server)
