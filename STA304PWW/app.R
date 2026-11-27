# ==============================================================================
# STA304H5 | Group GAEDSVY | AI-Assisted Study Time & Academic Performance
# Interactive Shiny website (pure R).
# Packages used: shiny, bslib, ggplot2, dplyr, DT   (nothing else)
# Data file in the same folder: survey_data.csv
# ==============================================================================

library(shiny)
library(bslib)
library(ggplot2)
library(dplyr)
library(DT)

# ------------------------------------------------------------------------------
# 1. Data: read + readable labels (no code-book names are shown to the user)
# ------------------------------------------------------------------------------
purpose_map <- data.frame(
  code  = c("concepts", "practice", "coursework", "notes", "other", "nonuser"),
  label = c("Understanding concepts", "Practice problems", "Completing coursework",
            "Notes / summaries", "Other", "Does not use AI"),
  short = c("Conceptual learners", "Practice-problem users", "Coursework users",
            "Note-takers", "Other users", "Non-users"),
  stringsAsFactors = FALSE
)

survey <- read.csv("survey_data.csv", na.strings = c("NA", ""), stringsAsFactors = FALSE) %>%
  mutate(
    year_lab = factor(ifelse(study_year >= 5, "Year 5+", paste("Year", study_year)),
                      levels = c("Year 1", "Year 2", "Year 3", "Year 4", "Year 5+")),
    load_lab = factor(
      ifelse(is.na(course_load), "Not reported",
             ifelse(course_load <= 3, "1-3 courses",
                    ifelse(course_load == 4, "4 courses",
                           ifelse(course_load == 5, "5 courses", "6+ courses")))),
      levels = c("1-3 courses", "4 courses", "5 courses", "6+ courses", "Not reported")),
    purpose_lab = factor(purpose_map$label[match(ai_purpose, purpose_map$code)],
                         levels = purpose_map$label),
    ai_pct_all     = ai_prop_all * 100,
    ai_pct_test    = ai_prop_test * 100,
    ai_pct_typical = ai_prop_typical * 100
  )
survey$year_lab <- droplevels(survey$year_lab)

N_ALL <- nrow(survey)

var_labels <- c(
  ai_hours_all    = "Hours using AI per week",
  ai_pct_all      = "AI share of study time (%)",
  study_hours_all = "Total study hours per week",
  term_gpa        = "Term GPA (4.0 scale)"
)

# ------------------------------------------------------------------------------
# 2. Colour palettes (user can switch; one is colour-blind friendly)
# ------------------------------------------------------------------------------
palettes <- list(
  "Blue & white (default)"        = c("#1E7BFF", "#FFFFFF", "#8DBBFF", "#B5B5B5", "#4F6FA8", "#E3E3E3"),
  "Colour-blind safe (Okabe-Ito)" = c("#E69F00", "#56B4E9", "#009E73", "#F0E442", "#0072B2", "#D55E00", "#CC79A7"),
  "Terminal green"                = c("#39FF14", "#B6FFA1", "#00C853", "#7CFC00", "#2E8B57", "#D0FFC8"),
  "Warm sunset"                   = c("#FF6B6B", "#FFA94D", "#FFD43B", "#F783AC", "#E8590C", "#FFE8CC")
)

# ------------------------------------------------------------------------------
# 3. Small helpers
# ------------------------------------------------------------------------------
fmt_p <- function(p) if (is.na(p)) "NA" else if (p < 0.001) "< 0.001" else sprintf("%.3f", p)

theme_term <- function() {
  theme_minimal(base_size = 14) +
    theme(
      plot.background   = element_rect(fill = "#0b0b0b", colour = NA),
      panel.background  = element_rect(fill = "#0b0b0b", colour = NA),
      panel.grid.major  = element_line(colour = "#2c2c2c"),
      panel.grid.minor  = element_blank(),
      text              = element_text(colour = "#ffffff"),
      axis.text         = element_text(colour = "#dddddd"),
      plot.title        = element_text(face = "bold", size = 16),
      plot.subtitle     = element_text(colour = "#bbbbbb"),
      legend.background = element_rect(fill = "#0b0b0b", colour = NA),
      legend.key        = element_rect(fill = "#0b0b0b", colour = NA),
      legend.position   = "bottom"
    )
}

# ASCII box used for the RQ cards (matches the design frames)
ascii_box <- function(tag, title, question, finding, width = 58) {
  wrap_field <- function(label, text) strwrap(paste0(label, text), width = width - 4, exdent = 2)
  body  <- c(wrap_field("TITLE: ", title),
             wrap_field("QUESTION: ", question),
             wrap_field("FINDING : ", finding))
  pad   <- function(x) paste0(x, strrep(" ", max(0, width - 4 - nchar(x))))
  top   <- paste0("\u250c\u2500 [", tag, "] ", strrep("\u2500", width - nchar(tag) - 7), "\u2510")
  mid   <- paste0("\u2502 ", vapply(body, pad, character(1)), " \u2502")
  bot   <- paste0("\u2514", strrep("\u2500", width - 2), "\u2518")
  paste(c(top, mid, bot), collapse = "\n")
}

goto_js <- function(target) {
  sprintf(paste0("Shiny.setInputValue('goto','%s',{priority:'event'});",
                 "document.getElementById('menu').classList.remove('open');return false;"),
          target)
}

card_ui <- function(tag, title, question, finding, target = NULL) {
  pre <- tags$pre(class = "ascii", ascii_box(tag, title, question, finding))
  if (is.null(target)) pre else tags$a(href = "#", class = "ascii-link", onclick = goto_js(target), pre)
}

# ---- statistics helpers (all take the *currently filtered* data) --------------
fit_rq1 <- function(d, x) {
  d <- d[!is.na(d$term_gpa) & !is.na(d[[x]]) & !is.na(d$study_hours_all), ]
  if (nrow(d) < 8 || var(d[[x]]) == 0 || var(d$study_hours_all) == 0) return(NULL)
  tryCatch({
    fit <- lm(reformulate(c(x, "study_hours_all"), "term_gpa"), data = d)
    sm  <- summary(fit)
    ci  <- confint(fit)[x, ]
    list(fit = fit, n = nrow(d), est = sm$coefficients[x, "Estimate"],
         p = sm$coefficients[x, "Pr(>|t|)"], lo = ci[1], hi = ci[2],
         r2 = sm$r.squared, coefs = sm$coefficients)
  }, error = function(e) NULL)
}

fit_rq2 <- function(d, y) {
  d   <- d[!is.na(d[[y]]) & !is.na(d$purpose_lab), ]
  tab <- table(d$purpose_lab)
  d   <- d[d$purpose_lab %in% names(tab)[tab >= 2], ]
  d$purpose_lab <- droplevels(d$purpose_lab)
  k <- nlevels(d$purpose_lab)
  if (k < 2 || nrow(d) - k < 1) return(NULL)
  tryCatch({
    fit <- aov(reformulate("purpose_lab", y), data = d)
    p   <- summary(fit)[[1]][["Pr(>F)"]][1]
    if (is.na(p)) return(NULL)
    m   <- tapply(d[[y]], d$purpose_lab, mean)
    n   <- as.integer(table(d$purpose_lab))
    top <- if (any(n >= 5)) names(which.max(m[n >= 5])) else names(which.max(m))
    list(p = p, top = top, k = k, n = nrow(d))
  }, error = function(e) NULL)
}

fit_rq3 <- function(d, typ, tst) {
  d <- d[complete.cases(d[, c(typ, tst)]), ]
  if (nrow(d) < 3) return(NULL)
  a <- d[[typ]]; b <- d[[tst]]; diff <- b - a
  tt <- tryCatch(t.test(b, a, paired = TRUE), error = function(e) NULL)
  list(n = nrow(d), mean_typ = mean(a), mean_tst = mean(b), diff = mean(diff),
       lo = if (is.null(tt)) NA else tt$conf.int[1],
       hi = if (is.null(tt)) NA else tt$conf.int[2],
       p  = if (is.null(tt)) NA else tt$p.value,
       up = sum(diff > 0), down = sum(diff < 0))
}

rq3_defs <- list(
  study    = list(typ = "study_hours_typical", tst = "study_hours_test",
                  label = "Study hours per week", unit = "hours"),
  ai_hours = list(typ = "ai_hours_typical", tst = "ai_hours_test",
                  label = "Hours using AI per week", unit = "hours"),
  ai_pct   = list(typ = "ai_pct_typical", tst = "ai_pct_test",
                  label = "AI share of study time (%)", unit = "percentage points")
)

# ------------------------------------------------------------------------------
# 4. Look & feel: dark theme + CSS + falling-character background
# ------------------------------------------------------------------------------
app_theme <- bs_theme(
  version   = 5,
  bg        = "#000000",
  fg        = "#FFFFFF",
  primary   = "#1E7BFF",
  secondary = "#FFFFFF",
  base_font = font_collection("Helvetica", "Arial", "sans-serif"),
  code_font = font_collection("Consolas", "monospace")
)

app_css <- r"-----(
html, body { background:#000; overflow-x:hidden; }
canvas#c { position:fixed; top:0; left:0; width:100vw; height:100vh; z-index:0; pointer-events:none; }
.page-wrap { position:relative; z-index:1; padding:96px 28px 70px; max-width:1500px; margin:0 auto; }
.site-header { position:fixed; top:0; left:0; right:0; z-index:20; display:flex;
  justify-content:space-between; align-items:flex-start; padding:14px 22px; pointer-events:none; }
.site-header > * { pointer-events:auto; }
.brand { color:#fff; font-weight:900; font-size:1.8rem; letter-spacing:-.5px; text-decoration:none; position:relative; }
.brand:hover { color:#fff; }
.brand .dot { display:inline-block; width:11px; height:11px; border-radius:50%; background:#1E7BFF;
  position:absolute; left:92px; bottom:2px; }
.brand .sub { font-size:.8rem; font-weight:800; position:absolute; left:104px; bottom:-8px; }
.burger { background:none; border:0; padding:6px; cursor:pointer; }
.burger span { display:block; width:38px; height:5px; background:#fff; border-radius:3px; margin:6px 0; }
.menu-overlay { position:fixed; inset:0; z-index:15; background:rgba(0,0,0,.94); display:none;
  flex-direction:column; align-items:center; justify-content:center; gap:14px; }
.menu-overlay.open { display:flex; }
.menu-overlay a { color:#fff; font-family:Consolas,monospace; font-size:1.7rem; text-decoration:none; }
.menu-overlay a:hover { color:#1E7BFF; }
.hero { min-height:calc(100vh - 190px); display:flex; flex-direction:column; align-items:center;
  justify-content:center; text-align:center; }
.hero h1 { font-weight:800; font-size:clamp(1.5rem,3.1vw,2.5rem); line-height:1.25; max-width:22ch;
  text-shadow:0 0 14px #000, 0 0 4px #000; }
.cta { display:inline-block; margin-top:26px; color:#fff; font-weight:800; font-size:1.7rem;
  text-decoration:none; text-shadow:0 0 12px #000; }
.cta:hover { color:#1E7BFF; }
.section-title { font-weight:800; font-size:2rem; margin-bottom:18px; text-shadow:0 0 12px #000; }
.footer-tag { position:fixed; left:14px; bottom:8px; z-index:20; font-family:Consolas,monospace;
  font-size:.72rem; font-weight:700; color:#fff; text-shadow:0 0 6px #000; }
pre.ascii { background:rgba(26,26,26,.92); color:#f2f2f2; border:0; border-radius:2px; padding:14px 16px;
  margin:0 0 14px 0; font-family:Consolas,monospace; font-size:clamp(.6rem,.85vw,.82rem); line-height:1.5;
  overflow-x:auto; }
a.ascii-link, a.ascii-link:hover { text-decoration:none; }
a.ascii-link:hover pre.ascii { outline:1px solid #1E7BFF; }
.card { background:rgba(8,8,8,.82); border:1px solid #fff; border-radius:2px; }
.card-header { background:transparent; font-family:Consolas,monospace; font-weight:700; }
.bslib-sidebar-layout > .sidebar { background:rgba(10,10,10,.88) !important; }
.bslib-sidebar-layout { --_sidebar-bg:rgba(10,10,10,.88); border:1px solid #fff; border-radius:2px; }
.nav-tabs .nav-link { color:#ccc; font-family:Consolas,monospace; }
.nav-tabs .nav-link.active { background:#000; color:#fff; border-color:#fff #fff #000; }
.form-control, .form-select { background-color:#111; color:#fff; border-color:#666; }
.interp { border-left:4px solid #1E7BFF; padding:8px 14px; margin-top:12px; background:rgba(30,123,255,.08); }
.interp h6 { font-family:Consolas,monospace; color:#1E7BFF; }
.stat-block { background:rgba(26,26,26,.92); color:#f2f2f2; border:0; font-family:Consolas,monospace;
  font-size:.85rem; }
.table { --bs-table-bg:transparent; --bs-table-color:#fff; }
.dataTables_wrapper, .dataTables_wrapper label, .dataTables_info { color:#fff !important; }
table.dataTable tbody tr { background-color:transparent !important; color:#fff; }
table.dataTable tbody td { border-color:#333; }
.dataTables_wrapper .dataTables_paginate .paginate_button { color:#fff !important; }
.dataTables_wrapper input, .dataTables_wrapper select { background:#111; color:#fff; border:1px solid #666; }
)-----"

# The falling-character animation (JavaScript is just a string inside the R file)
rain_js <- r"-----(
const canvas = document.getElementById("c");
const ctx = canvas.getContext("2d");
const CHARS = "@#*!()`,.'\";:+-=~^|/\\<>[]{}?&%";
const fontSize = 16;
let width = 0, height = 0, colWidth = 12, rowHeight = 18, columns = 0, rows = 0, streams = [];

function randChar() { return CHARS[Math.floor(Math.random() * CHARS.length)]; }
function rand(min, max) { return min + Math.random() * (max - min); }

function makeStream(col) {
  const target = 8 + Math.floor(Math.random() * 5);
  const stream = { col, head: -1, count: 0, target, phase: "light", phaseT: 0,
    lightDur: rand(0.08, 0.16), fadeDur: rand(0.14, 0.26), wait: 0, chars: new Map() };
  const mode = Math.random();
  if (mode < 0.72) {
    stream.count = target;
    stream.head = Math.floor(Math.random() * (rows + 2));
    stream.phase = Math.random() < 0.55 ? "light" : "fade";
    stream.phaseT = Math.random() * (stream.phase === "light" ? stream.lightDur : stream.fadeDur);
    for (let i = 0; i < target; i++) stream.chars.set(stream.head - i, randChar());
    stream.chars.set(stream.head + 1, randChar());
  } else if (mode < 0.88) {
    stream.count = 2 + Math.floor(Math.random() * Math.max(1, target - 2));
    stream.head = Math.floor(Math.random() * Math.max(1, Math.floor(rows * 0.45)));
    stream.phaseT = Math.random() * stream.lightDur;
    for (let i = 0; i < stream.count; i++) stream.chars.set(stream.head - i, randChar());
  } else {
    stream.wait = Math.random() * 1.2;
  }
  return stream;
}

function layout() {
  const dpr = Math.min(window.devicePixelRatio || 1, 2);
  width = window.innerWidth; height = window.innerHeight;
  canvas.width = Math.floor(width * dpr); canvas.height = Math.floor(height * dpr);
  canvas.style.width = width + "px"; canvas.style.height = height + "px";
  ctx.setTransform(dpr, 0, 0, dpr, 0, 0);
  ctx.font = `${fontSize}px Consolas, "Courier New", monospace`;
  colWidth = Math.ceil(ctx.measureText("@").width);
  rowHeight = fontSize + 2;
  columns = Math.max(1, Math.floor(width / colWidth));
  rows = Math.ceil(height / rowHeight);
  streams = [];
  let col = Math.floor(Math.random() * 3);
  while (col < columns) { streams.push(makeStream(col)); col += 3 + Math.floor(Math.random() * 4); }
}

function glyph(stream, row) {
  let ch = stream.chars.get(row);
  if (!ch) { ch = randChar(); stream.chars.set(row, ch); }
  return ch;
}
function brightness(index, count) {
  if (count <= 1) return 1;
  return 1 - (index / (count - 1)) * 0.7;
}
function drawChar(col, row, ch, alpha) {
  if (alpha <= 0.025) return;
  if (row < -1 || row > rows) return;
  ctx.globalAlpha = alpha;
  ctx.fillText(ch, col * colWidth + colWidth / 2, row * rowHeight + rowHeight / 2);
}
function prune(stream) {
  const minRow = stream.head - stream.count - 1;
  const stale = [];
  for (const row of stream.chars.keys()) if (row < minRow) stale.push(row);
  for (const row of stale) stream.chars.delete(row);
}
function maybeMutate(stream) {
  if (stream.count < 3 || Math.random() > 0.18) return;
  stream.chars.set(stream.head - (1 + Math.floor(Math.random() * (stream.count - 1))), randChar());
}
function restart(stream) {
  stream.head = -1; stream.count = 0; stream.target = 8 + Math.floor(Math.random() * 5);
  stream.phase = "light"; stream.phaseT = 0;
  stream.lightDur = rand(0.08, 0.16); stream.fadeDur = rand(0.14, 0.28);
  stream.wait = rand(0.2, 1.8); stream.chars.clear();
}
function fallenOff(stream) { return stream.head - stream.count + 1 > rows; }

function advance(stream, dt) {
  if (stream.wait > 0) { stream.wait -= dt; return; }
  stream.phaseT += dt;
  if (stream.phase === "light") {
    if (stream.phaseT < stream.lightDur) return;
    if (stream.count < stream.target) {
      stream.head += 1; stream.count += 1;
      glyph(stream, stream.head); maybeMutate(stream);
      stream.phaseT = 0;
      if (fallenOff(stream)) restart(stream);
    } else {
      stream.phase = "fade"; stream.phaseT = 0;
      glyph(stream, stream.head + 1);
    }
    return;
  }
  if (stream.phaseT < stream.fadeDur) return;
  stream.head += 1;
  glyph(stream, stream.head); maybeMutate(stream);
  stream.chars.delete(stream.head - stream.count);
  prune(stream);
  stream.phase = "light"; stream.phaseT = 0;
  if (fallenOff(stream)) restart(stream);
}

function renderStream(stream) {
  if (stream.wait > 0) return;
  if (stream.phase === "light") {
    const p = Math.min(1, stream.phaseT / stream.lightDur);
    drawChar(stream.col, stream.head + 1, glyph(stream, stream.head + 1), p);
    for (let i = 0; i < stream.count; i++)
      drawChar(stream.col, stream.head - i, glyph(stream, stream.head - i), brightness(i, stream.count));
    return;
  }
  const fade = Math.min(1, stream.phaseT / stream.fadeDur);
  drawChar(stream.col, stream.head + 1, glyph(stream, stream.head + 1), 1);
  for (let i = 0; i < stream.count - 1; i++)
    drawChar(stream.col, stream.head - i, glyph(stream, stream.head - i), brightness(i + 1, stream.count));
  const topIndex = stream.count - 1;
  drawChar(stream.col, stream.head - topIndex, glyph(stream, stream.head - topIndex),
           brightness(topIndex, stream.count) * (1 - fade));
}

let last = performance.now();
function frame(now) {
  const dt = Math.min(0.05, (now - last) / 1000);
  last = now;
  ctx.clearRect(0, 0, width, height);
  ctx.font = `${fontSize}px Consolas, "Courier New", monospace`;
  ctx.textAlign = "center"; ctx.textBaseline = "middle"; ctx.fillStyle = "#ffffff";
  for (const stream of streams) { advance(stream, dt); renderStream(stream); }
  ctx.globalAlpha = 1;
  requestAnimationFrame(frame);
}
window.addEventListener("resize", layout);
layout();
requestAnimationFrame(frame);
)-----"

# ------------------------------------------------------------------------------
# 5. UI
# ------------------------------------------------------------------------------
menu_items <- list(
  list(id = "home",     label = "Home"),
  list(id = "overview", label = "Overview"),
  list(id = "rq1",      label = "RQ_01  GPA Association"),
  list(id = "rq2",      label = "RQ_02  Purpose Stratification"),
  list(id = "rq3",      label = "RQ_03  Exam-Week Surge"),
  list(id = "data",     label = "Data Table"),
  list(id = "about",    label = "About")
)

x1_max <- ceiling(max(survey$ai_hours_all, na.rm = TRUE))

filter_sidebar <- sidebar(
  width = 300,
  title = "[ FILTERS ]",
  checkboxGroupInput("f_year", "Year of study",
                     choices = levels(survey$year_lab), selected = levels(survey$year_lab)),
  sliderInput("f_load", "Courses taken this term",
              min = min(survey$course_load, na.rm = TRUE),
              max = max(survey$course_load, na.rm = TRUE),
              value = c(min(survey$course_load, na.rm = TRUE), max(survey$course_load, na.rm = TRUE)),
              step = 1),
  helpText("Students who did not report a course load are always kept."),
  tags$hr(),
  tags$strong("[ LOOK ]"),
  selectInput("palette", "Colour palette", choices = names(palettes)),
  tags$hr(),
  textOutput("n_shown")
)

ui <- page_fluid(
  title = "STA304 | AI-Assisted Study Time & Academic Performance",
  theme = app_theme,
  tags$head(tags$style(HTML(app_css))),
  tags$canvas(id = "c"),

  # header + hamburger menu
  tags$header(
    class = "site-header",
    tags$a(class = "brand", href = "#", onclick = goto_js("home"),
           "GAEDSVY", tags$span(class = "dot"), tags$span(class = "sub", "STA304")),
    tags$button(class = "burger", type = "button", `aria-label` = "Menu",
                onclick = "document.getElementById('menu').classList.toggle('open')",
                tags$span(), tags$span(), tags$span())
  ),
  tags$nav(id = "menu", class = "menu-overlay",
           lapply(menu_items, function(i)
             tags$a(href = "#", onclick = goto_js(i$id), paste0("[ ", i$label, " ]")))),

  tags$div(
    class = "page-wrap",
    navset_hidden(
      id = "page",

      # ---------------------------------------------------------------- HOME
      nav_panel_hidden(
        "home",
        tags$div(
          class = "hero",
          tags$h1(HTML("AI-Assisted Study Time &amp; Academic Performance Among<br>STA304H5 Students")),
          tags$a(class = "cta", href = "#", onclick = goto_js("overview"),
                 "[ Explore Data \u2193 ]")
        )
      ),

      # ------------------------------------------------------------- EXPLORE
      nav_panel_hidden(
        "explore",
        tags$div(class = "section-title", "[ Explore Data \u2192 ]"),
        layout_sidebar(
          sidebar = filter_sidebar,
          navset_card_tab(
            id = "tabs",

            # ---- Overview -------------------------------------------------
            nav_panel(
              "Overview", value = "overview",
              layout_columns(
                col_widths = c(6, 6),
                tags$div(
                  selectInput("pie_var", "Break the sample down by:",
                              choices = c("What students mainly use AI for" = "purpose_lab",
                                          "Year of study"                   = "year_lab",
                                          "Courses taken this term"         = "load_lab")),
                  plotOutput("pie_plot", height = "420px"),
                  verbatimTextOutput("overview_stats")
                ),
                tags$div(
                  tags$p("Click a card to jump to that research question."),
                  uiOutput("cards_all")
                )
              )
            ),

            # ---- RQ 1 -----------------------------------------------------
            nav_panel(
              "RQ_01 GPA", value = "rq1",
              uiOutput("card_rq1"),
              layout_columns(
                col_widths = c(4, 8),
                tags$div(
                  selectInput("rq1_x", "What to put on the x-axis",
                              choices = c("Hours using AI per week" = "ai_hours_all",
                                          "AI share of study time (%)" = "ai_pct_all")),
                  sliderInput("rq1_xlim", "X-axis range", min = 0, max = x1_max,
                              value = c(0, x1_max), step = 1),
                  sliderInput("rq1_ylim", "GPA axis range", min = 0, max = 4,
                              value = c(0, 4), step = 0.1),
                  checkboxInput("rq1_log", "Log scale on x-axis, log(1 + x)", FALSE),
                  checkboxInput("rq1_fit", "Show straight-line trend", TRUE)
                ),
                plotOutput("rq1_plot", height = "440px")
              ),
              uiOutput("rq1_interp"),
              tags$h6("Regression table (GPA explained by AI use and total study hours)"),
              verbatimTextOutput("rq1_stats")
            ),

            # ---- RQ 2 -----------------------------------------------------
            nav_panel(
              "RQ_02 Purpose", value = "rq2",
              uiOutput("card_rq2"),
              layout_columns(
                col_widths = c(4, 8),
                tags$div(
                  selectInput("rq2_y", "Outcome to compare across groups",
                              choices = c("Term GPA (4.0 scale)"       = "term_gpa",
                                          "Hours using AI per week"    = "ai_hours_all",
                                          "AI share of study time (%)" = "ai_pct_all",
                                          "Total study hours per week" = "study_hours_all")),
                  selectInput("rq2_type", "Plot type",
                              choices = c("Box plot", "Mean and standard error")),
                  sliderInput("rq2_ylim", "Y-axis range", min = 0, max = 4,
                              value = c(0, 4), step = 0.1),
                  checkboxInput("rq2_points", "Show each student as a dot", TRUE)
                ),
                plotOutput("rq2_plot", height = "460px")
              ),
              uiOutput("rq2_interp"),
              tags$h6("Group summary"),
              tableOutput("rq2_table")
            ),

            # ---- RQ 3 -----------------------------------------------------
            nav_panel(
              "RQ_03 Exam week", value = "rq3",
              uiOutput("card_rq3"),
              layout_columns(
                col_widths = c(4, 8),
                tags$div(
                  selectInput("rq3_metric", "What to compare",
                              choices = c("Study hours per week"          = "study",
                                          "Hours using AI per week"       = "ai_hours",
                                          "AI share of study time (%)"    = "ai_pct")),
                  selectInput("rq3_type", "Plot type",
                              choices = c("Paired lines (one line per student)", "Box plots")),
                  sliderInput("rq3_ylim", "Y-axis range", min = 0,
                              max = ceiling(max(survey$study_hours_test, na.rm = TRUE)),
                              value = c(0, ceiling(max(survey$study_hours_test, na.rm = TRUE))),
                              step = 1)
                ),
                plotOutput("rq3_plot", height = "460px")
              ),
              uiOutput("rq3_interp")
            ),

            # ---- Data -----------------------------------------------------
            nav_panel(
              "Data", value = "data",
              tags$p("Sort, search and filter the responses. The table follows the sidebar filters."),
              downloadButton("dl", "Download filtered data (CSV)"),
              tags$br(), tags$br(),
              DT::DTOutput("data_tbl")
            ),

            # ---- About ----------------------------------------------------
            nav_panel(
              "About", value = "about",
              tags$h4("About this survey"),
              tags$p(paste0(
                "Group GAEDSVY surveyed ", N_ALL, " students enrolled in STA304H5 (Fall 2026). ",
                "Respondents reported their term GPA, year of study, number of courses, how many ",
                "hours per week they study, how many of those hours involve AI tools, what they mainly ",
                "use AI for, and the same study/AI hours for a typical week and for an exam week.")),
              tags$h5("Research questions"),
              tags$ul(
                tags$li("RQ_01: Does heavier AI reliance penalize or elevate GPA, holding total study hours fixed?"),
                tags$li("RQ_02: Does performance vary across the main purpose students use AI for?"),
                tags$li("RQ_03: Do students rely more heavily on AI in exam week than in a typical week?")
              ),
              tags$h5("Caveats (please read)"),
              tags$ul(
                tags$li(tags$strong("Single-Observation Leverage in RQ1: "), "The sole valid observation with a term GPA of 0.00 (a student taking only 1.0 course who failed that course) exerts decisive leverage on the regression; excluding this single point shifts the total study-hours slope from statistically significant (p = 0.028) to non-significant (p = 0.056)."),
                tags$li(tags$strong("Selective GPA Nonresponse: "), "22 of 89 respondents did not report a term GPA and are excluded from GPA-based plots and tests, which may introduce nonresponse bias if lower-performing students were less willing to disclose their grades."),
                tags$li(tags$strong("Missing Non-User Baseline in RQ2: "), "The sole AI non-user in the dataset (n = 1) did not report a GPA, leaving the ANOVA without a baseline group to compare AI users against non-users."),
                tags$li(tags$strong("Severe Group Imbalance in RQ2: "), "Among the 67 GPA-reporting respondents, 47 fall into \"Understand concepts\", whereas \"Summarize notes\" (n = 4) and \"Other\" (n = 2) have tiny sample sizes that limit equal-variance checks."),
                tags$li(tags$strong("Retrospective Recall Inconsistency: "), "Because Fall 2026 respondents recalled study habits from Winter 2026, 13 of 81 complete cases reported a whole-term weekly average outside the range bounded by their own typical-week and exam-week hours (e.g., 4.5 whole-term hours/week despite reporting 80 typical and 96 exam-week hours).")
              ),
              tags$h5("How to use this site"),
              tags$p("Use the filters on the left to focus on a subgroup. Every plot, table, test and written interpretation updates automatically. Use the colour palette menu for a colour-blind-friendly view.")
            )
          )
        )
      )
    )
  ),

  tags$div(class = "footer-tag",
           paste0("[ TAG: STA304H5 \u00b7 GROUP GAEDSVY \u00b7 FALL 2026 \u00b7 n=", N_ALL, " ]")),
  tags$script(HTML(rain_js))
)

# ------------------------------------------------------------------------------
# 6. Server
# ------------------------------------------------------------------------------
server <- function(input, output, session) {

  # ---- navigation (hamburger menu / cards / buttons) --------------------------
  observeEvent(input$goto, {
    g <- input$goto
    if (g == "home") {
      nav_select("page", "home")
    } else {
      nav_select("page", "explore")
      nav_select("tabs", g)
    }
  })

  # ---- helpers that depend on inputs -----------------------------------------
  pal <- function(n) rep_len(palettes[[input$palette]], n)

  dat <- reactive({
    survey %>%
      filter(as.character(year_lab) %in% input$f_year,
             is.na(course_load) | (course_load >= input$f_load[1] & course_load <= input$f_load[2]))
  })

  output$n_shown <- renderText(paste0("Showing ", nrow(dat()), " of ", N_ALL, " students"))

  need_rows <- function(d, k = 3) {
    validate(need(nrow(d) >= k, "Not enough students match the current filters. Widen the filters on the left."))
  }

  # ---- reactive "FINDING" lines for the cards ---------------------------------
  findings <- reactive({
    d  <- dat()
    r1 <- fit_rq1(d, "ai_hours_all")
    f1 <- if (is.null(r1)) "Not enough data under the current filters."
          else if (r1$p < 0.05) sprintf("Each extra AI hour/week shifts GPA by %+.2f (p %s).", r1$est, fmt_p(r1$p))
          else if (r1$est <= 0) "No significant linear penalty holding study hours fixed."
          else "No significant linear boost holding study hours fixed."

    r2 <- fit_rq2(d, "term_gpa")
    f2 <- if (is.null(r2)) "Not enough data under the current filters."
          else {
            short <- purpose_map$short[match(r2$top, purpose_map$label)]
            if (r2$p < 0.05) sprintf("%s score highest; ANOVA p < 0.05.", short)
            else sprintf("%s trend higher, but ANOVA p > 0.05.", short)
          }

    s3 <- fit_rq3(d, "study_hours_typical", "study_hours_test")
    a3 <- fit_rq3(d, "ai_pct_typical", "ai_pct_test")
    f3 <- if (is.null(s3) || is.null(a3)) "Not enough data under the current filters."
          else {
            ratio <- s3$mean_tst / s3$mean_typ
            w1 <- if (ratio >= 1.8 && ratio <= 2.2) "double" else if (s3$diff > 0) "rise" else "fall"
            w2 <- if (abs(a3$diff) < 2) "stays flat" else if (a3$diff > 0) "rises" else "falls"
            sprintf("Study hours %s (%+.1fh); AI share %s (%+.1f%%).", w1, s3$diff, w2, a3$diff)
          }
    list(f1 = f1, f2 = f2, f3 = f3)
  })

  rq_titles <- list(
    rq1 = list(tag = "RQ_01", title = "The GPA Association",
               q = "Does heavier AI reliance penalize or elevate GPA?"),
    rq2 = list(tag = "RQ_02", title = "Purpose Stratification",
               q = "Does performance vary across AI use cases?"),
    rq3 = list(tag = "RQ_03", title = "The Exam-Week Surge",
               q = "Do students rely more heavily on AI under exam stress?")
  )
  make_card <- function(id, finding, link = FALSE) {
    r <- rq_titles[[id]]
    card_ui(r$tag, r$title, r$q, finding, if (link) id else NULL)
  }
  output$cards_all <- renderUI({
    f <- findings()
    tagList(make_card("rq1", f$f1, TRUE), make_card("rq2", f$f2, TRUE), make_card("rq3", f$f3, TRUE))
  })
  output$card_rq1 <- renderUI(make_card("rq1", findings()$f1))
  output$card_rq2 <- renderUI(make_card("rq2", findings()$f2))
  output$card_rq3 <- renderUI(make_card("rq3", findings()$f3))

  # ---- Overview -------------------------------------------------------------
  output$pie_plot <- renderPlot({
    d <- dat(); need_rows(d, 1)
    v <- input$pie_var
    pie_title <- c(purpose_lab = "What students mainly use AI for",
                   year_lab    = "Year of study",
                   load_lab    = "Courses taken this term")[[v]]
    tab <- as.data.frame(table(d[[v]]), stringsAsFactors = FALSE)
    names(tab) <- c("grp", "n")
    tab <- tab[tab$n > 0, ]
    tab$grp <- factor(tab$grp, levels = levels(survey[[v]]))
    tab$lab <- ifelse(tab$n / sum(tab$n) >= 0.05, paste0(round(100 * tab$n / sum(tab$n)), "%"), "")
    cols <- setNames(pal(nlevels(survey[[v]])), levels(survey[[v]]))
    ggplot(tab, aes(x = "", y = n, fill = grp)) +
      geom_col(width = 1, colour = "#ffffff", linewidth = 0.6) +
      geom_text(aes(label = lab), position = position_stack(vjust = 0.5),
                colour = "#000000", fontface = "bold", size = 5) +
      coord_polar(theta = "y") +
      scale_fill_manual(values = cols) +
      labs(title = pie_title, subtitle = paste0("Share of the ", sum(tab$n), " students shown"),
           fill = NULL) +
      theme_void(base_size = 14) +
      theme(plot.background = element_rect(fill = "#0b0b0b", colour = NA),
            text = element_text(colour = "#ffffff"),
            plot.title = element_text(face = "bold", size = 16),
            plot.subtitle = element_text(colour = "#bbbbbb"),
            legend.position = "bottom")
  }, bg = "#0b0b0b")

  output$overview_stats <- renderText({
    d <- dat()
    if (nrow(d) == 0) return("[ no students match the filters ]")
    paste0(
      "[ students shown           ] ", nrow(d), " of ", N_ALL, "\n",
      "[ average term GPA         ] ", sprintf("%.2f", mean(d$term_gpa, na.rm = TRUE)), "\n",
      "[ ayg. study hours / week  ] ", sprintf("%.1f", mean(d$study_hours_all, na.rm = TRUE)), "\n",
      "[ avg. AI hours / week     ] ", sprintf("%.1f", mean(d$ai_hours_all, na.rm = TRUE)), "\n",
      "[ avg. AI share of studying] ", sprintf("%.0f%%", mean(d$ai_pct_all, na.rm = TRUE))
    )
  })

  # ---- keep axis sliders sensible when the chosen variable changes -------------
  observeEvent(input$rq1_x, {
    mx <- ceiling(max(survey[[input$rq1_x]], na.rm = TRUE))
    updateSliderInput(session, "rq1_xlim", min = 0, max = mx, value = c(0, mx))
  })
  observeEvent(input$rq2_y, {
    v  <- survey[[input$rq2_y]]
    mn <- floor(min(v, na.rm = TRUE)); mx <- ceiling(max(v, na.rm = TRUE))
    updateSliderInput(session, "rq2_ylim", min = mn, max = mx, value = c(mn, mx),
                      step = if (input$rq2_y == "term_gpa") 0.1 else 1)
  })
  observeEvent(input$rq3_metric, {
    def <- rq3_defs[[input$rq3_metric]]
    mx  <- ceiling(max(survey[[def$typ]], survey[[def$tst]], na.rm = TRUE))
    updateSliderInput(session, "rq3_ylim", min = 0, max = mx, value = c(0, mx))
  })

  # ---- RQ 1: scatter plot + regression -----------------------------------------
  rq1_df <- reactive({
    x <- input$rq1_x
    dat() %>% filter(!is.na(term_gpa), !is.na(.data[[x]]))
  })

  output$rq1_plot <- renderPlot({
    d <- rq1_df(); need_rows(d, 3)
    x <- input$rq1_x
    req(input$rq1_xlim, input$rq1_ylim)
    use_log <- isTRUE(input$rq1_log)
    d$xp <- if (use_log) log1p(d[[x]]) else d[[x]]
    xlim <- if (use_log) log1p(input$rq1_xlim) else input$rq1_xlim
    lv   <- levels(survey$year_lab)
    g <- ggplot(d, aes(x = xp, y = term_gpa, colour = year_lab)) +
      geom_point(size = 3.2, alpha = 0.9) +
      scale_colour_manual(values = setNames(pal(length(lv)), lv)) +
      coord_cartesian(xlim = xlim, ylim = input$rq1_ylim) +
      labs(title = "GPA versus AI use",
           subtitle = paste0("Each dot is one student (n = ", nrow(d), ")"),
           x = paste0(var_labels[[x]], if (use_log) " (log scale)" else ""),
           y = var_labels[["term_gpa"]], colour = "Year of study") +
      theme_term()
    if (use_log) {
      brks <- c(0, 1, 2, 5, 10, 20, 40, 80)
      brks <- brks[brks <= input$rq1_xlim[2]]
      g <- g + scale_x_continuous(breaks = log1p(brks), labels = brks)
    }
    if (isTRUE(input$rq1_fit) && nrow(d) >= 4) {
      g <- g + geom_smooth(aes(group = 1), method = "lm", formula = y ~ x, se = TRUE,
                           colour = "#ffffff", fill = "#ffffff", alpha = 0.15, linewidth = 0.9)
    }
    g
  }, bg = "#0b0b0b")

  output$rq1_stats <- renderPrint({
    r <- fit_rq1(rq1_df(), input$rq1_x)
    validate(need(!is.null(r), "Not enough data under the current filters to fit the model."))
    co <- round(r$coefs, 4)
    rownames(co) <- c("Intercept", var_labels[[input$rq1_x]], "Total study hours per week")
    print(co)
    cat("\nStudents used:", r$n, "   R-squared:", round(r$r2, 3), "\n")
  })

  output$rq1_interp <- renderUI({
    r <- fit_rq1(rq1_df(), input$rq1_x)
    if (is.null(r)) {
      return(tags$div(class = "interp", tags$h6("[ INTERPRETATION ]"),
                      tags$p("There are too few students with a GPA under the current filters to estimate a trend.")))
    }
    share <- input$rq1_x == "ai_pct_all"
    k     <- if (share) 10 else 1
    unit  <- if (share) "10 percentage-point increase in the share of study time spent with AI"
             else "extra hour of AI use per week"
    est <- r$est * k; lo <- r$lo * k; hi <- r$hi * k
    verdict <- if (r$p < 0.05) {
      if (est > 0) "That is a statistically detectable boost: it is unlikely to be pure chance."
      else "That is a statistically detectable drop: it is unlikely to be pure chance."
    } else {
    "Insufficient evidence to conclude whether AI affects GPA"
          }
    tags$div(
      class = "interp", tags$h6("[ INTERPRETATION ]"),
      tags$p(sprintf(paste0("Among the %d students shown who reported a GPA, comparing students who study the same ",
                            "total number of hours, each %s goes with a GPA that is %.2f points %s ",
                            "(95%% plausible range: %.2f to %.2f; p = %s)."),
                     r$n, unit, abs(est), if (est >= 0) "higher" else "lower", lo, hi, fmt_p(r$p))),
      tags$p(verdict),
      tags$p(tags$em("The straight line on the plot is the simple trend; the numbers above also account for study hours."))
    )
  })

  # ---- RQ 2: GPA (or another outcome) by purpose ---------------------------------
  rq2_df <- reactive({
    y <- input$rq2_y
    d <- dat() %>% filter(!is.na(.data[[y]]), !is.na(purpose_lab))
    n_by <- table(d$purpose_lab)
    present <- levels(survey$purpose_lab)[levels(survey$purpose_lab) %in% names(n_by)[n_by > 0]]
    labs <- paste0(present, "\n(n = ", as.integer(n_by[present]), ")")
    d$grp <- factor(as.character(d$purpose_lab), levels = present, labels = labs)
    d
  })

  output$rq2_plot <- renderPlot({
    d <- rq2_df(); need_rows(d, 3)
    req(input$rq2_ylim)
    y <- input$rq2_y
    cols <- setNames(pal(nlevels(d$grp)), levels(d$grp))
    g <- ggplot(d, aes(x = grp, y = .data[[y]], fill = grp))
    g <- switch(input$rq2_type,
      "Box plot" = g + geom_boxplot(alpha = 0.45, colour = "#ffffff", outlier.shape = NA),
      g + stat_summary(fun.data = mean_se, geom = "errorbar", width = 0.25, colour = "#ffffff") +
          stat_summary(fun = mean, geom = "point", size = 5, shape = 21, colour = "#ffffff")
    )
    if (isTRUE(input$rq2_points)) {
      g <- g + geom_jitter(width = 0.15, height = 0, size = 2.2, alpha = 0.85, colour = "#ffffff")
    }
    g + scale_fill_manual(values = cols, guide = "none") +
      coord_cartesian(ylim = input$rq2_ylim) +
      labs(title = paste0(var_labels[[y]], " by main use of AI"),
           subtitle = "Small groups (low n) should be read with caution",
           x = "What the student mainly uses AI for", y = var_labels[[y]]) +
      theme_term() + theme(axis.text.x = element_text(size = 10))
  }, bg = "#0b0b0b")

  output$rq2_table <- renderTable({
    d <- rq2_df(); y <- input$rq2_y
    validate(need(nrow(d) > 0, "No students match the current filters."))
    d %>% group_by(`Main use of AI` = purpose_lab) %>%
      summarise(Students = n(),
                Average = round(mean(.data[[y]]), 2),
                `Std. deviation` = round(sd(.data[[y]]), 2), .groups = "drop") %>%
      as.data.frame()
  }, digits = 2)

  output$rq2_interp <- renderUI({
    y <- input$rq2_y
    r <- fit_rq2(dat(), y)
    if (is.null(r)) {
      return(tags$div(class = "interp", tags$h6("[ INTERPRETATION ]"),
                      tags$p("Not enough students in at least two groups to compare them under the current filters.")))
    }
    verdict <- if (r$p < 0.05) {
      "The differences between groups are larger than we would expect from random variation alone."
    } else {
      "The differences between groups are small enough that they could easily be random. We cannot conclude that purpose matters."
    }
    tags$div(
      class = "interp", tags$h6("[ INTERPRETATION ]"),
      tags$p(sprintf("Comparing %d groups (%d students), the group with the highest average %s is \"%s\". A one-way ANOVA gives p = %s.",
                     r$k, r$n, tolower(var_labels[[y]]), r$top, fmt_p(r$p))),
      tags$p(verdict),
      tags$p(tags$em("Groups with fewer than 2 students are left out of the test."))
    )
  })

  # ---- RQ 3: typical week vs exam week ------------------------------------------
  output$rq3_plot <- renderPlot({
    def <- rq3_defs[[input$rq3_metric]]
    d <- dat()
    d <- d[complete.cases(d[, c(def$typ, def$tst)]), ]
    need_rows(d, 3)
    req(input$rq3_ylim)
    n <- nrow(d)
    lv <- c("Typical week", "Exam week")
    long <- data.frame(
      id     = rep(seq_len(n), 2),
      period = factor(rep(lv, each = n), levels = lv),
      value  = c(d[[def$typ]], d[[def$tst]]),
      change = rep(ifelse(d[[def$tst]] > d[[def$typ]], "Went up",
                          ifelse(d[[def$tst]] < d[[def$typ]], "Went down", "No change")), 2)
    )
    means <- data.frame(period = factor(lv, levels = lv),
                        value = c(mean(d[[def$typ]]), mean(d[[def$tst]])))
    cp <- pal(6)
    if (grepl("^Paired", input$rq3_type)) {
      g <- ggplot(long, aes(x = period, y = value, group = id, colour = change)) +
        geom_line(alpha = 0.5) + geom_point(size = 2.4, alpha = 0.8) +
        geom_line(data = means, aes(x = period, y = value, group = 1),
                  inherit.aes = FALSE, colour = "#ffffff", linewidth = 2) +
        geom_point(data = means, aes(x = period, y = value),
                   inherit.aes = FALSE, colour = "#ffffff", size = 5) +
        scale_colour_manual(values = c("Went up" = cp[1], "Went down" = cp[3], "No change" = cp[4])) +
        labs(colour = "Student's change", caption = "Thick white line = group average")
    } else {
      g <- ggplot(long, aes(x = period, y = value, fill = period)) +
        geom_boxplot(alpha = 0.45, colour = "#ffffff", outlier.shape = NA) +
        geom_jitter(width = 0.12, height = 0, size = 2, alpha = 0.8, colour = "#ffffff") +
        scale_fill_manual(values = c("Typical week" = cp[1], "Exam week" = cp[2]), guide = "none")
    }
    g + coord_cartesian(ylim = input$rq3_ylim) +
      labs(title = paste0(def$label, ": typical week vs exam week"),
           subtitle = paste0(n, " students answered both questions"),
           x = NULL, y = def$label) +
      theme_term()
  }, bg = "#0b0b0b")

  output$rq3_interp <- renderUI({
    def <- rq3_defs[[input$rq3_metric]]
    r <- fit_rq3(dat(), def$typ, def$tst)
    if (is.null(r)) {
      return(tags$div(class = "interp", tags$h6("[ INTERPRETATION ]"),
                      tags$p("Too few students answered both the typical-week and exam-week questions under the current filters.")))
    }
    verdict <- if (is.na(r$p)) {
      "Every student reported the same change, so a test is not meaningful."
    } else if (r$p < 0.05) {
      "Evidence suggests that there is a difference between the AI use proportion in typical weeks (excluding term-test weeks) and term-test weeks."
    } else {
      "Insufficient evidence to conlude that there is a difference between the AI use proportion in typical weeks (excluding term-test weeks) and term-test weeks."
    }
    tags$div(
      class = "interp", tags$h6("[ INTERPRETATION ]"),
      tags$p(sprintf(paste0("Among the %d students who answered both questions, the average of \"%s\" went from %.1f in a typical week ",
                            "to %.1f in exam week, a change of %+.1f %s (95%% plausible range: %.1f to %.1f; paired t-test p = %s)."),
                     r$n, tolower(def$label), r$mean_typ, r$mean_tst, r$diff, def$unit,
                     r$lo, r$hi, fmt_p(r$p))),
      tags$p(verdict),
      tags$p(sprintf("%d students reported an increase and %d a decrease.", r$up, r$down))
    )
  })

  # ---- Data table ---------------------------------------------------------------
  tbl_data <- reactive({
    dat() %>%
      transmute(
        `Year of study`              = year_lab,
        `Courses this term`          = course_load,
        `Term GPA`                   = term_gpa,
        `Study hours / week`         = study_hours_all,
        `AI hours / week`            = ai_hours_all,
        `AI share of studying (%)`   = round(ai_pct_all, 1),
        `Main use of AI`             = purpose_lab,
        `Study hours (typical week)` = study_hours_typical,
        `AI hours (typical week)`    = ai_hours_typical,
        `Study hours (exam week)`    = study_hours_test,
        `AI hours (exam week)`       = ai_hours_test
      )
  })

  output$data_tbl <- DT::renderDT(
    DT::datatable(tbl_data(), rownames = FALSE, filter = "top",
                  options = list(pageLength = 10, scrollX = TRUE))
  )

  output$dl <- downloadHandler(
    filename = function() "sta304_filtered_survey.csv",
    content  = function(file) write.csv(tbl_data(), file, row.names = FALSE)
  )
}

shinyApp(ui, server)
