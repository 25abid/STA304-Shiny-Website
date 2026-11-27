# =============================================================================
# Statistically Employed | STA304H5 Fall 2026
# "Can Students Tell When AI Is Wrong?"
# A Shiny website for our survey on students' confidence in evaluating
# the accuracy of AI-generated information. One tab per research question.
# =============================================================================

library(shiny)
library(bslib)
library(ggplot2)
library(DT)


# -----------------------------------------------------------------------------
# 1. LOAD THE DATA AND SET UP READABLE NAMES
# -----------------------------------------------------------------------------

survey <- read.csv("survey_app.csv", stringsAsFactors = FALSE)

# The five 0 to 10 questions: readable name = column name in the CSV
questions <- c(
  "Checking AI information"   = "ai_info_verification",
  "Confidence in AI accuracy" = "ai_result_accuracy_confidence",
  "Trust in AI information"   = "ai_info_trust",
  "AI use for school"         = "ai_academic_use",
  "AI use in personal life"   = "ai_personal_use"
)

# The three background questions we can split people by
groups <- c(
  "Student status" = "student_status",
  "Gender"         = "gender",
  "Program"        = "program"
)

# Turn a column name into its readable name, e.g. "ai_info_trust" -> "Trust in AI information"
nice <- function(col) names(c(questions, groups))[match(col, c(questions, groups))]

# Same, but lower-case for use mid-sentence (keeps "AI" in capitals)
low <- function(text) ifelse(startsWith(text, "AI"), text,
                             paste0(tolower(substr(text, 1, 1)), substring(text, 2)))

# Colour themes the visitor can pick from. Each one recolours the whole site AND the charts.
#   bg = page background, fg = text, main = main chart colour, accent = highlight colour,
#   chart = colours used for groups in charts (main first, then a darker accent for lines)
themes <- list(
  "Ink + Ochre"       = list(bg = "#F8F5EC", fg = "#202938", main = "#2D4E73", accent = "#D5A342",
                             chart = c("#2D4E73", "#C4912F", "#8A9BA8", "#6B8F71", "#B5654A")),
  "Petrol + Apricot"  = list(bg = "#FAF6EF", fg = "#182B32", main = "#176B70", accent = "#F2B380",
                             chart = c("#176B70", "#E0965A", "#5E7F86", "#B86B4B", "#8FB3AC")),
  "Plum + Sage"       = list(bg = "#F7F5F1", fg = "#2E2336", main = "#694572", accent = "#B9C9AE",
                             chart = c("#694572", "#7F9A72", "#A27FA8", "#C9A27E", "#4F6B5A")),
  "Colour-blind safe" = list(bg = "#FFFFFF", fg = "#1A1A1A", main = "#0072B2", accent = "#E69F00",
                             chart = c("#0072B2", "#E69F00", "#009E73", "#CC79A7", "#56B4E9"))
)

# Build a bslib theme from one of the colour themes above
make_theme <- function(t) {
  bs_theme(version = 5, bg = t$bg, fg = t$fg, primary = t$main, secondary = t$accent,
           base_font = font_collection("Segoe UI", "Helvetica Neue", "Arial", "sans-serif"))
}


# -----------------------------------------------------------------------------
# 2. SMALL HELPER FUNCTIONS
# -----------------------------------------------------------------------------

# Write a p-value nicely
fmt_p <- function(p) {
  if (is.na(p)) return("not available")
  if (p < 0.001) "p < 0.001" else paste0("p = ", formatC(p, format = "f", digits = 3))
}

# Turn a p-value into plain words
evidence <- function(p) {
  if (is.na(p)) "could not be tested"
  else if (p < 0.01) "strong evidence"
  else if (p < 0.05) "evidence"
  else if (p < 0.10) "only weak evidence"
  else "no clear evidence"
}

# Helpers for writing the "What this means" text as HTML
b    <- function(x) paste0("<b>", x, "</b>")                                         # bold
safe <- function(x) gsub(" < ", " &lt; ", x)                                         # show "p < 0.001" safely
say  <- function(...) HTML(safe(paste0("<p>", ..., "</p>")))                        # a paragraph
note <- function(...) HTML(safe(paste0("<p class='small text-muted'>", ..., "</p>")))  # a grey side note
li   <- function(...) paste0("<li>", ..., "</li>")                                   # one bullet point
ul   <- function(...) HTML(safe(paste0("<ul>", paste0(unlist(list(...)), collapse = ""), "</ul>")))

# The shaded interpretation box under each result
meaning_box <- function(id) div(class = "meaning", h6("Interpretation"), uiOutput(id))

# Cards: one for the options on the left, one for the figure and results on the right
controls <- function(...) card(fill = FALSE, card_header("Plot options"), card_body(...))
results  <- function(title, ...) card(fill = FALSE, card_header(title), card_body(...))

# The coloured banner at the top of each tab
question_banner <- function(label, question) {
  h4(class = "section-title", if (startsWith(label, "RQ")) paste0(label, ": ", question) else question)
}

# Whole-number axis breaks for counts (no "2.5 students")
whole <- function(lim) unique(floor(pretty(lim)))

# Shared look for every ggplot
plot_theme <- theme_minimal(base_size = 15) +
  theme(plot.title = element_text(face = "bold"),
        panel.grid.minor = element_blank(),
        legend.position = "bottom")


# -----------------------------------------------------------------------------
# 3. THE PAGE LAYOUT (what the visitor sees)
# -----------------------------------------------------------------------------

ui <- page_sidebar(

  # ---- The heading bar ----
  title = div(class = "app-header",
              div(class = "app-title", "Students' Confidence in Evaluating AI-Generated Information"),
              div(class = "app-subtitle", "STA304H5 Group Project, Fall 2026  |  Statistically Employed")),

  theme = make_theme(themes[[1]]),

  # The look of the header, banners and boxes. Colours come from the chosen theme (var(--bs-...)).
  tags$head(tags$style(HTML("
    .app-header    { background: var(--bs-body-color); color: var(--bs-body-bg); padding: 14px 24px !important; }
    .app-title     { font-size: 1.45rem; font-weight: 600; }
    .app-subtitle  { font-size: 0.9rem; opacity: 0.8; }
    .section-title { margin: 6px 0 14px 0; font-weight: 600; }
    .meaning       { background: rgba(var(--bs-primary-rgb), 0.06); border-radius: 6px;
                     padding: 12px 16px; margin-top: 12px; }
    .meaning h6    { font-weight: 700; margin-bottom: 6px; }
    .tbl-label     { font-weight: 600; margin-top: 10px; }
    .stat-tile     { background: var(--bs-body-bg); border: 1px solid rgba(var(--bs-body-color-rgb), 0.15);
                     border-radius: 6px; padding: 10px 14px; }
    .stat-tile .num { font-size: 1.7rem; font-weight: 700; color: var(--bs-primary); }
    .stat-tile .lbl { font-size: 0.85rem; opacity: 0.75; }
    .app-footer    { font-size: 0.8rem; opacity: 0.65; text-align: center; padding: 8px 0 2px 0; }
  "))),

  # ---- Left sidebar: filters + colours (they apply to every tab) ----
  sidebar = sidebar(
    width = 280,
    h5("Filter respondents"),
    p(class = "small text-muted", "Leave a box empty to include everyone, or pick one or more groups. Every tab updates."),
    selectizeInput("f_status", "Student status", choices = sort(unique(survey$student_status)),
                   multiple = TRUE, options = list(placeholder = "All")),
    selectizeInput("f_gender", "Gender", choices = sort(unique(survey$gender)),
                   multiple = TRUE, options = list(placeholder = "All")),
    selectizeInput("f_program", "Program", choices = sort(unique(survey$program)),
                   multiple = TRUE, options = list(placeholder = "All")),
    actionButton("reset", "Clear filters", class = "btn-sm btn-outline-primary"),
    hr(),
    selectInput("palette", "Colour theme", choices = names(themes))
  ),

  # ---- Main area: one tab per research question ----
  navset_card_underline(

    # TAB: Overview -------------------------------------------------------
    nav_panel(
      "Overview",
      question_banner("Overview", "Who answered, and how did they answer each question?"),
      layout_columns(
        col_widths = c(4, 4, 4), fill = FALSE,
        div(class = "stat-tile", div(class = "num", textOutput("tile_n", inline = TRUE)),
            div(class = "lbl", "responses shown")),
        div(class = "stat-tile", div(class = "num", textOutput("tile_conf", inline = TRUE)),
            div(class = "lbl", "average confidence in AI accuracy (0 to 10)")),
        div(class = "stat-tile", div(class = "num", textOutput("tile_check", inline = TRUE)),
            div(class = "lbl", "average checking of AI information (0 to 10)"))
      ),
      br(),
      navset_pill(
        nav_panel(
          "Charts",
          br(),
          layout_columns(
            col_widths = c(3, 9),
            controls(
              selectInput("o_var", "Which question?", choices = questions),
              radioButtons("o_type", "Chart type",
                           choices = c("How many gave each score" = "bar",
                                       "Box plot by group" = "box")),
              conditionalPanel("input.o_type == 'box'",
                selectInput("o_group", "Split by", choices = groups)),
              sliderInput("o_xlim", "Score axis range", 0, 10, c(0, 10), step = 1),
              conditionalPanel("input.o_type == 'bar'",
                sliderInput("o_ymax", "Count axis maximum", 2, 20, 12, step = 1))
            ),
            results("Distribution of responses",
              plotOutput("o_plot", height = "390px"),
              tableOutput("o_stats"),
              meaning_box("o_text")
            )
          )
        ),
        nav_panel(
          "Data table",
          br(),
          p(class = "small text-muted", "Search, sort and page through the responses that match your filters."),
          DTOutput("data_table")
        )
      )
    ),

    # TAB: RQ1 ------------------------------------------------------------
    nav_panel(
      "RQ1: AI use & confidence",
      question_banner("RQ1", "Does confidence in evaluating AI information differ with how often students use AI?"),
      layout_columns(
        col_widths = c(3, 9),
        controls(
          selectInput("r1_x", "Which kind of AI use?",
                      choices = questions[c("AI use for school", "AI use in personal life")]),
          checkboxInput("r1_line", "Show the straight-line trend", TRUE),
          sliderInput("r1_xlim", "Horizontal axis range", 0, 10, c(0, 10), step = 1),
          sliderInput("r1_ylim", "Vertical axis range", 0, 10, c(0, 10), step = 1)
        ),
        results("Confidence in AI accuracy by frequency of AI use",
          plotOutput("r1_plot", height = "410px"),
          h6(class = "tbl-label", "Test results"),
              tableOutput("r1_tests"),
          meaning_box("r1_text")
        )
      )
    ),

    # TAB: RQ2 ------------------------------------------------------------
    nav_panel(
      "RQ2: How confident?",
      question_banner("RQ2", "How confident are STA304H5 students in evaluating the accuracy of AI information?"),
      navset_pill(
        nav_panel(
          "All students",
          br(),
          layout_columns(
            col_widths = c(3, 9),
            controls(
              numericInput("q2_mu", "Compare the average with (5 = middle of the scale)",
                           value = 5, min = 0, max = 10, step = 0.5),
              sliderInput("q2_xlim", "Score axis range", 0, 10, c(0, 10), step = 1)
            ),
            results("Confidence in AI accuracy",
              plotOutput("q2_plot", height = "360px"),
              h6(class = "tbl-label", "Test results"),
              tableOutput("q2_tests"),
              meaning_box("q2_text")
            )
          )
        ),
        nav_panel(
          "Compare groups side by side",
          br(),
          layout_columns(
            col_widths = c(3, 9),
            controls(
              selectInput("g_y", "Which question?", choices = questions,
                          selected = "ai_result_accuracy_confidence"),
              selectInput("g_g", "Compare by", choices = groups),
              radioButtons("g_type", "Chart type",
                           choices = c("Box plot with every student" = "box",
                                       "Average with 95% confidence interval" = "mean")),
              sliderInput("g_ylim", "Score axis range", 0, 10, c(0, 10), step = 1)
            ),
            results("Comparison between student groups",
              plotOutput("g_plot", height = "360px"),
              h6(class = "tbl-label", "Test results"),
              tableOutput("g_tests"),
              h6(class = "tbl-label", "Assumption checks"),
              tableOutput("g_checks"),
              meaning_box("g_text")
            )
          )
        )
      )
    ),

    # TAB: RQ3 ------------------------------------------------------------
    nav_panel(
      "RQ3: How often do students check?",
      question_banner("RQ3", "How often do students verify AI information, and does checking go with confidence?"),
      navset_pill(
        nav_panel(
          "How often",
          br(),
          layout_columns(
            col_widths = c(3, 9),
            controls(
              numericInput("q3_mu", "Compare the average with (5 = middle of the scale)",
                           value = 5, min = 0, max = 10, step = 0.5),
              sliderInput("q3_xlim", "Score axis range", 0, 10, c(0, 10), step = 1)
            ),
            results("Frequency of checking AI information",
              plotOutput("q3_plot", height = "360px"),
              h6(class = "tbl-label", "Test results"),
              tableOutput("q3_tests"),
              meaning_box("q3_text")
            )
          )
        ),
        nav_panel(
          "Checking vs confidence",
          br(),
          layout_columns(
            col_widths = c(3, 9),
            controls(
              p(class = "small", "Our main question: do students who check AI information more often feel more confident judging whether it is accurate?"),
              checkboxInput("r3_line", "Show the straight-line trend", TRUE),
              sliderInput("r3_xlim", "Horizontal axis range", 0, 10, c(0, 10), step = 1),
              sliderInput("r3_ylim", "Vertical axis range", 0, 10, c(0, 10), step = 1)
            ),
            results("Confidence in AI accuracy by frequency of checking",
              plotOutput("r3_plot", height = "410px"),
              h6(class = "tbl-label", "Test results"),
              tableOutput("r3_tests"),
              meaning_box("r3_text")
            )
          )
        )
      )
    ),

    # TAB: Regression -----------------------------------------------------
    nav_panel(
      "Regression",
      question_banner("Model", "Which answers predict confidence, when we look at them all together?"),
      navset_pill(
        nav_panel(
          "Results",
          br(),
          layout_columns(
            col_widths = c(3, 9),
            controls(
              p(class = "small", strong("Outcome: "), "Confidence in AI accuracy"),
              checkboxGroupInput("m_x", "Predictors in the model",
                                 choices = questions[names(questions) != "Confidence in AI accuracy"],
                                 selected = questions[names(questions) != "Confidence in AI accuracy"]),
              sliderInput("m_xlim", "Effect axis range", -2, 2, c(-1, 1.5), step = 0.25)
            ),
            results("Multiple linear regression estimates",
              plotOutput("m_plot", height = "330px"),
              h6(class = "tbl-label", "Model results"),
              tableOutput("m_table"),
              meaning_box("m_text")
            )
          )
        ),
        nav_panel(
          "Assumption checks",
          br(),
          layout_columns(
            col_widths = c(3, 9),
            controls(
              p(class = "small", "These check whether the regression model can be trusted."),
              radioButtons("a_plot", "Which check to show",
                           choices = c("Residuals vs fitted (equal spread?)" = "rvf",
                                       "Normal Q-Q plot (normal residuals?)" = "qq",
                                       "Scale-location (equal spread?)" = "sl",
                                       "Cook's distance (influential students?)" = "cook"))
            ),
            results("Regression diagnostics",
              plotOutput("a_plot_out", height = "370px"),
              h6(class = "tbl-label", "Assumption checks"),
              tableOutput("a_table"),
              meaning_box("a_text")
            )
          )
        )
      )
    ),

    # TAB: About ------------------------------------------------------------
    nav_panel(
      "About",
      question_banner("About", "Our survey, how we collected it, and what to keep in mind"),
      h4("Our project"),
      p("We are ", strong("Statistically Employed"), " (Abdulkader Alturkmani, Khizar Aqil, Muaaz Malik and Shafay Kamran).",
        " We asked STA304H5 students how they use AI tools and how confident they are in judging whether",
        " AI-generated information is accurate."),
      h4("The survey"),
      p("Target population: STA304H5 students in Fall 2026. Five questions used a 0 to 10 scale:"),
      tags$ul(
        tags$li(strong("Checking AI information:"), " how often they verify AI output using prior knowledge or independent research (0 = never, 10 = always)."),
        tags$li(strong("Confidence in AI accuracy:"), " how confident they are in evaluating whether AI information is accurate (0 = not at all, 10 = extremely). This is our main outcome."),
        tags$li(strong("Trust in AI information:"), " how much they trust AI information in general (0 = not at all, 10 = completely)."),
        tags$li(strong("AI use for school"), " and ", strong("AI use in personal life:"), " how often they use AI for each (0 = never, 10 = for everything).")
      ),
      p("We also asked gender, student status (domestic or international) and program."),
      h4("How the data was collected"),
      p("The Google Form was shared on Piazza and in STA304 group chats. People chose whether to answer, so this works",
        " like a voluntary-response sample. We received ", nrow(survey), " responses, fewer than the 50 we aimed for."),
      h4("Methods"),
      tags$ul(
        tags$li(strong("RQ1 and checking vs confidence:"), " Spearman and Pearson correlation tests. Spearman is our main result because the answers are 0 to 10 ratings that may not be normally distributed."),
        tags$li(strong("RQ2 and RQ3:"), " a one-sample t-test comparing the average with the middle of the scale, or a Wilcoxon signed-rank test when a Shapiro-Wilk check shows the scores are not normal."),
        tags$li(strong("Comparing groups:"), " Welch's t-test for two groups or Welch's ANOVA for three or more, after checking normality (Shapiro-Wilk) and equal spread (Brown-Forsythe). A rank-based test (Wilcoxon or Kruskal-Wallis) is used when normality does not hold. Groups with fewer than 3 students are left out of tests."),
        tags$li(strong("Regression:"), " multiple linear regression of confidence on checking, trust, AI use for school and AI use in personal life, with residual plots, a Q-Q plot, Shapiro-Wilk, Breusch-Pagan, VIF and Cook's distance as assumption checks."),
        tags$li("How often students use AI is kept as a 0 to 10 number throughout, not split into categories. All tests use a 5% significance level.")
      ),
      h4("What changed since our proposal"),
      tags$ul(
        tags$li("Our final survey used 0 to 10 scales (instead of 1 to 5) after TA feedback, so there is more variation to analyse."),
        tags$li("Following TA feedback, how often students use AI is treated as a number from 0 to 10, not split into categories.",
                " Because of this, RQ1 uses a correlation test instead of a chi-squared test, and RQ2 and RQ3 compare averages",
                " instead of proportions. No cut-offs were invented."),
        tags$li("We added comparisons between domestic and international students and between genders, as the TA suggested."),
        tags$li("The multiple linear regression from our proposal is included, with assumption checks for every test."),
        tags$li("Scatterplots show each answer at its real value; repeated answers are shown with bigger dots instead of jitter.")
      ),
      h4("Things to keep in mind"),
      tags$ul(
        tags$li("With only ", nrow(survey), " responses, tests have limited power. \"No clear evidence\" does not prove there is no effect."),
        tags$li("People chose to answer, so results may not represent all STA304H5 students."),
        tags$li("Answers are self-reported. Feeling confident is not the same as actually catching AI mistakes."),
        tags$li("Correlation and regression show association, not cause and effect."),
        tags$li("Filtering makes the sample smaller, so results for small subgroups are less reliable.")
      )
    )
  ),

  div(class = "app-footer",
      paste0("Data: our survey of STA304H5 students, Fall 2026 (n = ", nrow(survey), ")"))
)


# -----------------------------------------------------------------------------
# 4. THE SERVER (what the app calculates)
# -----------------------------------------------------------------------------

server <- function(input, output, session) {

  # ---- Filters ----------------------------------------------------------------

  # Keep only the students in the chosen groups. An empty dropdown means "everyone".
  # Every output below uses filtered(), which is how the filters reach every tab.
  filtered <- reactive({
    keep <- rep(TRUE, nrow(survey))
    if (length(input$f_status))  keep <- keep & survey$student_status %in% input$f_status
    if (length(input$f_gender))  keep <- keep & survey$gender %in% input$f_gender
    if (length(input$f_program)) keep <- keep & survey$program %in% input$f_program
    survey[keep, ]
  })

  # Stop with a friendly message if too few students are left
  need_n <- function(d, k) {
    validate(need(nrow(d) >= k, paste0("Only ", nrow(d), " response(s) match your filters. ",
                                      "Remove a filter to see this result.")))
  }

  # Chart colours from the chosen theme
  pal <- reactive(themes[[input$palette]]$chart)

  # Chart look that matches the site: same background and text colour as the chosen theme
  pt <- reactive({
    t <- themes[[input$palette]]
    plot_theme + theme(plot.background = element_rect(fill = t$bg, colour = NA),
                       legend.background = element_rect(fill = t$bg, colour = NA),
                       text = element_text(colour = t$fg),
                       axis.text = element_text(colour = t$fg),
                       panel.grid.major = element_line(colour = adjustcolor(t$fg, alpha.f = 0.12)))
  })

  # Recolour the whole site when a new colour theme is picked
  observeEvent(input$palette, {
    session$setCurrentTheme(make_theme(themes[[input$palette]]))
  }, ignoreInit = TRUE)

  observeEvent(input$reset, {
    updateSelectizeInput(session, "f_status", selected = character(0))
    updateSelectizeInput(session, "f_gender", selected = character(0))
    updateSelectizeInput(session, "f_program", selected = character(0))
  })

  # The three summary numbers on the Overview tab
  output$tile_n     <- renderText(paste(nrow(filtered()), "of", nrow(survey)))
  output$tile_conf  <- renderText(if (nrow(filtered())) round(mean(filtered()$ai_result_accuracy_confidence), 1) else "-")
  output$tile_check <- renderText(if (nrow(filtered())) round(mean(filtered()$ai_info_verification), 1) else "-")


  # ---- Reusable pieces: scatter + correlation (used by RQ1 and RQ3) ------------

  scatter_plot <- function(d, x, y, show_line, xlim, ylim) {
    need_n(d, 3)
    p <- ggplot(d, aes(x = .data[[x]], y = .data[[y]])) +
      # geom_count draws a bigger dot where several students gave the same pair of answers,
      # so every dot stays at the real values (no jitter)
      geom_count(colour = pal()[1], alpha = 0.85) +
      scale_size_area(max_size = 10, breaks = 1:5, name = "Students at this point") +
      scale_x_continuous(breaks = 0:10) + scale_y_continuous(breaks = 0:10) +
      coord_cartesian(xlim = xlim, ylim = ylim) +
      labs(title = paste(nice(y), "vs", low(nice(x))),
           x = paste(nice(x), "(0 to 10)"), y = paste(nice(y), "(0 to 10)")) +
      pt()
    if (show_line) {
      p <- p + geom_smooth(method = "lm", formula = y ~ x, colour = pal()[2], fill = pal()[2], alpha = 0.15)
    }
    p
  }

  cor_tests <- function(d, x, y) {
    need_n(d, 4)
    a <- d[[x]]; b <- d[[y]]
    validate(need(sd(a) > 0 && sd(b) > 0,
                  "Everyone shown gave the same answer on one question, so there is nothing to test."))
    list(sp = suppressWarnings(cor.test(a, b, method = "spearman", exact = FALSE)),
         pe = cor.test(a, b, method = "pearson"), n = length(a), x = x, y = y)
  }

  cor_table <- function(t) {
    data.frame(Test = c("Spearman rank correlation (main result)", "Pearson correlation"),
               Correlation = c(t$sp$estimate, t$pe$estimate),
               `p-value` = c(fmt_p(t$sp$p.value), fmt_p(t$pe$p.value)),
               Students = t$n, check.names = FALSE)
  }

  cor_text <- function(t) {
    r <- unname(t$sp$estimate); p <- t$sp$p.value
    strength <- if (abs(r) < 0.1) "almost no" else if (abs(r) < 0.3) "a weak" else if (abs(r) < 0.5) "a moderate" else "a strong"
    tagList(
      say("The Spearman test finds ", b(paste(strength, if (r > 0) "positive" else "negative")),
          " relationship (r = ", round(r, 2), ", ", fmt_p(p), "), so there is ", b(evidence(p)),
          " that the two are linked."),
      if (p < 0.05) say("Direction: students who score ", b("higher"), " on ", low(nice(t$x)),
                        " tend to score ", b(if (r > 0) "higher" else "lower"), " on ", low(nice(t$y)), "."),
      note("We use Spearman because it only needs the answers to be ranked, not normally distributed. ",
           "Each dot sits at the exact answers students gave; bigger dots mean more students gave that pair. ",
           "This shows association, not cause and effect.")
    )
  }


  # ---- Reusable pieces: one-sample test (used by RQ2 and RQ3) -----------------

  level_tests <- function(d, var, mu) {
    need_n(d, 3)
    x <- d[[var]]
    validate(need(sd(x) > 0, "Everyone shown gave the same answer, so there is nothing to test."))
    validate(need(!is.na(mu), "Enter a number from 0 to 10."))
    list(x = x, var = var, mu = mu, sw = shapiro.test(x)$p.value,
         tt = t.test(x, mu = mu),
         wt = suppressWarnings(wilcox.test(x, mu = mu, exact = FALSE)))
  }

  level_plot <- function(t, xlim) {
    ggplot(data.frame(score = t$x), aes(score)) +
      geom_bar(fill = pal()[1], width = 0.8) +
      geom_vline(xintercept = mean(t$x), colour = pal()[2], linewidth = 1.3) +
      geom_vline(xintercept = t$mu, linetype = "dashed") +
      annotate("label", x = mean(t$x), y = Inf, vjust = 1.3, label = paste("Average", round(mean(t$x), 1))) +
      scale_x_continuous(breaks = 0:10) + scale_y_continuous(breaks = whole) +
      coord_cartesian(xlim = xlim + c(-0.5, 0.5)) +
      labs(title = nice(t$var), subtitle = paste("Solid line = average, dashed line =", t$mu),
           x = paste(nice(t$var), "(0 to 10)"), y = "Number of students") +
      pt()
  }

  level_table <- function(t) {
    data.frame(Test = c("Normality check (Shapiro-Wilk)", "One-sample t-test", "Wilcoxon signed-rank test"),
               `p-value` = c(fmt_p(t$sw), fmt_p(t$tt$p.value), fmt_p(t$wt$p.value)),
               `Used for our conclusion` = c("", if (t$sw >= 0.05) "Yes" else "",
                                             if (t$sw < 0.05) "Yes (scores not normal)" else ""),
               check.names = FALSE)
  }

  level_text <- function(t) {
    p_used <- if (t$sw >= 0.05) t$tt$p.value else t$wt$p.value
    ci <- round(t$tt$conf.int, 1)
    tagList(
      say("The average for ", b(low(nice(t$var))), " is ", b(round(mean(t$x), 1)),
          " out of 10 (95% confidence interval ", ci[1], " to ", ci[2], ")."),
      say("The normality check gives ", fmt_p(t$sw), ", so we use the ",
          b(if (t$sw >= 0.05) "one-sample t-test" else "Wilcoxon signed-rank test"),
          ". Result: ", fmt_p(p_used), ", so there is ", b(evidence(p_used)),
          " that the true average differs from ", t$mu, "."),
      if (p_used < 0.05) say("Direction: students score ", b(if (mean(t$x) > t$mu) "above" else "below"),
                             " ", t$mu, " on ", low(nice(t$var)), " on average.")
    )
  }


  # ---- Overview ---------------------------------------------------------------

  output$o_plot <- renderPlot({
    d <- filtered(); need_n(d, 1)
    v <- input$o_var
    if (input$o_type == "bar") {
      ggplot(d, aes(x = .data[[v]])) +
        geom_bar(fill = pal()[1], width = 0.8) +
        scale_x_continuous(breaks = 0:10) +
        coord_cartesian(xlim = input$o_xlim + c(-0.5, 0.5), ylim = c(0, input$o_ymax)) +
        scale_y_continuous(breaks = whole) +
        labs(title = nice(v), x = paste(nice(v), "(0 to 10)"), y = "Number of students") +
        pt()
    } else {
      g <- input$o_group
      ggplot(d, aes(x = .data[[g]], y = .data[[v]], fill = .data[[g]])) +
        geom_boxplot(alpha = 0.6, outlier.shape = NA, width = 0.6) +
        # spread points sideways only, so every score stays at its real value
        geom_point(position = position_jitter(width = 0.12, height = 0, seed = 1), size = 2.5) +
        scale_fill_manual(values = pal(), guide = "none") +
        scale_y_continuous(breaks = 0:10) +
        coord_cartesian(ylim = input$o_xlim) +
        labs(title = paste(nice(v), "by", low(nice(g))), x = nice(g), y = paste(nice(v), "(0 to 10)")) +
        pt()
    }
  }, alt = "Chart of how students answered the chosen survey question")

  output$o_stats <- renderTable({
    d <- filtered(); need_n(d, 1)
    x <- d[[input$o_var]]
    data.frame(Students = length(x), Average = mean(x), Median = median(x),
               `Standard deviation` = sd(x), Lowest = min(x), Highest = max(x), check.names = FALSE)
  }, digits = 1, striped = TRUE)

  output$o_text <- renderUI({
    d <- filtered(); need_n(d, 1)
    x <- d[[input$o_var]]
    say(length(x), " students are shown. Their average score for ", b(low(nice(input$o_var))), " is ",
        b(round(mean(x), 1)), " out of 10 and half scored ", median(x), " or higher. ",
        round(100 * mean(x >= 7)), "% gave a score of 7 or more. ",
        "The research question tabs test whether these patterns are statistically meaningful.")
  })

  output$data_table <- renderDT({
    d <- filtered()
    names(d) <- nice(names(d))
    datatable(d, rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE))
  })


  # ---- RQ1: AI use and confidence ----------------------------------------------

  output$r1_plot  <- renderPlot(scatter_plot(filtered(), input$r1_x, "ai_result_accuracy_confidence",
                                             input$r1_line, input$r1_xlim, input$r1_ylim), alt = "Scatterplot of confidence in AI accuracy against AI use")
  r1 <- reactive(cor_tests(filtered(), input$r1_x, "ai_result_accuracy_confidence"))
  output$r1_tests <- renderTable(cor_table(r1()), digits = 2, striped = TRUE)
  output$r1_text  <- renderUI(cor_text(r1()))


  # ---- RQ2: How confident (all students) ---------------------------------------

  q2 <- reactive(level_tests(filtered(), "ai_result_accuracy_confidence", input$q2_mu))
  output$q2_plot  <- renderPlot(level_plot(q2(), input$q2_xlim), alt = "Bar chart of confidence scores with the average marked")
  output$q2_tests <- renderTable(level_table(q2()), striped = TRUE)
  output$q2_text  <- renderUI(level_text(q2()))


  # ---- RQ2: Compare groups side by side ----------------------------------------

  grp <- reactive({
    d <- filtered()
    d <- data.frame(y = d[[input$g_y]], g = d[[input$g_g]])
    sizes <- table(d$g)
    keep <- names(sizes)[sizes >= 3]          # tests need at least 3 per group
    list(d = d[d$g %in% keep, ], dropped = setdiff(names(sizes), keep))
  })

  output$g_plot <- renderPlot({
    G <- grp(); d <- G$d
    validate(need(length(unique(d$g)) >= 2,
                  "Need at least two groups with 3 or more students each. Remove a filter."))
    note_text <- if (length(G$dropped)) paste("Left out (fewer than 3 students):", paste(G$dropped, collapse = ", ")) else NULL
    if (input$g_type == "box") {
      p <- ggplot(d, aes(g, y, fill = g)) +
        geom_boxplot(alpha = 0.6, outlier.shape = NA, width = 0.6) +
        geom_point(position = position_jitter(width = 0.12, height = 0, seed = 1), size = 2.5)
    } else {
      s <- do.call(rbind, lapply(split(d$y, d$g), function(x) {
        ci <- t.test(x)$conf.int
        data.frame(m = mean(x), lo = ci[1], hi = ci[2])
      }))
      s$g <- rownames(s)
      p <- ggplot(s, aes(g, m, colour = g)) +
        geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.15, linewidth = 1.2) +
        geom_point(size = 5) +
        scale_colour_manual(values = pal(), guide = "none")
    }
    p + scale_fill_manual(values = pal(), guide = "none") +
      scale_y_continuous(breaks = 0:10) + coord_cartesian(ylim = input$g_ylim) +
      labs(title = paste(nice(input$g_y), "by", low(nice(input$g_g))), x = nice(input$g_g),
           y = paste(nice(input$g_y), "(0 to 10)"), caption = note_text) +
      pt()
  }, alt = "Comparison of scores between student groups")

  grp_tests <- reactive({
    d <- grp()$d
    validate(need(length(unique(d$g)) >= 2, ""))
    k <- length(unique(d$g))
    normal_p <- sapply(split(d$y, d$g), function(x) if (sd(x) > 0) shapiro.test(x)$p.value else NA)
    med <- ave(d$y, d$g, FUN = median)
    spread_p <- anova(lm(abs(d$y - med) ~ d$g))$`Pr(>F)`[1]   # Brown-Forsythe test
    use_rank <- any(normal_p < 0.05, na.rm = TRUE) || any(is.na(normal_p))
    if (k == 2) {
      main <- t.test(y ~ g, data = d); main_name <- "Welch two-sample t-test"
      rank <- suppressWarnings(wilcox.test(y ~ g, data = d, exact = FALSE)); rank_name <- "Wilcoxon rank-sum test"
    } else {
      main <- oneway.test(y ~ g, data = d); main_name <- "Welch's ANOVA"
      rank <- kruskal.test(y ~ g, data = d); rank_name <- "Kruskal-Wallis test"
    }
    list(d = d, main = main, main_name = main_name, rank = rank, rank_name = rank_name,
         normal_p = normal_p, spread_p = spread_p, use_rank = use_rank)
  })

  output$g_tests <- renderTable({
    t <- grp_tests()
    data.frame(Test = c(t$main_name, t$rank_name),
               `p-value` = c(fmt_p(t$main$p.value), fmt_p(t$rank$p.value)),
               `Used for our conclusion` = if (t$use_rank) c("", "Yes (normality not met)") else c("Yes", ""),
               check.names = FALSE)
  }, striped = TRUE)

  output$g_checks <- renderTable({
    t <- grp_tests()
    data.frame(Check = c(paste("Normal scores in", names(t$normal_p)), "Equal spread across groups"),
               Test = c(rep("Shapiro-Wilk", length(t$normal_p)), "Brown-Forsythe"),
               Result = c(sapply(t$normal_p, fmt_p), fmt_p(t$spread_p)),
               Verdict = c(ifelse(is.na(t$normal_p), "Cannot test", ifelse(t$normal_p < 0.05, "Not met", "Holds")),
                           if (t$spread_p < 0.05) "Not met (Welch handles this)" else "Holds"))
  }, striped = TRUE)

  output$g_text <- renderUI({
    t <- grp_tests()
    means <- tapply(t$d$y, t$d$g, mean)
    p_used <- if (t$use_rank) t$rank$p.value else t$main$p.value
    tagList(
      say("Averages: ", paste0(names(means), " ", round(means, 1), collapse = ", "), "."),
      say("We used the ", b(if (t$use_rank) t$rank_name else t$main_name),
          if (t$use_rank) " because at least one group's scores are not normally distributed"
          else " because the scores look normal in every group; Welch's version does not need equal spreads",
          ". Result: ", fmt_p(p_used), ", so there is ", b(evidence(p_used)), " of a real difference."),
      if (p_used < 0.05) say("Direction: ", b(names(which.max(means))), " students score higher on ",
                             low(nice(input$g_y)), " than ", b(names(which.min(means))), " students.")
      else note("A non-significant result does not prove the groups are the same; our groups are small.")
    )
  })


  # ---- RQ3: How often students check ---------------------------------------------

  q3 <- reactive(level_tests(filtered(), "ai_info_verification", input$q3_mu))
  output$q3_plot  <- renderPlot(level_plot(q3(), input$q3_xlim), alt = "Bar chart of how often students check AI information")
  output$q3_tests <- renderTable(level_table(q3()), striped = TRUE)
  output$q3_text  <- renderUI(level_text(q3()))


  # ---- RQ3: Checking vs confidence (our main question) ---------------------------

  output$r3_plot  <- renderPlot(scatter_plot(filtered(), "ai_info_verification", "ai_result_accuracy_confidence",
                                             input$r3_line, input$r3_xlim, input$r3_ylim), alt = "Scatterplot of confidence in AI accuracy against checking AI information")
  r3 <- reactive(cor_tests(filtered(), "ai_info_verification", "ai_result_accuracy_confidence"))
  output$r3_tests <- renderTable(cor_table(r3()), digits = 2, striped = TRUE)
  output$r3_text  <- renderUI(cor_text(r3()))


  # ---- Regression: results ---------------------------------------------------------

  model <- reactive({
    d <- filtered()
    validate(need(length(input$m_x) >= 1, "Tick at least one predictor."))
    validate(need(nrow(d) >= length(input$m_x) + 6,
                  "Not enough students for this model. Remove a filter or use fewer predictors."))
    lm(reformulate(input$m_x, "ai_result_accuracy_confidence"), data = d)
  })

  coefs <- reactive({
    m <- model()
    s <- summary(m)$coefficients
    ci <- confint(m)
    data.frame(term = rownames(s), est = s[, 1], se = s[, 2], t = s[, 3], p = s[, 4],
               lo = ci[, 1], hi = ci[, 2], row.names = NULL)
  })

  output$m_plot <- renderPlot({
    cf <- coefs()[-1, ]
    cf$name <- factor(nice(cf$term), levels = rev(nice(cf$term)))
    cf$sig <- ifelse(cf$p < 0.05, "Significant (p < 0.05)", "Not significant")
    ggplot(cf, aes(x = est, y = name, colour = sig)) +
      geom_vline(xintercept = 0, linetype = "dashed", colour = "grey50") +
      geom_errorbar(aes(xmin = lo, xmax = hi), width = 0.2, linewidth = 1, orientation = "y") +
      geom_point(size = 4) +
      scale_colour_manual(values = c("Not significant" = pal()[2], "Significant (p < 0.05)" = pal()[1]),
                          name = NULL) +
      coord_cartesian(xlim = input$m_xlim) +
      labs(title = "Estimated effect on confidence in AI accuracy",
           subtitle = "Dot = estimated effect, bar = 95% confidence interval.\nA bar crossing the dashed line means the effect could be zero.",
           x = "Change in confidence for each extra point (0 to 10 scale)", y = NULL) +
      pt()
  }, alt = "Regression effects with 95 percent confidence intervals")

  output$m_table <- renderTable({
    cf <- coefs()
    data.frame(Term = c("Intercept", nice(cf$term[-1])), Estimate = cf$est, `Std. error` = cf$se,
               `t value` = cf$t, `p-value` = sapply(cf$p, fmt_p),
               `95% CI` = paste0("[", round(cf$lo, 2), ", ", round(cf$hi, 2), "]"), check.names = FALSE)
  }, digits = 2, striped = TRUE)

  output$m_text <- renderUI({
    m <- model(); s <- summary(m); cf <- coefs()[-1, ]
    f <- s$fstatistic; fp <- pf(f[1], f[2], f[3], lower.tail = FALSE)
    lines <- lapply(seq_len(nrow(cf)), function(i) {
      li(b(nice(cf$term[i])), ": each extra point goes with ", round(abs(cf$est[i]), 2), " points ",
         if (cf$est[i] > 0) "higher" else "lower", " confidence, holding the others fixed (",
         fmt_p(cf$p[i]), ", ", evidence(cf$p[i]), ").")
    })
    tagList(
      say("Together, these answers explain about ", b(paste0(round(100 * s$r.squared), "%")),
          " of the differences in confidence between students (overall model ", fmt_p(fp), ", ",
          evidence(fp), " that the model predicts confidence)."),
      ul(lines),
      note("Check the Assumption checks sub-tab before trusting these numbers.")
    )
  })


  # ---- Regression: assumption checks -----------------------------------------------

  checks <- reactive({
    m <- model(); n <- nobs(m)
    X <- model.matrix(m)[, -1, drop = FALSE]
    res <- resid(m)
    shapiro_p <- shapiro.test(res)$p.value
    # Breusch-Pagan test: do the squared residuals change with the predictors?
    bp_stat <- n * summary(lm(res^2 ~ X))$r.squared
    bp_p <- pchisq(bp_stat, df = ncol(X), lower.tail = FALSE)
    # VIF: how much each predictor overlaps with the others
    vif <- if (ncol(X) > 1) sapply(1:ncol(X), function(j) 1 / (1 - summary(lm(X[, j] ~ X[, -j]))$r.squared)) else 1
    cooks <- cooks.distance(m)
    list(m = m, n = n, shapiro_p = shapiro_p, bp_p = bp_p, vif = vif, cooks = cooks, cut = 4 / n)
  })

  output$a_plot_out <- renderPlot({
    ch <- checks(); m <- ch$m
    df <- data.frame(fitted = fitted(m), resid = resid(m), std = rstandard(m),
                     cooks = ch$cooks, student = seq_along(ch$cooks))
    switch(input$a_plot,
      rvf = ggplot(df, aes(fitted, resid)) +
        geom_hline(yintercept = 0, linetype = "dashed") +
        geom_point(size = 3, colour = pal()[1]) +
        labs(title = "Residuals vs fitted",
             subtitle = "The assumption holds if points are spread evenly around 0 with no funnel or curve",
             x = "Predicted confidence", y = "Residual (actual minus predicted)"),
      qq = ggplot(df, aes(sample = std)) +
        stat_qq(size = 3, colour = pal()[1]) + stat_qq_line(colour = pal()[2]) +
        labs(title = "Normal Q-Q plot of residuals", subtitle = "The assumption holds if points lie close to the line",
             x = "Expected if residuals were normal", y = "Standardized residuals"),
      sl = ggplot(df, aes(fitted, sqrt(abs(std)))) +
        geom_point(size = 3, colour = pal()[1]) +
        labs(title = "Scale-location plot", subtitle = "The assumption holds if there is no clear upward or downward trend",
             x = "Predicted confidence", y = "Square root of |standardized residual|"),
      cook = ggplot(df, aes(student, cooks, fill = cooks > ch$cut)) +
        geom_col() + geom_hline(yintercept = ch$cut, linetype = "dashed") +
        scale_fill_manual(values = c(`FALSE` = pal()[1], `TRUE` = pal()[2]), guide = "none") +
        labs(title = "Cook's distance", subtitle = "Bars above the dashed line (4/n) have a noticeable influence on the model",
             x = "Student (row number)", y = "Cook's distance")
    ) + pt()
  }, alt = "Regression assumption check plot")

  output$a_table <- renderTable({
    ch <- checks()
    data.frame(
      Assumption = c("Normal residuals", "Equal spread of residuals", "Predictors not overlapping too much",
                     "No single student dominating"),
      `How we checked` = c("Shapiro-Wilk test + Q-Q plot", "Breusch-Pagan test + residual plots",
                           "VIF (should be under 5)", "Cook's distance (above 4/n)"),
      Result = c(fmt_p(ch$shapiro_p), fmt_p(ch$bp_p), paste("Largest VIF =", round(max(ch$vif), 2)),
                 paste(sum(ch$cooks > ch$cut), "student(s) above the line")),
      Verdict = c(if (ch$shapiro_p >= 0.05) "Holds" else "Possible problem",
                  if (ch$bp_p >= 0.05) "Holds" else "Possible problem",
                  if (max(ch$vif) < 5) "Holds" else "Possible problem",
                  if (sum(ch$cooks > ch$cut) == 0) "Holds" else "Worth noting"),
      check.names = FALSE)
  }, striped = TRUE)

  output$a_text <- renderUI({
    ch <- checks()
    ul(
      li(b("Normal residuals: "), if (ch$shapiro_p >= 0.05)
        paste0("the Shapiro-Wilk test (", fmt_p(ch$shapiro_p), ") finds no problem and the Q-Q points follow the line, so this assumption holds.")
        else paste0("the Shapiro-Wilk test (", fmt_p(ch$shapiro_p), ") suggests the residuals are not normal, so the p-values should be read with caution.")),
      li(b("Equal spread: "), if (ch$bp_p >= 0.05)
        paste0("the Breusch-Pagan test (", fmt_p(ch$bp_p), ") finds no problem and the residual plot has no funnel shape, so this assumption holds.")
        else paste0("the Breusch-Pagan test (", fmt_p(ch$bp_p), ") suggests the spread changes, so the p-values may be less reliable.")),
      li(b("Overlapping predictors: "), if (max(ch$vif) < 5)
        paste0("all VIFs are under 5 (largest ", round(max(ch$vif), 2), "), so the predictors are distinct enough.")
        else "some VIFs are over 5, so the separate effects of those predictors are hard to tell apart."),
      li(b("Influential students: "), if (sum(ch$cooks > ch$cut) == 0)
        "no single student pulls the results much."
        else paste0(sum(ch$cooks > ch$cut), " student(s) have a noticeable pull. We kept them because they are real answers, but with a small sample one person can matter."))
    )
  })
}

shinyApp(ui, server)
