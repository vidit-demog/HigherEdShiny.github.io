library(shiny)
library(bslib)
library(ipumsr)
library(dplyr)
library(tidyr)
library(forcats)
library(ggplot2)
library(scales)
library(stringr)
library(ggiraph)

ddi <- read_ipums_ddi("highered_00001.xml")
raw <- read_ipums_micro(ddi)

# Decode value-labelled columns into factors using the DDI's own labels
data <- raw %>%
  mutate(across(where(haven::is.labelled), haven::as_factor))

if (!is.factor(data$SAMPLE)) {
  sample_labels <- c(
    "00901" = "SESTAT NSCG 2010",
    "00902" = "SESTAT SDR 2010",
    "00903" = "SESTAT NSRCG 2010",
    "01001" = "SESTAT NSCG 2013",
    "01002" = "SESTAT SDR 2013"
  )
  key <- as.character(data$SAMPLE)
  data$SAMPLE <- factor(key, levels = names(sample_labels),
                        labels = ifelse(names(sample_labels) %in% key,
                                        sample_labels[names(sample_labels) %in% key], key))
}

reason_vars <- intersect(
  c("ACADV", "ACCAR", "ACCHG", "ACINT", "ACLIC", "ACOTP", "ACSKL"),
  names(data)
)

var_titles <- c(
  ACFPT   = "Enrollment status (course-taking)",
  ACDRG   = "Type of degree pursued",
  NACEDMG = "Field of major (current degree)",
  ACADV   = "Increase advancement opportunities",
  ACCAR   = "Further education before career",
  ACCHG   = "Facilitate field change",
  ACINT   = "Leisure / personal interest",
  ACLIC   = "Licensure / certification",
  ACOTP   = "Grad school / employer required / other",
  ACSKL   = "Gain further skills in field",
  ACCCEP  = "School costs paid by employer"
)

na_pattern <- "Logical Skip|Survey Exclusion|Not applicable|N/?A"

sample_choices <- data %>%
  distinct(SAMPLE) %>%
  arrange(SAMPLE) %>%
  pull(SAMPLE) %>%
  as.character()

count_fmt <- label_number(scale_cut = cut_short_scale())
exact_fmt <- function(x) comma(round(x))

chart_choices <- c(
  "Respondents by sample"      = "samples",
  "Enrollment status"          = "acfpt",
  "Type of degree pursued"     = "acdrg",
  "Field of major"             = "nacedmg",
  "Reasons for taking courses" = "reasons",
  "Employer-paid costs"        = "acccep",
  "Enrollment status by year"  = "acfpt_year"
)

theme_dash <- function(base_size = 15) {
  theme_minimal(base_size = base_size) %+replace%
    theme(
      plot.background   = element_rect(fill = "#000000", color = NA),
      panel.background  = element_rect(fill = "#000000", color = NA),
      panel.grid.major  = element_line(color = "#262626", linewidth = 0.3),
      panel.grid.minor  = element_blank(),
      text              = element_text(color = "#f2f2f2"),
      axis.text         = element_text(color = "#e6e6e6", size = rel(0.95)),
      axis.title        = element_text(color = "#bdbdbd"),
      plot.title        = element_text(color = "#ffffff", face = "bold", size = rel(1.05), hjust = 0),
      plot.margin       = margin(14, 26, 14, 10),
      legend.background = element_rect(fill = "#000000", color = NA),
      legend.text       = element_text(color = "#f2f2f2"),
      legend.key        = element_rect(fill = "#000000", color = NA),
      legend.title      = element_blank(),
      strip.background  = element_rect(fill = "#000000", color = NA),
      strip.text        = element_text(color = "#f2f2f2")
    )
}
wrap28 <- label_wrap(28)
light_palette <- c("#7dd3fc", "#a7f3d0", "#fde68a", "#fca5a5", "#d8b4fe", "#f5f5f5", "#67e8f9")

# accent color per chart, reused for the bars and the two header icons
chart_accent <- c(
  samples    = light_palette[1],
  acfpt      = light_palette[2],
  acdrg      = light_palette[3],
  nacedmg    = light_palette[4],
  acccep     = light_palette[5],
  reasons    = light_palette[7],
  acfpt_year = light_palette[1]
)

tooltip_css <- "background-color:#111318;color:#f5f5f5;padding:6px 10px;border-radius:6px;font-size:13px;border:1px solid #333;"
hover_css   <- "stroke:#ffffff;stroke-width:2px;"

earth_icon <- function(color) {
  sprintf('<svg viewBox="0 0 60 60" width="36" height="36">
    <circle cx="30" cy="30" r="22" fill="none" stroke="%1$s" stroke-width="2.4"/>
    <ellipse cx="30" cy="30" rx="9" ry="22" fill="none" stroke="%1$s" stroke-width="1.4"/>
    <path d="M9 22 Q20 14.5 30 22 T51 20.5" fill="none" stroke="%1$s" stroke-width="1.4"/>
    <path d="M10 38.5 Q22 46 33 38.5 T50.5 40" fill="none" stroke="%1$s" stroke-width="1.4"/>
    <line x1="8" y1="30" x2="52" y2="30" stroke="%1$s" stroke-width="1.4"/>
  </svg>', color)
}
ink_icon <- function(color) {
  sprintf('<svg viewBox="0 0 60 60" width="36" height="36">
    <rect x="24" y="9" width="12" height="6" rx="1.5" fill="#111111"/>
    <rect x="26" y="14" width="8" height="10" fill="#111111"/>
    <path d="M18 24 h24 v20 a4 4 0 0 1 -4 4 h-16 a4 4 0 0 1 -4 -4 z" fill="#111111"/>
    <path d="M42 33 q7 4 5 11 q-2 5.5 -7.5 3.2 q-4.3 -2 -1 -7.4 q2 -3.3 3.5 -6.8 z" fill="%1$s"/>
    <circle cx="48" cy="50" r="2.3" fill="%1$s"/>
  </svg>', color)
}

app_css <- r"(
body {
  background-color: #f4f6fb;
  background-image: url("data:image/svg+xml,%3Csvg xmlns='http://www.w3.org/2000/svg' width='170' height='170'%3E%3Cg fill='none' stroke='%23bfe6e0' stroke-width='2' stroke-linecap='round' stroke-linejoin='round'%3E%3Crect x='12' y='18' width='30' height='22' rx='2'/%3E%3Cline x1='27' y1='18' x2='27' y2='40'/%3E%3Cpolygon points='95,16 126,27 95,38 64,27'/%3E%3Cline x1='95' y1='38' x2='95' y2='52'/%3E%3Ccircle cx='95' cy='55' r='2.5'/%3E%3Cline x1='120' y1='118' x2='150' y2='88'/%3E%3Cpolygon points='150,88 159,84 154,95'/%3E%3Crect x='18' y='96' width='26' height='18' rx='2'/%3E%3Cline x1='31' y1='96' x2='31' y2='114'/%3E%3Ccircle cx='150' cy='150' r='13'/%3E%3Cline x1='143' y1='150' x2='157' y2='150'/%3E%3Cline x1='150' y1='143' x2='150' y2='157'/%3E%3C/g%3E%3C/svg%3E");
  background-repeat: repeat;
  font-family: 'Inter', -apple-system, sans-serif;
}
.title-band {
  display: flex;
  align-items: center;
  justify-content: center;
  gap: 40px;
  max-width: 980px;
  margin: 22px auto 18px;
  padding: 24px 56px;
  background: #05070a;
  border: 1px solid #1c2333;
  border-radius: 18px;
  box-shadow: 0 4px 18px rgba(15, 23, 42, 0.18);
}
.title-icon-badge {
  flex: 0 0 auto;
  width: 64px;
  height: 64px;
  border-radius: 50%;
  background: #dde2ea;
  border: 1px solid #c7cedb;
  display: flex;
  align-items: center;
  justify-content: center;
  box-shadow: inset 0 1px 3px rgba(15, 23, 42, 0.12);
  transition: box-shadow .25s ease;
}
.title-text-wrap { display: flex; flex-direction: column; align-items: center; }
.title-eyebrow {
  font-family: 'Inter', sans-serif;
  font-size: 11px;
  font-weight: 600;
  letter-spacing: .22em;
  text-transform: uppercase;
  color: #2dd4bf;
  margin-bottom: 4px;
}
.app-title {
  color: #ffffff;
  font-family: 'Poppins', sans-serif;
  font-size: 32px;
  font-weight: 800;
  text-align: center;
  letter-spacing: -0.02em;
  line-height: 1.15;
  margin: 0;
}
.dash-wrap { padding: 0 20px 20px; }
.left-col, .right-col { display: flex; flex-direction: column; height: calc(100vh - 160px); min-height: 600px; }
.panel-box {
  background: rgba(8, 11, 20, 0.93);
  border: 1px solid #1c2333;
  border-radius: 12px;
  padding: 16px 18px;
  margin-bottom: 16px;
  box-shadow: 0 1px 3px rgba(15, 23, 42, 0.15);
}
.panel-box h4 {
  color: #9aa7c2;
  font-size: 12px;
  text-transform: uppercase;
  letter-spacing: .06em;
  margin: 0 0 12px;
}
.filters-box { flex: 0 0 auto; }
.insight-box { flex: 1 1 auto; min-height: 0; overflow-y: auto; }
.insight-box p { color: #e7ecf6; font-size: 14.5px; line-height: 1.6; }
.insight-box b { color: #5eead4; }
.insight-box .aux { color: #9aa7c2; font-size: 12.5px; }
.chooser-box { flex: 0 0 auto; }
.plot-box { flex: 1 1 auto; min-height: 0; overflow: hidden; padding: 6px; background: #000000; border-radius: 12px; }
.plot-box .girafe_container_std, .plot-box .html-widget {
  height: 100% !important;
  width: 100% !important;
  max-height: 100% !important;
}
.control-label, .form-check-label, .form-check-input ~ label, .shiny-input-container label {
  color: #e7ecf6 !important;
  opacity: 1 !important;
}
input[type="checkbox"] { accent-color: #2dd4bf; }
.selectize-input { background-color: #0c1120 !important; color: #f2f2f2 !important; border-color: #1c2333 !important; box-shadow: none !important; }
.selectize-dropdown { background-color: #0c1120 !important; border-color: #1c2333 !important; }
.selectize-dropdown-content .option {
  color: #f2f2f2 !important;
  background-color: transparent !important;
}
.selectize-dropdown-content .option:hover,
.selectize-dropdown-content .option.active {
  background-color: #0d9488 !important;
  color: #ffffff !important;
}
.citation-footer {
  color: #000000;
  font-size: 11px;
  line-height: 1.5;
  text-align: center;
  padding: 10px 24px 20px;
  max-width: 900px;
  margin: 0 auto;
}
.citation-footer a { color: #000000; }
)"

ui <- fluidPage(
  theme = bs_theme(bootswatch = "cosmo", version = 5),
  tags$head(
    tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
    tags$link(rel = "preconnect", href = "https://fonts.gstatic.com", crossorigin = NA),
    tags$link(rel = "stylesheet",
              href = "https://fonts.googleapis.com/css2?family=Poppins:wght@700;800&family=Inter:wght@400;500;600&display=swap"),
    tags$style(HTML(app_css))
  ),
  
  div(class = "title-band",
      div(class = "title-icon-badge", uiOutput("icon_left")),
      div(class = "title-text-wrap",
          div(class = "title-eyebrow", "IPUMS Higher Ed"),
          h1(class = "app-title", "Continuing Education Among Scientists & Engineers")
      ),
      div(class = "title-icon-badge", uiOutput("icon_right"))
  ),
  
  div(class = "dash-wrap",
      fluidRow(
        column(3,
               div(class = "left-col",
                   div(class = "panel-box filters-box",
                       h4("Filters"),
                       checkboxGroupInput("samples", "Samples included",
                                          choices = sample_choices, selected = sample_choices),
                       checkboxInput("weighted", "Weighted (population estimates)", value = TRUE),
                       checkboxInput("exclude_na", "Exclude N/A (skips)", value = TRUE)
                   ),
                   div(class = "panel-box insight-box",
                       h4("Snapshot"),
                       uiOutput("insight_text")
                   )
               )
        ),
        column(9,
               div(class = "right-col",
                   div(class = "panel-box chooser-box",
                       selectInput("chart_choice", NULL, choices = chart_choices, selected = "samples", width = "100%")
                   ),
                   div(class = "panel-box plot-box",
                       girafeOutput("main_plot", height = "100%")
                   )
               )
        )
      )
  ),
  
  div(class = "citation-footer",
      p(
        "Data source: Minnesota Population Center, ", em("IPUMS Higher Ed: Version 1.0"),
        " [dataset], Minneapolis, MN: University of Minnesota, 2016, ",
        a(href = "https://doi.org/10.18128/D100.V1.0", target = "_blank", "doi.org/10.18128/D100.V1.0"),
        " — ", a(href = "https://www.ipums.org", target = "_blank", "www.ipums.org")
      )
  )
)

server <- function(input, output, session) {
  
  filtered <- reactive({
    req(input$samples)
    data %>% filter(as.character(SAMPLE) %in% input$samples)
  })
  
  current_accent <- reactive({
    a <- chart_accent[[input$chart_choice]]
    if (is.null(a)) light_palette[1] else a
  })
  
  output$icon_left  <- renderUI({ HTML(earth_icon(current_accent())) })
  output$icon_right <- renderUI({ HTML(ink_icon(current_accent())) })
  
  summarize_var <- function(df, var) {
    d <- df
    if (isTRUE(input$exclude_na)) {
      d <- d %>% filter(!grepl(na_pattern, as.character(.data[[var]]), ignore.case = TRUE))
    }
    if (isTRUE(input$weighted)) {
      d %>% group_by(category = as.character(.data[[var]])) %>%
        summarise(value = sum(WEIGHT), .groups = "drop")
    } else {
      d %>% count(category = as.character(.data[[var]]), name = "value")
    }
  }
  
  bar_plot <- function(df, var, fill = light_palette[1], title = NULL) {
    d <- summarize_var(df, var) %>% mutate(tt = exact_fmt(value))
    ggplot(d, aes(x = fct_reorder(category, value), y = value)) +
      geom_col_interactive(aes(tooltip = tt, data_id = category), fill = fill, width = 0.68) +
      geom_text(aes(label = count_fmt(value)), hjust = -0.15, size = 4, color = "#f2f2f2") +
      coord_flip(clip = "off") +
      scale_x_discrete(labels = wrap28) +
      scale_y_continuous(labels = count_fmt, expand = expansion(mult = c(0, 0.18))) +
      labs(x = NULL, y = if (isTRUE(input$weighted)) "Weighted estimate" else "N", title = title) +
      theme_dash()
  }
  
  output$insight_text <- renderUI({
    d <- filtered()
    weighted <- isTRUE(input$weighted)
    
    n_unw <- nrow(d)
    n_w   <- sum(d$WEIGHT)
    headline_val   <- if (weighted) count_fmt(n_w) else comma(n_unw)
    headline_label <- if (weighted) "people in the target population (weighted estimate)" else "respondents in the sample (unweighted)"
    aux_val   <- if (weighted) comma(n_unw) else count_fmt(n_w)
    aux_label <- if (weighted) "unweighted N" else "weighted estimate"
    
    valid_acfpt <- d %>% filter(!grepl(na_pattern, as.character(ACFPT), ignore.case = TRUE))
    num_taking <- if (weighted) sum(valid_acfpt$WEIGHT) else nrow(valid_acfpt)
    den_taking <- if (weighted) n_w else n_unw
    pct_taking <- if (den_taking > 0) 100 * num_taking / den_taking else 0
    
    emp <- d %>% filter(as.character(ACCCEP) %in% c("Yes", "No"))
    num_emp <- if (weighted) sum(emp$WEIGHT[as.character(emp$ACCCEP) == "Yes"]) else sum(as.character(emp$ACCCEP) == "Yes")
    den_emp <- if (weighted) sum(emp$WEIGHT) else nrow(emp)
    pct_emp <- if (den_emp > 0) 100 * num_emp / den_emp else 0
    
    top_reason <- bind_rows(lapply(reason_vars, function(v) {
      dv <- d %>% filter(as.character(.data[[v]]) %in% c("Yes", "No"))
      if (weighted) {
        yes <- sum(dv$WEIGHT[as.character(dv[[v]]) == "Yes"]); tot <- sum(dv$WEIGHT)
      } else {
        yes <- sum(as.character(dv[[v]]) == "Yes"); tot <- nrow(dv)
      }
      tibble(label = unname(var_titles[v]), pct = ifelse(tot > 0, 100 * yes / tot, 0))
    })) %>% arrange(desc(pct)) %>% slice(1)
    
    n_samples <- length(input$samples)
    
    tagList(
      p(HTML(sprintf(
        "Showing <b>%s</b> %s across <b>%d</b> selected sample%s.",
        headline_val, headline_label, n_samples, if (n_samples == 1) "" else "s"
      ))),
      p(class = "aux", HTML(sprintf("(%s: %s)", aux_label, aux_val))),
      p(HTML(sprintf(
        "<b>%.1f%%</b> are currently taking continuing-education courses.",
        pct_taking
      ))),
      p(HTML(sprintf(
        "Among those with a valid answer, <b>%.1f%%</b> had school-related costs paid by their employer.",
        pct_emp
      ))),
      if (nrow(top_reason) > 0)
        p(HTML(sprintf(
          "Top reason cited for taking courses: <b>%s</b> (%.0f%% said yes).",
          top_reason$label[1], top_reason$pct[1]
        )))
    )
  })
  
  output$main_plot <- renderGirafe({
    d <- filtered()
    weighted <- isTRUE(input$weighted)
    ylab_txt <- if (weighted) "Weighted estimate" else "N"
    
    p <- switch(input$chart_choice,
                
                "samples" = {
                  dd <- d %>% group_by(SAMPLE = as.character(SAMPLE)) %>%
                    summarise(value = if (weighted) sum(WEIGHT) else n(), .groups = "drop") %>%
                    mutate(tt = exact_fmt(value))
                  ggplot(dd, aes(x = fct_reorder(SAMPLE, value), y = value)) +
                    geom_col_interactive(aes(tooltip = tt, data_id = SAMPLE), fill = light_palette[1], width = 0.6) +
                    geom_text(aes(label = count_fmt(value)), hjust = -0.15, size = 4, color = "#f2f2f2") +
                    coord_flip(clip = "off") +
                    scale_x_discrete(labels = wrap28) +
                    scale_y_continuous(labels = count_fmt, expand = expansion(mult = c(0, 0.18))) +
                    labs(x = NULL, y = ylab_txt) +
                    theme_dash()
                },
                
                "acfpt"   = bar_plot(d, "ACFPT",   fill = light_palette[2]),
                "acdrg"   = bar_plot(d, "ACDRG",   fill = light_palette[3]),
                "nacedmg" = bar_plot(d, "NACEDMG", fill = light_palette[4]),
                "acccep"  = bar_plot(d, "ACCCEP",  fill = light_palette[5]),
                
                "reasons" = {
                  res <- bind_rows(lapply(reason_vars, function(v) {
                    dv <- d %>% filter(as.character(.data[[v]]) %in% c("Yes", "No"))
                    if (weighted) {
                      yes <- sum(dv$WEIGHT[as.character(dv[[v]]) == "Yes"]); tot <- sum(dv$WEIGHT)
                    } else {
                      yes <- sum(as.character(dv[[v]]) == "Yes"); tot <- nrow(dv)
                    }
                    tibble(variable = unname(var_titles[v]), pct = ifelse(tot > 0, 100 * yes / tot, 0))
                  })) %>% mutate(tt = paste0(sprintf("%.1f", pct), "%"))
                  ggplot(res, aes(x = fct_reorder(variable, pct), y = pct)) +
                    geom_col_interactive(aes(tooltip = tt, data_id = variable), fill = light_palette[7], width = 0.65) +
                    geom_text(aes(label = paste0(round(pct), "%")), hjust = -0.15, size = 4, color = "#f2f2f2") +
                    coord_flip(clip = "off") +
                    scale_x_discrete(labels = wrap28) +
                    scale_y_continuous(limits = c(0, 108), labels = label_number(suffix = "%"),
                                       expand = expansion(mult = c(0, 0))) +
                    labs(x = NULL, y = "% Yes") +
                    theme_dash()
                },
                
                "acfpt_year" = {
                  dd <- d
                  if (isTRUE(input$exclude_na)) {
                    dd <- dd %>% filter(!grepl(na_pattern, as.character(ACFPT), ignore.case = TRUE))
                  }
                  dd <- dd %>%
                    group_by(YEAR = as.character(YEAR), ACFPT = as.character(ACFPT)) %>%
                    summarise(value = if (weighted) sum(WEIGHT) else n(), .groups = "drop") %>%
                    mutate(tt = exact_fmt(value))
                  ggplot(dd, aes(x = YEAR, y = value, fill = ACFPT)) +
                    geom_col_interactive(aes(tooltip = tt, data_id = interaction(YEAR, ACFPT)),
                                         position = position_dodge(width = 0.7), width = 0.6) +
                    geom_text(aes(label = count_fmt(value)), position = position_dodge(width = 0.7),
                              vjust = -0.5, size = 3.8, color = "#f2f2f2") +
                    scale_y_continuous(labels = count_fmt, expand = expansion(mult = c(0, 0.15))) +
                    scale_fill_manual(values = light_palette) +
                    labs(x = NULL, y = ylab_txt) +
                    theme_dash() +
                    theme(legend.position = "bottom")
                }
    )
    
    girafe(
      ggobj = p,
      width_svg = 10, height_svg = 6,
      options = list(
        opts_tooltip(css = tooltip_css, opacity = 0.95),
        opts_hover(css = hover_css),
        opts_sizing(rescale = TRUE, width = 1),
        opts_toolbar(saveaspng = FALSE)
      )
    )
  })
}

shinyApp(ui, server)