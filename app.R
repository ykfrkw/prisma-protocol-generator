# PRISMA-P Protocol Draft Generator — v2
# Run: shiny::runApp()
# Export: shinylive::export(".", "site")

library(shiny)
library(glue)
library(jsonlite)

# ── Constants ────────────────────────────────────────────────────────────────────

CONTRIB_TYPES <- c(
  "Conceptualization", "Methodology",
  "Writing \u2013 original draft", "Writing \u2013 review & editing",
  "Supervision"
)

APP_CITATION    <- "Furukawa Y. PRISMA-P Protocol Draft Generator. 2026. (https://yukifurukawa.jp/)"
PRISMA_P_CITATION <- paste0(
  "Moher D, Shamseer L, Clarke M, et al. Preferred reporting items for systematic review ",
  "and meta-analysis protocols (PRISMA-P) 2015 statement. Syst Rev. 2015;4(1):1. ",
  "doi:10.1186/2046-4053-4-1")
PRISMA_2020_CITATION <- paste0(
  "Page MJ, McKenzie JE, Bossuyt PM, et al. The PRISMA 2020 statement: an updated guideline ",
  "for reporting systematic reviews. BMJ. 2021;372:n71. doi:10.1136/bmj.n71")
ROB2_CITATION <- paste0(
  "Sterne JAC, Savovic J, Page MJ, et al. RoB 2: a revised tool for assessing risk of bias ",
  "in randomised trials. BMJ. 2019;366:l4898. doi:10.1136/bmj.l4898")
HEIMKE_CITATION <- paste0(
  "Heimke F, Furukawa Y, Siafis S, et al. Understanding effect size: an international online ",
  "survey among psychiatrists, psychologists, physicians from other medical specialities, ",
  "dentists and other health professionals. BMJ Ment Health. 2024;27(1):e300978. ",
  "doi:10.1136/bmjment-2023-300978")
GARNER_2016_CITATION <- paste0(
  "Garner P, Hopewell S, Chandler J, et al. When and how to update systematic reviews: ",
  "consensus and checklist. BMJ. 2016;354:i3507. doi:10.1136/bmj.i3507")
SLEEPI_TEXT_DEFAULT <- paste0(
  "We will use the Systematic Living Evidence Evaluation of Psychotherapies for Insomnia ",
  "(SLEEPI) database, which is based on regularly updated searches on MEDLINE, Embase, ",
  "PsycINFO, and Cochrane CENTRAL. We focused on peer-reviewed English-language studies to ",
  "ensure methodological quality and feasibility of accurate assessment. Conference abstracts, ",
  "dissertations, preprints and results posted only on registries were not included. These ",
  "decisions were made in consultation with the METAPSY project (https://www.metapsy.org/), ",
  "which is building living systematic reviews covering a broad range of psychotherapies across ",
  "an entire research domain. Full details of the search methods including the search strings ",
  "are available at https://osf.io/c82xu/.")

DEFAULT_DATA_MGMT <- paste0(
  "Records identified through database searching will be imported into reference management ",
  "software (e.g., EndNote, Zotero) and deduplicated. Screening will be managed using ",
  "systematic review software (e.g., Covidence or Rayyan).")

DEFAULT_SELECTION <- paste0(
  "Two independent reviewers will screen titles and abstracts, followed by full-text ",
  "screening of potentially eligible records. Disagreements at each stage will be resolved ",
  "by discussion or by a third reviewer. Reasons for exclusion at full-text will be recorded.")

DEFAULT_EXTRACTION <- paste0(
  "Two reviewers will independently extract data using a standardized, pre-piloted data ",
  "extraction form.")

DEFAULT_METABIAS <- paste0(
  "Publication bias will be assessed using a contour-enhanced funnel plot when 10 or more ",
  "studies are available for an outcome. ",
  "Selective outcome reporting within studies will be assessed using Domain 5 of the ",
  "Risk of Bias 2 (RoB 2) tool. Both sources of meta-bias will be reflected in the GRADE ",
  "assessment of evidence certainty.")

DEFAULT_GRADE <- paste0(
  "The certainty of evidence for each primary outcome will be assessed using the Grading of ",
  "Recommendations Assessment, Development and Evaluation (GRADE) approach",
  ". Evidence will be downgraded for risk ",
  "of bias, inconsistency, indirectness, imprecision, and publication bias. Results will be ",
  "summarized in a Summary of Findings (SoF) table.")

SENSITIVITY_DEFAULTS <- list(
  list(id="s_rob",  label="Excluding studies at high risk of bias",
       ph="e.g., Restrict to studies rated low risk of bias on all RoB 2 domains"),
  list(id="s_diag", label="Restricting to strict diagnostic criteria",
       ph="e.g., Restrict to studies requiring DSM/ICD formal diagnosis"),
  list(id="s_intv", label="Restricting to strict intervention definition",
       ph="e.g., Restrict to multi-component CBT-I (exclude single-component)"),
  list(id="s_peer", label="Restricting to peer-reviewed publications only",
       ph="e.g., Exclude grey literature and unpublished studies")
)

SUBGROUP_POP <- c(
  "Age (e.g., younger vs older adults)",
  "Severity at baseline (e.g., mild vs moderate-severe)",
  "Sex/gender",
  "Comorbid condition (e.g., depression, anxiety)"
)
SUBGROUP_INT <- c(
  "Intervention format (individual vs group)",
  "Delivery mode (in-person vs digital/self-help)",
  "Intervention duration (e.g., brief \u22646 sessions vs standard)"
)
SUBGROUP_STUDY <- c(
  "Study setting (clinical vs community)",
  "Country income level (high-income vs LMIC)",
  "Risk of bias (low vs some concerns/high)"
)

# ── Helpers ──────────────────────────────────────────────────────────────────────

`%||%` <- function(a, b) if (!is.null(a)) a else b

render_md <- function(text) {
  if (requireNamespace("markdown", quietly = TRUE)) {
    html <- tryCatch(
      markdown::markdownToHTML(text = text, fragment.only = TRUE,
                               extensions = c("tables", "fenced_code")),
      error = function(e)
        markdown::markdownToHTML(text = text, fragment.only = TRUE)
    )
    HTML(html)
  } else {
    tags$pre(text, style = "white-space:pre-wrap;font-size:0.85em;")
  }
}

acc_status <- function(done) {
  if (done)
    tags$span(class = "badge-tag tag-green", "\u2713 Done")
  else
    tags$span(class = "badge-tag",
              style = "background:#fff3cd;color:#856404;border:1px solid #ffc107;",
              "\u22ef Incomplete")
}

accordion_panel <- function(panel_id, title, status_ui_id, content_ui) {
  tags$div(id = paste0("section-", panel_id),
           class = "panel panel-default", style = "margin-bottom:4px;",
    tags$div(class = "panel-heading",
             style = "cursor:pointer;padding:10px 15px;background:#f8f9fa;",
             `data-toggle` = "collapse",
             `data-target`  = paste0("#collapse_", panel_id),
      tags$div(style = "display:flex;justify-content:space-between;align-items:center;",
        tags$strong(title),
        uiOutput(status_ui_id, inline = TRUE)
      )
    ),
    tags$div(id = paste0("collapse_", panel_id),
             class = "panel-collapse collapse in",
      tags$div(class = "panel-body", content_ui)
    )
  )
}

# ── UI ───────────────────────────────────────────────────────────────────────────

ui <- fluidPage(
  tags$head(tags$link(rel = "stylesheet", type = "text/css", href = "style.css")),
  titlePanel("PRISMA-P Protocol Draft Generator"),
  uiOutput("landing_or_wizard")
)

# ── Server ───────────────────────────────────────────────────────────────────────

server <- function(input, output, session) {

  show_landing <- reactiveVal(TRUE)
  current_step <- reactiveVal(1)
  TOTAL_STEPS  <- 7
  STEP_LABELS  <- c("PICOT", "Authors", "Introduction",
                    "Methods", "Other Info", "Preview", "Export")

  landing_ui <- function() {
    fluidRow(column(8, offset = 2,
      tags$div(style = "margin-top:40px;",
        div(class = "alert alert-info",
          tags$strong("Privacy notice: "),
          "All data you enter is processed locally in your browser only. ",
          "No information is transmitted to or stored by the app operator."
        ),
        wellPanel(
          h3("Start a new protocol"),
          p("Begin filling in a new PRISMA-P protocol from scratch."),
          actionButton("btn_start_new", "Start new protocol",
                       class = "btn btn-primary btn-lg")
        ),
        wellPanel(
          h3("Resume a previous session"),
          p("Upload a saved ", tags$code("protocol.json"), " file to continue editing."),
          fileInput("upload_json_landing", NULL, accept = ".json",
                    buttonLabel = "Choose JSON file\u2026", width = "100%")
        ),
        tags$hr(style = "margin-top:40px;"),
        tags$p(style = "color:#888;font-size:0.8em;line-height:1.7;margin-bottom:20px;",
          tags$strong("PRISMA-P citation: "),
          "Moher D, Shamseer L, Clarke M, et al. Preferred reporting items for systematic ",
          "review and meta-analysis protocols (PRISMA-P) 2015 statement. ",
          tags$em("Syst Rev."), " 2015;4(1):1. ",
          tags$a("doi:10.1186/2046-4053-4-1",
                 href = "https://doi.org/10.1186/2046-4053-4-1", target = "_blank"), br(),
          tags$strong("App citation: "), APP_CITATION
        )
      )
    ))
  }

  wizard_ui <- function() {
    tagList(
      fluidRow(column(12, uiOutput("step_indicator"))),
      hr(),
      fluidRow(column(8, offset = 2, uiOutput("step_ui"))),
      hr(),
      fluidRow(column(8, offset = 2,
        uiOutput("nav_buttons"),
        tags$div(style = "margin-bottom: 50px;")
      )),
      tags$hr(style = "margin-top:40px;"),
      fluidRow(column(8, offset = 2,
        tags$p(style = "color:#888;font-size:0.8em;line-height:1.7;margin-bottom:20px;",
          tags$strong("PRISMA-P citation: "),
          "Moher D, Shamseer L, Clarke M, et al. Preferred reporting items for systematic ",
          "review and meta-analysis protocols (PRISMA-P) 2015 statement. ",
          tags$em("Syst Rev."), " 2015;4(1):1. ",
          tags$a("doi:10.1186/2046-4053-4-1",
                 href = "https://doi.org/10.1186/2046-4053-4-1", target = "_blank"), br(),
          tags$strong("App citation: "), APP_CITATION
        )
      ))
    )
  }

  output$landing_or_wizard <- renderUI({
    if (show_landing()) landing_ui() else wizard_ui()
  })

  observeEvent(input$btn_start_new, { show_landing(FALSE) })

  observeEvent(input$upload_json_landing, {
    req(input$upload_json_landing)
    load_json_file(input$upload_json_landing$datapath)
    show_landing(FALSE)
  })

  # ── Protocol data ──────────────────────────────────────────────────────────────
  protocol <- reactiveValues(
    # Step 1
    p = "", i = "", c = "", o = "", t = "", is_update = FALSE,
    research_question = "", auto_rq = "", rationale_update = "",
    existing_reviews_checked = FALSE,

    # Step 2
    authors = list(), guarantor_idx = 0,

    # Step 3
    rationale_condition = "",
    rationale_gap       = "",
    objectives_text     = "",

    # Step 4 — Eligibility
    design_cluster_rct        = "include",
    design_crossover_rct      = "include",
    cluster_rct_note          = "The intracluster correlation coefficient (ICC) will be accounted for in the analysis.",
    crossover_rct_note        = "Only data from the first phase will be used to avoid the carryover effect.",
    eligib_p_detail = "", eligib_i_detail = "", eligib_c_detail = "",

    # Step 4 — Information Sources
    databases = c(), db_other = "",
    sleepi_text = SLEEPI_TEXT_DEFAULT,
    registries = c(), reg_other_text = "",
    grey_lit = c(), grey_lit_other = "",

    # Step 4 — Search Strategy
    search_index_terms  = FALSE, search_no_outcomes = FALSE,
    search_no_not       = FALSE, search_rct_filter  = FALSE,
    search_strategy_text = "",

    # Step 4 — Study Records
    contact_authors          = FALSE,
    study_records_data_mgmt  = DEFAULT_DATA_MGMT,
    study_records_selection  = DEFAULT_SELECTION,
    study_records_extraction = DEFAULT_EXTRACTION,

    # Step 4 — Outcomes
    outcomes = list(),

    # Step 4 — Data Synthesis
    effect_measure_dichot = "OR", effect_measure_cont = c("SMD"),
    synthesis_criteria_text = "Quantitative synthesis will be conducted if at least two studies report comparable outcomes with similar populations and interventions. Otherwise, narrative synthesis will be performed.",
    model_type = "random", rare_event = FALSE,
    sensitivity_selected  = c(),
    sensitivity_details   = list(),   # named list: id -> detail text
    sensitivity_custom    = list(),   # list of list(id, label)
    other_analyses        = list(),   # list of list(name, detail)
    subgroup_pop          = c(), subgroup_pop_custom   = list(),
    subgroup_int          = c(), subgroup_int_custom   = list(),
    subgroup_study        = c(), subgroup_study_custom = list(),
    subgroup_details      = list(),

    # Step 4 — Meta-bias & GRADE
    metabias_text = DEFAULT_METABIAS,
    grade_text    = DEFAULT_GRADE,

    # Step 5
    reg_registry   = "PROSPERO", reg_number = "", reg_pending = TRUE,
    reg_other_name = "",
    amendments_plan = "", support_source = "", support_role = ""
  )

  # ── Step completion ────────────────────────────────────────────────────────────

  step_filled <- reactive({
    au <- protocol$authors
    n  <- length(au)
    db_total <- length(protocol$databases) +
      ifelse(nchar(trimws(protocol$db_other)) > 0,
             length(strsplit(protocol$db_other, ",")[[1]]), 0)
    c(
      # 1: PICOT any filled AND existing reviews checked
      any(nchar(trimws(c(protocol$p, protocol$i, protocol$c, protocol$o))) > 0) &&
        isTRUE(protocol$existing_reviews_checked),
      # 2: 2+ authors, domain expert, SR expert, corresp
      n >= 2 &&
        any(sapply(au, function(a) isTRUE(a$is_domain_expert))) &&
        any(sapply(au, function(a) isTRUE(a$has_sr_experience))) &&
        any(sapply(au, function(a) isTRUE(a$is_corresp))),
      # 3: rationale fields + objectives
      nchar(trimws(protocol$rationale_condition)) > 0 &&
        nchar(trimws(protocol$rationale_gap)) > 0 &&
        nchar(trimws(protocol$objectives_text)) > 0,
      # 4: (databases >=2 OR SLEEPI) AND (search strategy OR SLEEPI) AND outcomes
      ("SLEEPI" %in% protocol$databases ||
         (db_total >= 2 && nchar(trimws(protocol$search_strategy_text)) > 0)) &&
        length(protocol$outcomes) > 0,
      # 5: guarantor designated
      protocol$guarantor_idx > 0,
      FALSE, FALSE
    )
  })

  # ── Step indicator ─────────────────────────────────────────────────────────────

  output$step_indicator <- renderUI({
    step <- current_step(); filled <- step_filled()
    tags$div(class = "step-indicator",
      lapply(seq_along(STEP_LABELS), function(i) {
        cls   <- if (i == step) "step active" else if (filled[i]) "step filled" else "step"
        label <- if (i != step && filled[i]) paste0("\u2713 ", i, ". ", STEP_LABELS[i])
                 else                        paste0(i, ". ", STEP_LABELS[i])
        tags$button(class = cls,
          onclick = paste0("Shiny.setInputValue('jump_to_step',", i,
                           ",{priority:'event'})"), label)
      })
    )
  })

  observeEvent(input$jump_to_step, {
    save_current_step(current_step())
    current_step(input$jump_to_step)
  })

  output$step_ui <- renderUI({
    switch(current_step(),
      "1" = step1_ui(), "2" = step2_ui(), "3" = step3_ui(),
      "4" = step4_ui(), "5" = step5_ui(), "6" = step6_ui(), "7" = step7_ui())
  })

  output$nav_buttons <- renderUI({
    step <- current_step()
    tagList(
      if (step > 1) actionButton("btn_back", "\u2190 Back",  class = "btn btn-default"),
      tags$span("  "),
      if (step < TOTAL_STEPS) actionButton("btn_next", "Next \u2192", class = "btn btn-primary")
    )
  })

  observeEvent(input$btn_next, {
    save_current_step(current_step())
    current_step(min(current_step() + 1, TOTAL_STEPS))
  })
  observeEvent(input$btn_back, {
    save_current_step(current_step())
    current_step(max(current_step() - 1, 1))
  })

  # ── Save when leaving a step ───────────────────────────────────────────────────

  save_current_step <- function(step) {
    if (step == 1) {
      protocol$p         <- trimws(input$picot_p  %||% "")
      protocol$i         <- trimws(input$picot_i  %||% "")
      protocol$c         <- trimws(input$picot_c  %||% "")
      protocol$o         <- trimws(input$picot_o  %||% "")
      protocol$t         <- trimws(input$picot_t  %||% "")
      protocol$is_update <- isTRUE(input$is_update)
      protocol$research_question      <- trimws(input$research_question %||% "")
      protocol$existing_reviews_checked <- isTRUE(input$existing_reviews_checked)

    } else if (step == 3) {
      protocol$rationale_condition <- trimws(input$rationale_condition %||% "")
      protocol$rationale_gap       <- trimws(input$rationale_gap       %||% "")
      protocol$rationale_update    <- trimws(input$rationale_update    %||% "")
      protocol$objectives_text     <- trimws(input$objectives_text     %||% "")

    } else if (step == 4) {
      protocol$design_cluster_rct   <- input$design_cluster_rct   %||% "include"
      protocol$design_crossover_rct <- input$design_crossover_rct %||% "include"
      protocol$eligib_p_detail      <- trimws(input$eligib_p_detail %||% "")
      protocol$eligib_i_detail      <- trimws(input$eligib_i_detail %||% "")
      protocol$eligib_c_detail      <- trimws(input$eligib_c_detail %||% "")
      protocol$databases     <- input$databases  %||% c()
      protocol$db_other      <- trimws(input$db_other %||% "")
      if ("SLEEPI" %in% (input$databases %||% c()))
        protocol$sleepi_text <- trimws(input$sleepi_text_input %||% SLEEPI_TEXT_DEFAULT)
      protocol$registries    <- input$registries %||% c()
      protocol$reg_other_text <- trimws(input$reg_other_text %||% "")
      protocol$grey_lit      <- input$grey_lit   %||% c()
      protocol$grey_lit_other <- trimws(input$grey_lit_other %||% "")
      protocol$search_index_terms  <- isTRUE(input$search_index_terms)
      protocol$search_no_outcomes  <- isTRUE(input$search_no_outcomes)
      protocol$search_no_not       <- isTRUE(input$search_no_not)
      protocol$search_rct_filter   <- isTRUE(input$search_rct_filter)
      protocol$search_strategy_text <- trimws(input$search_strategy_text %||% "")
      protocol$contact_authors     <- isTRUE(input$contact_authors)
      protocol$study_records_data_mgmt  <- trimws(input$study_records_data_mgmt  %||% "")
      protocol$study_records_selection  <- trimws(input$study_records_selection  %||% "")
      protocol$study_records_extraction <- trimws(input$study_records_extraction %||% "")
      protocol$effect_measure_dichot <- input$effect_measure_dichot %||% "OR"
      protocol$effect_measure_cont   <- input$effect_measure_cont   %||% c("SMD")
      protocol$synthesis_criteria_text <- trimws(input$synthesis_criteria_text %||% "")
      protocol$model_type            <- input$model_type            %||% "random"
      protocol$rare_event            <- isTRUE(input$rare_event)
      protocol$sensitivity_selected  <- input$sensitivity_selected  %||% c()
      for (s in SENSITIVITY_DEFAULTS) {
        if (s$id %in% (protocol$sensitivity_selected %||% c())) {
          protocol$sensitivity_details[[s$id]] <-
            trimws(input[[paste0("sens_detail_", s$id)]] %||% "")
        }
      }
      for (sc in protocol$sensitivity_custom) {
        if (sc$id %in% (protocol$sensitivity_selected %||% c())) {
          protocol$sensitivity_details[[sc$id]] <-
            trimws(input[[paste0("sens_detail_", sc$id)]] %||% "")
        }
      }
      protocol$subgroup_pop   <- input$subgroup_pop   %||% c()
      protocol$subgroup_int   <- input$subgroup_int   %||% c()
      protocol$subgroup_study <- input$subgroup_study %||% c()
      for (item in (input$subgroup_pop %||% c())) {
        sid <- paste0("sub_detail_pop_", gsub("[^a-zA-Z0-9]", "_", item))
        protocol$subgroup_details[[sid]] <- trimws(input[[sid]] %||% "")
      }
      for (item in (input$subgroup_int %||% c())) {
        sid <- paste0("sub_detail_int_", gsub("[^a-zA-Z0-9]", "_", item))
        protocol$subgroup_details[[sid]] <- trimws(input[[sid]] %||% "")
      }
      for (item in (input$subgroup_study %||% c())) {
        sid <- paste0("sub_detail_study_", gsub("[^a-zA-Z0-9]", "_", item))
        protocol$subgroup_details[[sid]] <- trimws(input[[sid]] %||% "")
      }
      protocol$metabias_text  <- trimws(input$metabias_text %||% "")
      protocol$grade_text     <- trimws(input$grade_text    %||% "")

    } else if (step == 5) {
      protocol$reg_registry        <- input$reg_registry    %||% "PROSPERO"
      protocol$reg_number          <- trimws(input$reg_number     %||% "")
      protocol$reg_pending         <- isTRUE(input$reg_pending)
      protocol$reg_other_name      <- trimws(input$reg_other_name %||% "")
      protocol$amendments_plan     <- trimws(input$amendments_plan %||% "")
      protocol$support_source      <- trimws(input$support_source  %||% "")
      protocol$support_role        <- trimws(input$support_role    %||% "")
    }
  }

  # ── JSON load ──────────────────────────────────────────────────────────────────

  load_json_file <- function(path) {
    tryCatch({
      d <- jsonlite::fromJSON(path, simplifyVector = FALSE)
      str_fields <- c("p","i","c","o","t","research_question",
                      "db_other","reg_other_text","grey_lit_other",
                      "eligib_p_detail","eligib_i_detail","eligib_c_detail",
                      "search_strategy_text",
                      "study_records_data_mgmt","study_records_selection","study_records_extraction",
                      "rationale_condition","rationale_gap","objectives_text",
                      # backward compat
                      "rationale",
                      "reg_number","reg_other_name","amendments_plan",
                      "support_source","support_role",
                      "metabias_text","grade_text")
      for (f in str_fields) {
        if (f == "rationale" && is.null(d$rationale_condition))
          protocol$rationale_condition <- as.character(d[[f]] %||% "")
        else if (f != "rationale")
          protocol[[f]] <- as.character(d[[f]] %||% "")
      }
      # defaults for new text fields if missing in JSON
      if (nchar(trimws(protocol$study_records_data_mgmt))  == 0) protocol$study_records_data_mgmt  <- DEFAULT_DATA_MGMT
      if (nchar(trimws(protocol$study_records_selection))  == 0) protocol$study_records_selection  <- DEFAULT_SELECTION
      if (nchar(trimws(protocol$study_records_extraction)) == 0) protocol$study_records_extraction <- DEFAULT_EXTRACTION
      if (nchar(trimws(protocol$metabias_text)) == 0) protocol$metabias_text <- DEFAULT_METABIAS
      if (nchar(trimws(protocol$grade_text))    == 0) protocol$grade_text    <- DEFAULT_GRADE

      protocol$is_update              <- isTRUE(d$is_update)
      protocol$existing_reviews_checked <- isTRUE(d$existing_reviews_checked)
      protocol$other_info_confirmed   <- isTRUE(d$other_info_confirmed)
      protocol$authors                <- d$authors        %||% list()
      protocol$guarantor_idx          <- d$guarantor_idx  %||% 0
      protocol$databases  <- unlist(d$databases)  %||% c()
      protocol$sleepi_text <- as.character(d$sleepi_text %||% SLEEPI_TEXT_DEFAULT)
      protocol$registries <- unlist(d$registries) %||% c()
      protocol$grey_lit   <- unlist(d$grey_lit)   %||% c()
      protocol$outcomes   <- lapply(d$outcomes %||% list(), function(o) list(
        domain     = as.character(o$domain     %||% ""),
        name       = as.character(o$name       %||% ""),
        type       = as.character(o$type       %||% "continuous"),
        is_primary = isTRUE(o$is_primary)
      ))
      protocol$sensitivity_selected <- unlist(d$sensitivity_selected) %||% c()
      protocol$sensitivity_details  <- as.list(d$sensitivity_details  %||% list())
      protocol$other_analyses       <- d$other_analyses %||% list()
      protocol$subgroup_pop         <- unlist(d$subgroup_pop)         %||% c()
      protocol$subgroup_pop_custom  <- d$subgroup_pop_custom          %||% list()
      protocol$subgroup_int         <- unlist(d$subgroup_int)         %||% c()
      protocol$subgroup_int_custom  <- d$subgroup_int_custom          %||% list()
      protocol$subgroup_study       <- unlist(d$subgroup_study)       %||% c()
      protocol$subgroup_study_custom <- d$subgroup_study_custom       %||% list()
      for (f in c("search_index_terms","search_no_outcomes","search_no_not",
                  "search_rct_filter","contact_authors","rare_event","reg_pending"))
        protocol[[f]] <- isTRUE(d[[f]])
      protocol$effect_measure_dichot <- as.character(d$effect_measure_dichot %||% "OR")
      protocol$effect_measure_cont   <- unlist(d$effect_measure_cont %||% list("SMD"))
      protocol$synthesis_criteria_text <- as.character(d$synthesis_criteria_text %||% "Quantitative synthesis will be conducted if at least two studies report comparable outcomes with similar populations and interventions. Otherwise, narrative synthesis will be performed.")
      protocol$model_type            <- as.character(d$model_type            %||% "random")
      protocol$reg_registry          <- as.character(d$reg_registry          %||% "PROSPERO")
      protocol$design_cluster_rct    <- as.character(d$design_cluster_rct    %||% "include")
      protocol$design_crossover_rct  <- as.character(d$design_crossover_rct  %||% "include")
      protocol$cluster_rct_note      <- as.character(d$cluster_rct_note      %||% "The intracluster correlation coefficient (ICC) will be accounted for in the analysis.")
      protocol$crossover_rct_note    <- as.character(d$crossover_rct_note    %||% "Only data from the first phase will be used to avoid the carryover effect.")
      showNotification("Session loaded successfully.", type = "message")
      current_step(1)
    }, error = function(e)
      showNotification(paste("Failed to load JSON:", e$message), type = "error"))
  }

  observeEvent(input$upload_json_step1, {
    req(input$upload_json_step1)
    load_json_file(input$upload_json_step1$datapath)
  })

  # ════════════════════════════════════════════════════════════════════════════════
  # Step 1 — PICOT
  # ════════════════════════════════════════════════════════════════════════════════

  step1_ui <- function() {
    tagList(
      h3("Step 1: Define your PICOT"),
      checkboxInput("is_update",
        "This is an update of a previously published systematic review",
        value = isolate(protocol$is_update)),
      textAreaInput("picot_p", "P \u2014 Participants / Population",
        value = isolate(protocol$p),
        placeholder = "e.g., adults with chronic insomnia disorder",
        rows = 2, width = "100%"),
      textAreaInput("picot_i", "I \u2014 Intervention",
        value = isolate(protocol$i),
        placeholder = "e.g., cognitive behavioural therapy for insomnia (CBT-I)",
        rows = 2, width = "100%"),
      textAreaInput("picot_c", "C \u2014 Comparator",
        value = isolate(protocol$c),
        placeholder = "e.g., sleep hygiene education, waitlist control, treatment as usual",
        rows = 2, width = "100%"),
      textAreaInput("picot_o", "O \u2014 Outcomes",
        value = isolate(protocol$o),
        placeholder = "e.g., insomnia severity, sleep efficiency, adverse events",
        rows = 2, width = "100%"),
      textInput("picot_t", "T \u2014 Time point (optional)",
        value = isolate(protocol$t),
        placeholder = "e.g., post-treatment, 6-month follow-up", width = "100%"),
      hr(),
      h4("Research Question"),
      p("Auto-generated from the PICOT. Editable",
        style = "color:#555;font-size:0.9em;"),
      textAreaInput("research_question", NULL,
        value = isolate({
          rq <- protocol$research_question
          if (nchar(trimws(rq)) > 0) rq else ""
        }),
        rows = 2, width = "100%"),
      tags$div(style = "text-align:right;",
        actionButton("reset_rq", "\u21ba Auto-generate from PICOT again",
                     class = "btn btn-xs btn-link")),
      hr(),
      h4("Search for Existing Reviews"),
      p("Check these registries before finalising your review question:"),
      uiOutput("search_links"),
      p(em("Note: Search results may not identify all ongoing or planned reviews."),
        style = "color:#666;font-size:0.9em;"),
      uiOutput("existing_reviews_ui")
    )
  }

  output$existing_reviews_ui <- renderUI({
    checked <- isTRUE(protocol$existing_reviews_checked)
    border_color <- if (checked) "#28a745" else "#dc3545"
    bg_color     <- if (checked) "#f0fff4"  else "#fff5f5"
    icon         <- if (checked) "\u2713 Confirmed" else "\u26a0 Required"
    icon_color   <- if (checked) "#28a745" else "#dc3545"
    tags$div(
      style = paste0(
        "border:2px solid ", border_color, ";",
        "background:", bg_color, ";",
        "border-radius:6px;padding:12px 14px;margin-top:4px;"
      ),
      tags$div(
        style = "display:flex;align-items:center;gap:8px;margin-bottom:6px;",
        tags$span(
          style = paste0("font-weight:700;color:", icon_color, ";font-size:0.85em;",
                         "background:", border_color, ";color:#fff;",
                         "padding:2px 7px;border-radius:4px;"),
          icon
        ),
        tags$span(
          style = "font-weight:600;font-size:0.85em;color:#555;",
          "This checkbox is required to complete this section."
        )
      ),
      checkboxInput("existing_reviews_checked",
        tags$span(
          tags$strong("I have searched for existing reviews"),
          " and confirmed no identical review is registered or published."
        ),
        value = checked
      )
    )
  })

  # PICOT変更時にResearch Questionを自動更新（手動編集していない場合のみ）
  observe({
    pv <- input$picot_p %||% ""; iv <- input$picot_i %||% ""
    cv <- input$picot_c %||% ""; ov <- input$picot_o %||% ""
    if (all(nchar(trimws(c(pv, iv, cv, ov))) == 0)) return()
    pv <- if (nchar(trimws(pv)) == 0) "[Participants]" else pv
    iv <- if (nchar(trimws(iv)) == 0) "[Intervention]" else iv
    cv <- if (nchar(trimws(cv)) == 0) "[Comparator]"   else cv
    ov <- if (nchar(trimws(ov)) == 0) "[Outcomes]"     else ov
    new_auto <- as.character(glue("What is the effect of {iv} for {pv} on {ov} compared with {cv}?"))
    prev_auto <- isolate(protocol$auto_rq)
    rq_current <- isolate(protocol$research_question)
    protocol$auto_rq <- new_auto
    if (rq_current == "" || rq_current == prev_auto) {
      updateTextAreaInput(session, "research_question", value = new_auto)
      protocol$research_question <- new_auto
    }
  })

  observeEvent(input$reset_rq, {
    val <- isolate(protocol$auto_rq)
    updateTextAreaInput(session, "research_question", value = val)
    protocol$research_question <- val
  })

  output$search_links <- renderUI({
    enc <- utils::URLencode(trimws(paste(
      trimws(input$picot_p %||% ""), trimws(input$picot_i %||% ""))),
      reserved = TRUE)
    tags$ul(
      tags$li(tags$a("Search PubMed (meta-analyses)",
        href = paste0("https://pubmed.ncbi.nlm.nih.gov/?term=", enc,
                      "&filter=pubt.meta-analysis"), target = "_blank"),
        tags$span(" \u2014 meta-analysis filter applied",
                  style = "color:#888;font-size:.85em;")),
      tags$li(tags$a("Search PROSPERO",
        href = if (nchar(enc) > 0)
                 paste0("https://www.crd.york.ac.uk/prospero/#search?query=", enc)
               else "https://www.crd.york.ac.uk/prospero/", target = "_blank"),
        tags$span(" \u2014 may need manual entry", style = "color:#888;font-size:.85em;")),
      tags$li(tags$a("Search OSF Registrations",
        href = paste0("https://osf.io/search/?q=", enc, "&resourceType=Registration"),
        target = "_blank"),
        tags$span(" \u2014 filtered to pre-registered protocols",
                  style = "color:#888;font-size:.85em;"))
    )
  })

  # ════════════════════════════════════════════════════════════════════════════════
  # Step 2 — Authors  (PRISMA-P Items 3a + 3b)
  # ════════════════════════════════════════════════════════════════════════════════

  step2_ui <- function() {
    tagList(
      h3("Step 2: Author Information"),
      wellPanel(
        h4("Add Author", tags$small(" (PRISMA-P Item 3a)", style = "color:#888;")),
        textInput("author_name",    "Name *",
                  placeholder = "Taro Yamada", width = "100%"),
        textInput("author_affil",   "Affiliation",
                  placeholder = "Technical University of Munich", width = "100%"),
        textInput("author_email",   "Email",
                  placeholder = "taro@example.com", width = "100%"),
        textInput("author_address", "Mailing address (for corresponding author)",
                  placeholder = "Ismaningerstr. 22, 81675 München, Germany", width = "100%"),
        checkboxInput("author_is_corresp",
          tags$span(tags$strong("Corresponding author"),
                    " (only one per protocol — selecting this will unset others)"),
          FALSE),
        checkboxInput("author_domain_expert", "Domain expert",        FALSE),
        checkboxInput("author_sr_experience", "Has SR&MA experience", FALSE),
        actionButton("btn_add_author", "Add Author", class = "btn btn-success")
      ),
      h4("Author List"),
      uiOutput("author_list_ui"),
      uiOutput("author_alerts")
    )
  }

  observeEvent(input$btn_add_author, {
    name <- trimws(input$author_name %||% "")
    if (nchar(name) == 0) {
      showNotification("Author name is required.", type = "warning"); return()
    }
    is_corresp <- isTRUE(input$author_is_corresp)
    # Enforce single corresp
    if (is_corresp) {
      for (j in seq_along(protocol$authors))
        protocol$authors[[j]]$is_corresp <- FALSE
    }
    protocol$authors <- c(protocol$authors, list(list(
      name             = name,
      affiliation      = trimws(input$author_affil %||% ""),
      email            = trimws(input$author_email %||% ""),
      address          = trimws(input$author_address %||% ""),
      is_corresp       = is_corresp,
      is_domain_expert = isTRUE(input$author_domain_expert),
      has_sr_experience= isTRUE(input$author_sr_experience),
      contributions    = c()
    )))
    for (id in c("author_name","author_affil","author_email","author_address"))
      updateTextInput(session, id, value = "")
    for (id in c("author_is_corresp","author_domain_expert","author_sr_experience"))
      updateCheckboxInput(session, id, value = FALSE)
  })

  output$author_list_ui <- renderUI({
    authors <- protocol$authors
    n <- length(authors)
    if (n == 0) return(p("No authors added yet.", style = "color:#999;"))
    tagList(lapply(seq_along(authors), function(i) {
      a <- authors[[i]]
      label <- a$name
      if (nchar(a$affiliation %||% "") > 0) label <- paste0(label, " \u2014 ", a$affiliation)
      if (nchar(a$email %||% "") > 0)       label <- paste0(label, " <", a$email, ">")
      badges <- tagList(
        if (isTRUE(a$is_corresp))        tags$span("Corresp.",      class = "badge-tag tag-blue")   else NULL,
        if (isTRUE(a$is_domain_expert))  tags$span("Domain expert", class = "badge-tag tag-green")  else NULL,
        if (isTRUE(a$has_sr_experience)) tags$span("SR experience", class = "badge-tag tag-purple") else NULL
      )
      wellPanel(style = "padding:10px;margin-bottom:6px;",
        fluidRow(
          column(10, tags$p(tags$strong(paste0(i, ". ")), label), badges),
          column(2, style = "text-align:right;padding-top:4px;",
            tags$div(style = "display:inline-flex;flex-direction:column;gap:2px;",
              if (i > 1)
                actionButton(paste0("up_author_", i), "\u25b2",
                  class = "btn btn-xs btn-default", style = "padding:1px 6px;")
              else
                tags$span(style = "display:inline-block;width:28px;"),
              if (i < n)
                actionButton(paste0("dn_author_", i), "\u25bc",
                  class = "btn btn-xs btn-default", style = "padding:1px 6px;")
              else
                tags$span(style = "display:inline-block;width:28px;")
            )
          )
        ),
        tags$div(style = "margin-top:6px;",
          checkboxInput(paste0("corresp_", i),
            tags$span("Corresponding author", style = "font-size:0.9em;"),
            isTRUE(a$is_corresp)),
          checkboxInput(paste0("domexp_", i),
            tags$span("Domain expert", style = "font-size:0.9em;"),
            isTRUE(a$is_domain_expert)),
          checkboxInput(paste0("srexp_", i),
            tags$span("SR&MA experience", style = "font-size:0.9em;"),
            isTRUE(a$has_sr_experience))
        ),
        actionButton(paste0("rm_author_", i), "Remove", class = "btn btn-xs btn-danger")
      )
    }))
  })

  observe({
    lapply(seq_along(protocol$authors), function(i) {
      if (i > 1)
        observeEvent(input[[paste0("up_author_", i)]], {
          au <- protocol$authors
          au[c(i-1, i)] <- au[c(i, i-1)]
          protocol$authors <- au
        }, ignoreInit = TRUE, once = TRUE)
      if (i < length(protocol$authors))
        observeEvent(input[[paste0("dn_author_", i)]], {
          au <- protocol$authors
          au[c(i, i+1)] <- au[c(i+1, i)]
          protocol$authors <- au
        }, ignoreInit = TRUE, once = TRUE)
    })
  })

  output$contributions_section_ui <- renderUI({
    authors <- protocol$authors
    if (length(authors) == 0) return(NULL)
    guar_choices <- setNames(as.character(seq_along(authors)),
                             sapply(authors, function(a) a$name))
    wellPanel(
      p("Select roles for each author. The Guarantor takes overall responsibility."),
      uiOutput("contributions_checkboxes_ui"),
      hr(),
      selectInput("guarantor_idx",
        tags$span(tags$strong("Guarantor"), " (one author who takes overall responsibility)"),
        choices  = c("— select —" = "0", guar_choices),
        selected = as.character(isolate(protocol$guarantor_idx)), width = "100%")
    )
  })

  output$contributions_checkboxes_ui <- renderUI({
    tagList(lapply(seq_along(protocol$authors), function(i) {
      a <- protocol$authors[[i]]
      tags$div(style = "margin-bottom:8px;",
        tags$p(tags$strong(a$name), style = "margin-bottom:4px;"),
        checkboxGroupInput(paste0("contrib_", i), NULL,
          choices  = CONTRIB_TYPES,
          selected = a$contributions %||% c(),
          inline   = TRUE)
      )
    }))
  })

  output$author_alerts <- renderUI({
    authors <- protocol$authors; n <- length(authors)
    has_domain  <- any(sapply(authors, function(a) isTRUE(a$is_domain_expert)))
    has_sr      <- any(sapply(authors, function(a) isTRUE(a$has_sr_experience)))
    has_corresp <- any(sapply(authors, function(a) isTRUE(a$is_corresp)))
    msgs <- list()
    if (n < 2)
      msgs <- c(msgs, list(div(class="alert alert-warning",
        tags$strong("Need \u22652 authors."))))
    if (n >= 2 && !has_corresp)
      msgs <- c(msgs, list(div(class="alert alert-warning",
        tags$strong("Corresponding author not designated."))))
    if (n > 0 && !has_domain)
      msgs <- c(msgs, list(div(class="alert alert-danger",
        tags$strong("No domain expert."),
        " Include at least one clinical expert.")))
    if (n > 0 && !has_sr)
      msgs <- c(msgs, list(div(class="alert alert-danger",
        tags$strong("No SR&MA experience."),
        " Include at least one person with SR experience.")))
    if (length(msgs) == 0 && n >= 2)
      msgs <- list(div(class="alert alert-success",
        "\u2713 Author requirements met."))
    msgs
  })

  observe({
    lapply(seq_along(protocol$authors), function(i) {
      observeEvent(input[[paste0("corresp_", i)]], {
        val <- isTRUE(input[[paste0("corresp_", i)]])
        if (val) {
          for (j in seq_along(protocol$authors))
            protocol$authors[[j]]$is_corresp <- (j == i)
        } else {
          protocol$authors[[i]]$is_corresp <- FALSE
        }
      }, ignoreInit = TRUE)
      observeEvent(input[[paste0("domexp_", i)]], {
        protocol$authors[[i]]$is_domain_expert <- isTRUE(input[[paste0("domexp_", i)]])
      }, ignoreInit = TRUE)
      observeEvent(input[[paste0("srexp_", i)]], {
        protocol$authors[[i]]$has_sr_experience <- isTRUE(input[[paste0("srexp_", i)]])
      }, ignoreInit = TRUE)
      observeEvent(input[[paste0("contrib_", i)]], {
        protocol$authors[[i]]$contributions <- input[[paste0("contrib_", i)]] %||% c()
      }, ignoreInit = TRUE)
    })
  })

  # rm_author: observe外で一度だけ登録（重複observerによる複数削除バグを防ぐ）
  lapply(seq_len(30), function(i) {
    observeEvent(input[[paste0("rm_author_", i)]], {
      if (i <= length(protocol$authors))
        protocol$authors <- protocol$authors[-i]
    }, ignoreInit = TRUE)
  })

  observeEvent(input$guarantor_idx, {
    idx <- suppressWarnings(as.integer(input$guarantor_idx %||% "0"))
    if (!is.na(idx)) protocol$guarantor_idx <- idx
  }, ignoreInit = TRUE)

  # ════════════════════════════════════════════════════════════════════════════════
  # Step 3 — Introduction  (PRISMA-P Items 6 & 7)
  # ════════════════════════════════════════════════════════════════════════════════

  step3_ui <- function() {
    auto_obj <- local({
      pv <- isolate(protocol$p); iv <- isolate(protocol$i)
      cv <- isolate(protocol$c); ov <- isolate(protocol$o)
      pv <- if (nchar(trimws(pv)) == 0) "[Participants]" else pv
      iv <- if (nchar(trimws(iv)) == 0) "[Intervention]" else iv
      cv <- if (nchar(trimws(cv)) == 0) "[Comparator]"   else cv
      ov <- if (nchar(trimws(ov)) == 0) "[Outcomes]"     else ov
      glue("In this study, we will perform a systematic review and meta-analyse of the efficacy and ",
           "acceptability of {iv} in {pv} compared with {cv} on outcomes including {ov}.")
    })
    init_obj <- isolate({
      obj <- protocol$objectives_text
      if (nchar(trimws(obj)) > 0) obj else auto_obj
    })
    tagList(
      h3("Step 3: Introduction"),

      h4("Rationale", tags$small(" (PRISMA-P Item 6)", style = "color:#888;")),
      h5("(1) Why the condition/intervention matters"),
      p("Describe the clinical burden, prevalence, and why the intervention is important.",
        style = "color:#555;font-size:0.9em;"),
      textAreaInput("rationale_condition", NULL,
        value       = isolate(protocol$rationale_condition),
        placeholder = paste0(
          "e.g., Insomnia disorder affects approximately 10% of the adult population and is ",
          "associated with significant impairment in daytime functioning, quality of life, and ",
          "mental health outcomes. Cognitive behavioral therapy for insomnia (CBT-I) is the ",
          "recommended first-line treatment according to major clinical guidelines..."),
        rows = 6, width = "100%"),
      hr(),
      h5("(2) Evidence gap"),
      p("Describe the current evidence base, its limitations, and why this SR&MA is needed.",
        style = "color:#555;font-size:0.9em;"),
      textAreaInput("rationale_gap", NULL,
        value       = isolate(protocol$rationale_gap),
        placeholder = paste0(
          "e.g., Despite several randomized controlled trials, no comprehensive meta-analysis ",
          "has synthesized the evidence on... Previous reviews are limited by... The present ",
          "systematic review and meta-analysis aims to address these gaps by..."),
        rows = 6, width = "100%"),
      uiOutput("update_rationale_note"),
      hr(),

      h4("Objectives", tags$small(" (PRISMA-P Item 7)", style = "color:#888;")),
      p("Auto-generated from PICOT. You can edit manually.",
        style = "color:#555;font-size:0.9em;"),
      textAreaInput("objectives_text", NULL,
        value = init_obj, rows = 4, width = "100%"),
      tags$div(style = "text-align:right;",
        actionButton("reset_objectives", "\u21ba Reset to auto-generated",
                     class = "btn btn-xs btn-link"))
    )
  }

  output$update_rationale_note <- renderUI({
    if (!isTRUE(input$is_update %||% isolate(protocol$is_update))) return(NULL)
    tagList(
      hr(),
      h5("(3) Why an update is needed"),
      p("See: ",
        tags$a("Garner et al. BMJ 2016 (doi:10.1136/bmj.i3507)",
               href = "https://doi.org/10.1136/bmj.i3507", target = "_blank"),
        " for guidance on when and how to update systematic reviews.",
        style = "color:#555;font-size:0.9em;"),
      textAreaInput("rationale_update", NULL,
        value = isolate(protocol$rationale_update),
        placeholder = paste0(
          "e.g., The previous version was published in [year]. Since then, [N] new RCTs have ",
          "been published, which may substantially change the conclusions regarding..."),
        rows = 4, width = "100%")
    )
  })

  observeEvent(input$reset_objectives, {
    pv <- isolate(protocol$p); iv <- isolate(protocol$i)
    cv <- isolate(protocol$c); ov <- isolate(protocol$o)
    pv <- if (nchar(trimws(pv)) == 0) "[Participants]" else pv
    iv <- if (nchar(trimws(iv)) == 0) "[Intervention]" else iv
    cv <- if (nchar(trimws(cv)) == 0) "[Comparator]"   else cv
    ov <- if (nchar(trimws(ov)) == 0) "[Outcomes]"     else ov
    updateTextAreaInput(session, "objectives_text",
      value = glue("In this study, we will perform a systematic review and meta-analyse of the efficacy ",
                   "and acceptability of {iv} in {pv} compared with {cv} on outcomes including {ov}."))
  })

  # ════════════════════════════════════════════════════════════════════════════════
  # Step 4 — Methods  (accordion)
  # ════════════════════════════════════════════════════════════════════════════════

  step4_ui <- function() {
    tagList(
      h3("Step 4: Methods"),
      uiOutput("methods_progress"),
      tags$div(class = "panel-group", id = "methods_accordion",

        # ── 4a Eligibility ───────────────────────────────────────────────────────
        accordion_panel("eligib", "Eligibility Criteria (PRISMA-P Item 8)",
          "methods_status_eligib",
          tagList(
            h5("Study design"),
            p("Randomized controlled trials (RCTs) will be included."),
            fluidRow(
              column(6, radioButtons("design_cluster_rct", "Cluster RCTs",
                choices  = c("Include" = "include", "Exclude" = "exclude"),
                selected = isolate(protocol$design_cluster_rct), inline = TRUE)),
              column(6, radioButtons("design_crossover_rct", "Crossover RCTs",
                choices  = c("Include" = "include", "Exclude" = "exclude"),
                selected = isolate(protocol$design_crossover_rct), inline = TRUE))
            ),
            uiOutput("design_notes_ui"),
            hr(),
            h5("Participants (P)"),
            p(tags$em(paste0("From Step 1: ",
              if (nchar(isolate(protocol$p)) > 0) isolate(protocol$p)
              else "[not yet specified]"))),
            textAreaInput("eligib_p_detail",
              "Additional eligibility details (diagnostic criteria, symptom thresholds, etc.)",
              value       = isolate(protocol$eligib_p_detail),
              placeholder = "e.g., DSM-5 diagnosis of insomnia disorder, OR ISI score \u22658",
              rows = 3, width = "100%"),
            hr(),
            h5("Intervention (I) and Comparator (C)"),
            p(tags$em(paste0(
              "I: ", if (nchar(isolate(protocol$i)) > 0) isolate(protocol$i) else "[not yet specified]",
              " | C: ", if (nchar(isolate(protocol$c)) > 0) isolate(protocol$c) else "[not yet specified]"))),
            textAreaInput("eligib_i_detail", "Intervention definition",
              value       = isolate(protocol$eligib_i_detail),
              placeholder = "e.g., any format of CBT-I (individual/group, in-person/digital)",
              rows = 2, width = "100%"),
            textAreaInput("eligib_c_detail", "Comparator definition",
              value       = isolate(protocol$eligib_c_detail),
              placeholder = "e.g., waitlist, treatment as usual, active control",
              rows = 2, width = "100%")
          )
        ),

        # ── 4b Information Sources ───────────────────────────────────────────────
        accordion_panel("info", "Information Sources (PRISMA-P Item 9)",
          "methods_status_info",
          tagList(
            p(tags$strong("Electronic databases")),
            uiOutput("db_alert"),
            checkboxGroupInput("databases", NULL,
              choices = c("SLEEPI database" = "SLEEPI",
                          "MEDLINE" = "MEDLINE", "Embase" = "Embase",
                          "Cochrane CENTRAL" = "Cochrane CENTRAL",
                          "PsycINFO" = "PsycINFO"),
              selected = isolate(protocol$databases)),
            textInput("db_other", "Other databases (comma-separated)",
              value = isolate(protocol$db_other),
              placeholder = "e.g., CINAHL, LILACS", width = "100%"),
            uiOutput("sleepi_text_ui"),
            uiOutput("info_optional_ui")
          )
        ),

        # ── 4c Search Strategy ───────────────────────────────────────────────────
        accordion_panel("search", "Search Strategy (PRISMA-P Item 10)",
          "methods_status_search",
          uiOutput("search_strategy_full_ui")
        ),

        # ── 4d Study Records ─────────────────────────────────────────────────────
        accordion_panel("records", "Study Records (PRISMA-P Items 11a\u201311c)",
          "methods_status_records",
          tagList(
            p(style = "color:#888;font-size:0.85em;",
              "Pre-filled with standard text. Edit as needed."),
            h5("11a \u2014 Data Management"),
            textAreaInput("study_records_data_mgmt", NULL,
              value = isolate(protocol$study_records_data_mgmt),
              rows = 4, width = "100%"),
            hr(),
            h5("11b \u2014 Selection Process"),
            textAreaInput("study_records_selection", NULL,
              value = isolate(protocol$study_records_selection),
              rows = 4, width = "100%"),
            hr(),
            h5("11c \u2014 Data Collection Process"),
            textAreaInput("study_records_extraction", NULL,
              value = isolate(protocol$study_records_extraction),
              rows = 5, width = "100%"),
            checkboxInput("contact_authors",
              "Corresponding authors will be contacted to request missing or unclear data.",
              value = isolate(protocol$contact_authors))
          )
        ),

        # ── 4e Outcomes ──────────────────────────────────────────────────────────
        accordion_panel("outcomes", "Outcomes (PRISMA-P Item 13)",
          "methods_status_outcomes",
          tagList(
            p("Define primary (\u22643 recommended) and secondary outcomes.",
              style = "color:#555;font-size:0.9em;"),
            wellPanel(
              h5("Add Outcome"),
              textInput("outcome_domain", "Outcome domain *",
                placeholder = "e.g., insomnia severity", width = "100%"),
              textInput("outcome_name",
                tags$span("Outcome measure(s)",
                          tags$small(" (comma-separated; list in priority order if multiple)",
                                     style = "color:#888;")),
                placeholder = "e.g., Insomnia Severity Index (ISI), Pittsburgh Sleep Quality Index (PSQI)",
                width = "100%"),
              fluidRow(
                column(6, radioButtons("outcome_type", "Measurement type",
                  choices = c("Continuous" = "continuous", "Dichotomous" = "dichotomous"),
                  inline = TRUE)),
                column(6, checkboxInput("outcome_is_primary", "Primary outcome", TRUE))
              ),
              p(style = "color:#888;font-size:0.8em;",
                "When multiple measures are listed, the first takes priority for meta-analysis. "),
              actionButton("btn_add_outcome", "Add Outcome", class = "btn btn-success")
            ),
            h5("Outcome List"),
            uiOutput("outcome_list_ui"),
            uiOutput("outcome_alerts")
          )
        ),

        # ── 4f Data Synthesis ────────────────────────────────────────────────────
        accordion_panel("synthesis", "Data Synthesis (PRISMA-P Items 15a\u201315d)",
          "methods_status_synthesis",
          tagList(
            div(style = "margin-bottom:12px;",
              tags$label(tags$strong("15a \u2014 Criteria for synthesis"),
                style = "display:block;margin-bottom:4px;"),
              p("Edit the default text if needed.",
                style = "color:#888;font-size:0.85em;margin:0 0 6px;"),
              textAreaInput("synthesis_criteria_text", NULL,
                value = isolate(protocol$synthesis_criteria_text),
                rows = 3, width = "100%")),
            h5("15b \u2014 Summary measures"),
            uiOutput("effect_measure_ui"),
            hr(),
            h5("Statistical model"),
            radioButtons("model_type", NULL,
              choices  = c("Random-effects (default)" = "random",
                           "Common-effect (rare events only)" = "common"),
              selected = isolate(protocol$model_type)),
            uiOutput("rare_event_ui"),
            hr(),
            h5("15c \u2014 Sensitivity analyses"),
            uiOutput("sensitivity_all_ui"),
            uiOutput("sensitivity_details_ui"),
            wellPanel(style = "padding:8px;background:#fafafa;",
              fluidRow(
                column(9, textInput("sens_custom_new", NULL,
                  placeholder = "Add custom sensitivity analysis...", width = "100%")),
                column(3, actionButton("btn_add_sens_custom", "Add",
                  class = "btn btn-default btn-sm", style = "margin-top:0;"))
              )
            ),
            hr(),
            h5("15d \u2014 Subgroup analyses"),
            tags$div(class = "alert alert-info",
              tags$strong("Note on credibility: "),
              "For subgroup analyses based on population characteristics, consult ",
              tags$a("ICEMAN (Schandelmaier et al., CMAJ 2020)",
                     href = "https://doi.org/10.1503/cmaj.200077", target = "_blank"), "."),
            p(tags$strong("Population characteristics")),
            uiOutput("subgroup_pop_ui"),
            uiOutput("subgroup_pop_details_ui"),
            fluidRow(
              column(9, textInput("subgroup_pop_new", NULL,
                placeholder = "Add custom item...", width = "100%")),
              column(3, actionButton("btn_add_subgroup_pop", "Add",
                class = "btn btn-default btn-sm", style = "margin-top:0;"))
            ),
            p(tags$strong("Intervention characteristics")),
            uiOutput("subgroup_int_ui"),
            uiOutput("subgroup_int_details_ui"),
            fluidRow(
              column(9, textInput("subgroup_int_new", NULL,
                placeholder = "Add custom item...", width = "100%")),
              column(3, actionButton("btn_add_subgroup_int", "Add",
                class = "btn btn-default btn-sm", style = "margin-top:0;"))
            ),
            p(tags$strong("Study characteristics")),
            uiOutput("subgroup_study_ui"),
            uiOutput("subgroup_study_details_ui"),
            fluidRow(
              column(9, textInput("subgroup_study_new", NULL,
                placeholder = "Add custom item...", width = "100%")),
              column(3, actionButton("btn_add_subgroup_study", "Add",
                class = "btn btn-default btn-sm", style = "margin-top:0;"))
            )
          )
        ),

        # ── 4g Meta-bias & GRADE ─────────────────────────────────────────────────
        accordion_panel("metabias", "Meta-bias & GRADE (PRISMA-P Items 16\u201317)",
          "methods_status_metabias",
          tagList(
            p(style = "color:#888;font-size:0.85em;",
              "Pre-filled with standard text. Edit as needed."),
            h5("16 \u2014 Meta-bias Assessment"),
            textAreaInput("metabias_text", NULL,
              value = isolate(protocol$metabias_text),
              rows = 5, width = "100%"),
            hr(),
            h5("17 \u2014 Confidence in Cumulative Evidence (GRADE)"),
            textAreaInput("grade_text", NULL,
              value = isolate(protocol$grade_text),
              rows = 5, width = "100%")
          )
        )
      )
    )
  }

  # Methods section completion reactives ─────────────────────────────────────────

  methods_done_eligib   <- reactive(TRUE)  # design defaults always set
  methods_done_info     <- reactive({
    if ("SLEEPI" %in% protocol$databases) return(TRUE)
    db_total <- length(protocol$databases) +
      ifelse(nchar(trimws(protocol$db_other)) > 0,
             length(strsplit(trimws(protocol$db_other), ",")[[1]]), 0)
    db_total >= 2
  })
  methods_done_search   <- reactive({
    "SLEEPI" %in% protocol$databases ||
      nchar(trimws(protocol$search_strategy_text)) > 0
  })
  methods_done_records  <- reactive(TRUE)  # always pre-filled
  methods_done_outcomes <- reactive(length(protocol$outcomes) > 0)
  methods_done_synthesis <- reactive({
    length(protocol$outcomes) > 0 && nchar(trimws(protocol$model_type %||% "")) > 0
  })
  methods_done_metabias <- reactive(TRUE)  # always pre-filled

  output$methods_status_eligib   <- renderUI(acc_status(methods_done_eligib()))
  output$methods_status_info     <- renderUI(acc_status(methods_done_info()))
  output$methods_status_search   <- renderUI(acc_status(methods_done_search()))
  output$methods_status_records  <- renderUI(acc_status(methods_done_records()))
  output$methods_status_outcomes <- renderUI(acc_status(methods_done_outcomes()))
  output$methods_status_synthesis<- renderUI(acc_status(methods_done_synthesis()))
  output$methods_status_metabias <- renderUI(acc_status(methods_done_metabias()))

  output$methods_progress <- renderUI({
    sections <- c("Eligibility", "Info Sources", "Search", "Records",
                  "Outcomes", "Synthesis", "Meta-bias")
    panel_ids <- c("eligib", "info", "search", "records",
                   "outcomes", "synthesis", "metabias")
    dones <- c(methods_done_eligib(), methods_done_info(), methods_done_search(),
               methods_done_records(), methods_done_outcomes(),
               methods_done_synthesis(), methods_done_metabias())
    n_done <- sum(dones)
    cls <- if (n_done == 7) "alert-success" else "alert-warning"
    scroll_js <- function(pid)
      paste0("document.getElementById('section-", pid,
             "').scrollIntoView({behavior:'smooth',block:'start'});")
    badges <- tagList(lapply(seq_along(sections), function(i) {
      if (dones[i])
        tags$span(class = "badge-tag tag-green",
                  style = "cursor:pointer;",
                  onclick = scroll_js(panel_ids[i]),
                  paste0("\u2713 ", sections[i]))
      else
        tags$span(class = "badge-tag",
                  style = "background:#fff3cd;color:#856404;border:1px solid #ffc107;cursor:pointer;",
                  onclick = scroll_js(panel_ids[i]),
                  sections[i])
    }))
    div(class = paste("alert", cls), style = "margin-bottom:12px;",
      tags$strong(paste0(n_done, "/7 sections complete")), br(), badges)
  })

  # Design notes ─────────────────────────────────────────────────────────────────
  output$design_notes_ui <- renderUI({
    notes <- list()
    if (identical(input$design_cluster_rct %||% "include", "include"))
      notes <- c(notes, list(
        div(style = "margin-top:6px;",
          tags$label(tags$strong("Cluster RCTs:"),
            style = "font-size:0.9em;display:block;margin-bottom:2px;"),
          textInput("cluster_rct_note", NULL,
            value = isolate(protocol$cluster_rct_note),
            width = "100%")
        )
      ))
    if (identical(input$design_crossover_rct %||% "include", "include"))
      notes <- c(notes, list(
        div(style = "margin-top:6px;",
          tags$label(tags$strong("Crossover RCTs:"),
            style = "font-size:0.9em;display:block;margin-bottom:2px;"),
          textInput("crossover_rct_note", NULL,
            value = isolate(protocol$crossover_rct_note),
            width = "100%")
        )
      ))
    tagList(notes)
  })

  observeEvent(input$cluster_rct_note, {
    protocol$cluster_rct_note <- input$cluster_rct_note
  }, ignoreInit = TRUE)

  observeEvent(input$crossover_rct_note, {
    protocol$crossover_rct_note <- input$crossover_rct_note
  }, ignoreInit = TRUE)

  # SLEEPI text UI ───────────────────────────────────────────────────────────────
  output$sleepi_text_ui <- renderUI({
    if (!"SLEEPI" %in% (input$databases %||% c())) return(NULL)
    tagList(
      div(class = "alert alert-success",
        tags$strong("\u2713 SLEEPI selected: "),
        "Information Sources and Search Strategy sections will be marked complete. ",
        "Edit the text below if needed."),
      textAreaInput("sleepi_text_input",
        "SLEEPI description (used in protocol for both Information Sources and Search Strategy)",
        value = isolate(protocol$sleepi_text),
        rows = 6, width = "100%")
    )
  })

  observeEvent(input$sleepi_text_input, {
    protocol$sleepi_text <- trimws(input$sleepi_text_input %||% SLEEPI_TEXT_DEFAULT)
  }, ignoreInit = TRUE)

  # Helper: greyout wrapper ───────────────────────────────────────────────────────
  sleepi_greyout <- function(content) {
    tagList(
      div(class = "alert alert-info", style = "margin-bottom:10px;",
        tags$strong("\u2713 SLEEPI selected \u2014 "),
        "this section is covered by the SLEEPI database and is not required."
      ),
      div(style = "opacity:0.35; pointer-events:none; user-select:none;", content)
    )
  }

  # Info optional (Trial registries + Grey literature) ───────────────────────────
  output$info_optional_ui <- renderUI({
    use_sleepi <- "SLEEPI" %in% (input$databases %||% c())
    content <- tagList(
      hr(),
      p(tags$strong("Trial registries"), " (optional)"),
      checkboxGroupInput("registries", NULL,
        choices  = c("ClinicalTrials.gov" = "ClinicalTrials.gov",
                     "WHO ICTRP" = "WHO ICTRP"),
        selected = isolate(protocol$registries)),
      textInput("reg_other_text", "Other registries (comma-separated)",
        value = isolate(protocol$reg_other_text),
        placeholder = "e.g., UMIN, ISRCTN", width = "100%"),
      hr(),
      p(tags$strong("Grey literature"), " (optional)"),
      checkboxGroupInput("grey_lit", NULL,
        choices = c("Conference abstracts"   = "Conference abstracts",
                    "Dissertation/thesis"    = "Dissertation/thesis",
                    "Government reports"     = "Government reports"),
        selected = isolate(protocol$grey_lit)),
      textInput("grey_lit_other", "Other grey literature (comma-separated)",
        value = isolate(protocol$grey_lit_other),
        placeholder = "e.g., Clinical study reports", width = "100%")
    )
    if (use_sleepi) sleepi_greyout(content) else content
  })

  # Search Strategy full UI ───────────────────────────────────────────────────────
  output$search_strategy_full_ui <- renderUI({
    use_sleepi <- "SLEEPI" %in% (input$databases %||% c())
    content <- tagList(
      p(tags$strong("Search strategy checklist")),
      checkboxInput("search_index_terms",
        "Index terms (MeSH/Emtree) AND free-text words are used for both P and I.",
        value = isolate(protocol$search_index_terms)),
      checkboxInput("search_no_outcomes",
        "Outcomes (O) are NOT included in the search string.",
        value = isolate(protocol$search_no_outcomes)),
      checkboxInput("search_no_not",
        "The NOT operator is NOT used in the search string.",
        value = isolate(protocol$search_no_not)),
      checkboxInput("search_rct_filter",
        "An externally validated RCT filter is used (not the default PubMed Clinical Queries filter).",
        value = isolate(protocol$search_rct_filter)),
      uiOutput("search_checklist_status"),
      hr(),
      p(tags$strong("Search strategy (paste at least one database strategy below):")),
      div(class = "alert alert-info",
        "A draft search strategy for at least one database must be appended to the protocol."),
      textAreaInput("search_strategy_text", NULL,
        value       = isolate(protocol$search_strategy_text),
        placeholder = paste0(
          "Paste your draft search strategy here.\n",
          "e.g., MEDLINE (Ovid) search:\n",
          "1. insomnia.mp. OR sleep initiation and maintenance disorders/\n",
          "2. cognitive behavio?ral therapy.mp. OR CBT-I.mp.\n",
          "3. 1 AND 2\n",
          "4. randomized controlled trial.pt.\n",
          "5. 3 AND 4"),
        rows = 10, width = "100%"),
      hr(),
      p(tags$strong("Useful resources (for guidance):")),
      tags$ul(
        tags$li(tags$a("PRISMA-S (Rethlefsen et al., Syst Rev 2021)",
          href = "https://doi.org/10.1186/s13643-020-01542-z", target = "_blank")),
        tags$li(tags$a("PRESS Peer Review of Electronic Search Strategies (McGowan et al., J Clin Epidemiol 2016)",
          href = "https://doi.org/10.1016/j.jclinepi.2016.01.021", target = "_blank"))
      )
    )
    if (use_sleepi) sleepi_greyout(content) else content
  })

  # DB alert ─────────────────────────────────────────────────────────────────────
  output$db_alert <- renderUI({
    dbs <- input$databases %||% c()
    if ("SLEEPI" %in% dbs) return(NULL)
    n   <- length(dbs)
    oth <- trimws(input$db_other %||% "")
    n_oth <- if (nchar(oth) > 0) length(strsplit(oth, ",")[[1]]) else 0
    total <- n + n_oth
    if (total < 2)
      div(class = "alert alert-warning", tags$strong("Warning:"),
        " At least two databases recommended.")
    else
      div(class = "alert alert-success", paste0(total, " database(s) selected. \u2713"))
  })

  # Search checklist status ──────────────────────────────────────────────────────
  output$search_checklist_status <- renderUI({
    n <- sum(c(isTRUE(input$search_index_terms), isTRUE(input$search_no_outcomes),
               isTRUE(input$search_no_not), isTRUE(input$search_rct_filter)))
    if (n == 4)
      div(class = "alert alert-success", "\u2713 All checklist items passed.")
    else
      div(class = "alert alert-warning",
        paste0(n, "/4 checklist items completed."))
  })

  # Outcomes: add / list / alerts ────────────────────────────────────────────────
  observeEvent(input$btn_add_outcome, {
    domain <- trimws(input$outcome_domain %||% "")
    if (nchar(domain) == 0) {
      showNotification("Outcome domain is required.", type = "warning"); return()
    }
    protocol$outcomes <- c(protocol$outcomes, list(list(
      domain     = domain,
      name       = trimws(input$outcome_name %||% ""),
      type       = input$outcome_type %||% "continuous",
      is_primary = isTRUE(input$outcome_is_primary)
    )))
    updateTextInput(session, "outcome_domain", value = "")
    updateTextInput(session, "outcome_name",   value = "")
    updateRadioButtons(session, "outcome_type", selected = "continuous")
    updateCheckboxInput(session, "outcome_is_primary", value = TRUE)
  })

  output$outcome_list_ui <- renderUI({
    tryCatch({
    outcomes <- protocol$outcomes
    n <- length(outcomes)
    if (n == 0) return(p("No outcomes added yet.", style = "color:#999;"))
    tagList(lapply(seq_along(outcomes), function(i) {
      o <- outcomes[[i]]
      o_is_primary <- isTRUE(o$is_primary)
      o_type   <- as.character(o$type   %||% "")
      o_domain <- as.character(o$domain %||% "")
      o_name   <- as.character(o$name   %||% "")
      badge_pri  <- if (o_is_primary)
        tags$span("Primary",   class = "badge-tag tag-blue")
      else
        tags$span("Secondary", class = "badge-tag tag-green")
      badge_type <- tags$span(o_type, class = "badge-tag",
        style = "background:#f3f4f6;color:#374151;")
      meas_str <- if (nchar(o_name) > 0) paste0(" \u2014 ", o_name) else ""
      fluidRow(
        column(8, tags$p(tags$strong(paste0(i, ". ")),
          tags$strong(o_domain), meas_str, " ", badge_pri, " ", badge_type)),
        column(2, style = "text-align:right;padding-top:4px;",
          tags$div(style = "display:inline-flex;gap:2px;",
            if (i > 1)
              actionButton(paste0("up_outcome_", i), "\u25b2",
                class = "btn btn-xs btn-default", style = "padding:1px 6px;")
            else
              tags$span(style = "display:inline-block;width:28px;"),
            if (i < n)
              actionButton(paste0("dn_outcome_", i), "\u25bc",
                class = "btn btn-xs btn-default", style = "padding:1px 6px;")
            else
              tags$span(style = "display:inline-block;width:28px;")
          )
        ),
        column(2, actionButton(paste0("rm_outcome_", i), "Remove",
                               class = "btn btn-xs btn-danger"))
      )
    }))
    }, error = function(e) NULL)
  })

  observe({
    lapply(seq_along(protocol$outcomes), function(i) {
      if (i > 1)
        observeEvent(input[[paste0("up_outcome_", i)]], {
          oc <- protocol$outcomes
          oc[c(i-1, i)] <- oc[c(i, i-1)]
          protocol$outcomes <- oc
        }, ignoreInit = TRUE, once = TRUE)
      if (i < length(protocol$outcomes))
        observeEvent(input[[paste0("dn_outcome_", i)]], {
          oc <- protocol$outcomes
          oc[c(i, i+1)] <- oc[c(i+1, i)]
          protocol$outcomes <- oc
        }, ignoreInit = TRUE, once = TRUE)
    })
  })

  output$outcome_alerts <- renderUI({
    n_primary <- sum(sapply(protocol$outcomes, function(o) isTRUE(o$is_primary)))
    if (n_primary > 3)
      div(class = "alert alert-warning", tags$strong("Recommendation:"),
        " More than 3 primary outcomes is not recommended.")
    else if (length(protocol$outcomes) == 0)
      div(class = "alert alert-warning", "Add at least one outcome.")
    else
      div(class = "alert alert-success", paste0(length(protocol$outcomes),
        " outcome(s) added. \u2713"))
  })

  observe({
    lapply(seq_along(protocol$outcomes), function(i) {
      observeEvent(input[[paste0("rm_outcome_", i)]], {
        protocol$outcomes <- protocol$outcomes[-i]
      }, ignoreInit = TRUE, once = TRUE)
    })
  })

  # Effect measure UI ────────────────────────────────────────────────────────────
  output$effect_measure_ui <- renderUI({
    outcomes   <- protocol$outcomes
    has_dichot <- any(sapply(outcomes, function(o) identical(as.character(o$type %||% ""), "dichotomous")))
    has_cont   <- any(sapply(outcomes, function(o) identical(as.character(o$type %||% ""), "continuous")))
    if (length(outcomes) == 0)
      return(div(class = "alert alert-warning",
        "Add outcomes in the Outcomes section first."))
    tagList(
      if (has_dichot)
        radioButtons("effect_measure_dichot",
          "Effect measure for dichotomous outcomes",
          choices  = c("Odds Ratio (OR)" = "OR", "Risk Ratio (RR)" = "RR"),
          selected = isolate(protocol$effect_measure_dichot), inline = TRUE),
      if (has_cont)
        checkboxGroupInput("effect_measure_cont",
          "Effect measure for continuous outcomes",
          choices  = c("Standardised Mean Difference (SMD)" = "SMD",
                       "Mean Difference (MD \u2014 same scale)" = "MD"),
          selected = isolate(protocol$effect_measure_cont)),
      if (has_dichot)
        div(class = "alert alert-info",
          "Effects will also be expressed as CER and EER for clinical interpretability.")
    )
  })

  output$rare_event_ui <- renderUI({
    if (identical(input$model_type %||% "random", "common"))
      div(class = "alert alert-warning",
        tags$strong("Common-effect model selected."),
        " Appropriate only when rare events are expected. See ",
        tags$a("Efthimiou, Evid Based Ment Health 2018",
               href = "https://doi.org/10.1136/eb-2018-102911", target = "_blank"), ".")
  })

  # Sensitivity: all choices (defaults + custom) ────────────────────────────────
  output$sensitivity_all_ui <- renderUI({
    custom_items <- protocol$sensitivity_custom
    custom_choices <- if (length(custom_items) > 0)
      setNames(sapply(custom_items, function(sc) sc$id),
               sapply(custom_items, function(sc) sc$label))
    else c()
    all_choices <- c(
      setNames(sapply(SENSITIVITY_DEFAULTS, function(s) s$id),
               sapply(SENSITIVITY_DEFAULTS, function(s) s$label)),
      custom_choices
    )
    checkboxGroupInput("sensitivity_selected", NULL,
      choices = all_choices,
      selected = protocol$sensitivity_selected)
  })

  observeEvent(input$btn_add_sens_custom, {
    v <- trimws(input$sens_custom_new %||% "")
    if (nchar(v) > 0) {
      idx <- length(protocol$sensitivity_custom) + 1
      new_id <- paste0("sc_", idx)
      protocol$sensitivity_custom <- c(protocol$sensitivity_custom,
                                        list(list(id = new_id, label = v)))
      protocol$sensitivity_selected <- c(isolate(input$sensitivity_selected %||% c()), new_id)
      updateTextInput(session, "sens_custom_new", value = "")
    }
  })

  # Sensitivity details ──────────────────────────────────────────────────────────
  output$sensitivity_details_ui <- renderUI({
    sel <- input$sensitivity_selected %||% c()
    if (length(sel) == 0) return(NULL)
    default_ui <- lapply(SENSITIVITY_DEFAULTS, function(s) {
      if (!s$id %in% sel) return(NULL)
      stored <- isolate(protocol$sensitivity_details[[s$id]] %||% "")
      div(style = "margin-left:20px;margin-bottom:8px;",
        textAreaInput(paste0("sens_detail_", s$id),
          paste0("Details: ", s$label),
          value = stored, placeholder = s$ph,
          rows = 2, width = "100%")
      )
    })
    custom_ui <- lapply(protocol$sensitivity_custom, function(sc) {
      if (!sc$id %in% sel) return(NULL)
      stored <- isolate(protocol$sensitivity_details[[sc$id]] %||% "")
      div(style = "margin-left:20px;margin-bottom:8px;",
        textAreaInput(paste0("sens_detail_", sc$id),
          paste0("Details: ", sc$label),
          value = stored, placeholder = "Additional details (optional)...",
          rows = 2, width = "100%")
      )
    })
    tagList(c(default_ui, custom_ui))
  })

  # Subgroup: renderUI including custom items ────────────────────────────────────
  make_subgroup_ui <- function(input_id, defaults, custom_reactive, selected_reactive) {
    renderUI({
      custom_vals <- unlist(custom_reactive() %||% list())
      all_choices <- c(defaults, custom_vals)
      checkboxGroupInput(input_id, NULL,
        choices  = all_choices,
        selected = selected_reactive())
    })
  }

  output$subgroup_pop_ui   <- make_subgroup_ui("subgroup_pop",   SUBGROUP_POP,
    reactive(protocol$subgroup_pop_custom),   reactive(protocol$subgroup_pop))
  output$subgroup_int_ui   <- make_subgroup_ui("subgroup_int",   SUBGROUP_INT,
    reactive(protocol$subgroup_int_custom),   reactive(protocol$subgroup_int))
  output$subgroup_study_ui <- make_subgroup_ui("subgroup_study", SUBGROUP_STUDY,
    reactive(protocol$subgroup_study_custom), reactive(protocol$subgroup_study))

  make_subgroup_details_ui <- function(cat_prefix, input_id) {
    renderUI({
      sel <- input[[input_id]] %||% c()
      if (length(sel) == 0) return(NULL)
      tagList(lapply(sel, function(item) {
        safe_id <- paste0("sub_detail_", cat_prefix, "_", gsub("[^a-zA-Z0-9]", "_", item))
        stored <- isolate(protocol$subgroup_details[[safe_id]] %||% "")
        div(style = "margin-left:20px;margin-bottom:8px;",
          textAreaInput(safe_id, paste0("Details: ", item),
            value = stored,
            placeholder = "e.g., rationale, planned statistical approach...",
            rows = 2, width = "100%"))
      }))
    })
  }

  output$subgroup_pop_details_ui   <- make_subgroup_details_ui("pop",   "subgroup_pop")
  output$subgroup_int_details_ui   <- make_subgroup_details_ui("int",   "subgroup_int")
  output$subgroup_study_details_ui <- make_subgroup_details_ui("study", "subgroup_study")

  observeEvent(input$btn_add_subgroup_pop, {
    v <- trimws(input$subgroup_pop_new %||% "")
    if (nchar(v) > 0) {
      protocol$subgroup_pop_custom <- c(protocol$subgroup_pop_custom, list(v))
      protocol$subgroup_pop <- c(isolate(input$subgroup_pop %||% c()), v)
      updateTextInput(session, "subgroup_pop_new", value = "")
    }
  })
  observeEvent(input$btn_add_subgroup_int, {
    v <- trimws(input$subgroup_int_new %||% "")
    if (nchar(v) > 0) {
      protocol$subgroup_int_custom <- c(protocol$subgroup_int_custom, list(v))
      protocol$subgroup_int <- c(isolate(input$subgroup_int %||% c()), v)
      updateTextInput(session, "subgroup_int_new", value = "")
    }
  })
  observeEvent(input$btn_add_subgroup_study, {
    v <- trimws(input$subgroup_study_new %||% "")
    if (nchar(v) > 0) {
      protocol$subgroup_study_custom <- c(protocol$subgroup_study_custom, list(v))
      protocol$subgroup_study <- c(isolate(input$subgroup_study %||% c()), v)
      updateTextInput(session, "subgroup_study_new", value = "")
    }
  })

  # ════════════════════════════════════════════════════════════════════════════════
  # Step 5 — Other Information  (PRISMA-P Items 2, 4, 5a-5c)
  # ════════════════════════════════════════════════════════════════════════════════

  step5_ui <- function() {
    tagList(
      h3("Step 5: Other Information"),

      h4("Registration", tags$small(" (PRISMA-P Item 2)", style = "color:#888;")),
      wellPanel(
        fluidRow(
          column(6, radioButtons("reg_registry", "Registry",
            choices  = c("PROSPERO" = "PROSPERO", "OSF" = "OSF", "Other" = "Other"),
            selected = isolate(protocol$reg_registry), inline = TRUE)),
          column(6, uiOutput("reg_other_name_ui"))
        ),
        checkboxInput("reg_pending",
          "Registration number not yet available (pending)",
          value = isolate(protocol$reg_pending)),
        uiOutput("reg_number_ui")
      ),

      h4("Amendments", tags$small(" (PRISMA-P Item 4)", style = "color:#888;")),
      wellPanel(
        p(style = "color:#888;font-size:0.85em;",
          "Pre-filled with standard text. Edit as needed."),
        textAreaInput("amendments_plan", NULL,
          value = isolate({
            v <- protocol$amendments_plan
            if (nchar(trimws(v)) > 0) v else paste0(
              "If the protocol requires amendment, the changes will be documented and ",
              "reported transparently in the final publication, with explanations for ",
              "each modification.")
          }),
          rows = 3, width = "100%")
      ),

      h4("Funding and Support", tags$small(" (PRISMA-P Items 5a\u20135c)", style = "color:#888;")),
      wellPanel(
        textInput("support_source",
          "Sources of financial or other support",
          value = isolate(protocol$support_source),
          placeholder = "Leave blank for 'None'", width = "100%"),
        uiOutput("support_role_ui")
      ),

      h4("Author Contributions", tags$small(" (PRISMA-P Item 3b)", style = "color:#888;")),
      uiOutput("contributions_section_ui")
    )
  }

  output$reg_other_name_ui <- renderUI({
    if (identical(input$reg_registry %||% "PROSPERO", "Other"))
      textInput("reg_other_name", "Registry name",
        value = isolate(protocol$reg_other_name), placeholder = "e.g., INPLASY")
  })

  output$reg_number_ui <- renderUI({
    if (!isTRUE(input$reg_pending %||% TRUE))
      textInput("reg_number", "Registration number",
        value = isolate(protocol$reg_number),
        placeholder = "e.g., CRD42025000000", width = "100%")
    else
      p(em("Registration number will be added after registration is complete."),
        style = "color:#888;")
  })

  output$support_role_ui <- renderUI({
    src <- trimws(input$support_source %||% "")
    if (nchar(src) > 0)
      textAreaInput("support_role",
        "Role of funder(s)/sponsor(s) in this review",
        value = isolate(protocol$support_role),
        placeholder = paste0("Default: The funder(s) had no role in study design, ",
                             "data collection, analysis, interpretation, or writing."),
        rows = 2, width = "100%")
    else
      p(em("No funding sources declared. Default: Not applicable."),
        style = "color:#888;")
  })

  # ════════════════════════════════════════════════════════════════════════════════
  # Step 6 — Preview (rendered Markdown)
  # ════════════════════════════════════════════════════════════════════════════════

  step6_ui <- function() {
    tagList(
      h3("Step 6: Protocol Preview"),
      p("Rendered preview of your protocol draft. Go back to any step to make changes."),
      div(class = "alert alert-warning",
        tags$strong("Draft notice: "),
        "This is an auto-generated draft. Please review carefully and add citations to ",
        "the Introduction. Content responsibility rests with the authors."),
      div(style = "background:#fff;border:1px solid #dde;border-radius:6px;padding:20px;
                  line-height:1.8;",
        uiOutput("protocol_preview_ui")
      )
    )
  }

  output$protocol_preview_ui <- renderUI({
    md_text <- generate_protocol_md(protocol)
    render_md(md_text)
  })

  # ════════════════════════════════════════════════════════════════════════════════
  # Step 7 — Export
  # ════════════════════════════════════════════════════════════════════════════════

  step7_ui <- function() {
    has_pandoc <- tryCatch(
      requireNamespace("rmarkdown", quietly = TRUE) && rmarkdown::pandoc_available(),
      error = function(e) FALSE)
    tagList(
      h3("Step 7: Export"),
      div(class = "alert alert-success",
        tags$strong("All set!"), " Download your protocol files below."),
      wellPanel(
        h4("Download all files (ZIP)"),
        p("Includes: ", tags$code("protocol.md"), " + ", tags$code("protocol.json"),
          if (has_pandoc) tagList(" + ", tags$code("protocol.docx")) else NULL),
        downloadButton("dl_all", "Download protocol_bundle.zip",
                       class = "btn btn-primary btn-lg")
      ),
      wellPanel(
        h4("Individual downloads"),
        tags$div(style = "display:flex;gap:10px;flex-wrap:wrap;",
          downloadButton("dl_markdown", "protocol.md",   class = "btn btn-default"),
          downloadButton("dl_json",     "protocol.json", class = "btn btn-default"),
          if (has_pandoc)
            downloadButton("dl_docx", "protocol.docx", class = "btn btn-default")
          else
            p(em("Word (.docx) requires rmarkdown + pandoc."),
              style = "color:#888;font-size:0.85em;margin-top:8px;")
        )
      ),
      wellPanel(style = "background:#fffbe6;border-color:#f0c040;",
        h4("Citations"),
        p(tags$strong("Please cite PRISMA-P when publishing your protocol:")),
        p(PRISMA_P_CITATION),
        p(tags$strong("Please also cite this tool:")),
        p(APP_CITATION)
      )
    )
  }

  # Download handlers ────────────────────────────────────────────────────────────

  build_json_list <- function() {
    list(
      p = protocol$p, i = protocol$i, c = protocol$c,
      o = protocol$o, t = protocol$t,
      is_update = protocol$is_update,
      research_question = protocol$research_question,
      existing_reviews_checked = protocol$existing_reviews_checked,
      authors = protocol$authors,
      guarantor_idx = protocol$guarantor_idx,
      rationale_condition = protocol$rationale_condition,
      rationale_gap       = protocol$rationale_gap,
      objectives_text     = protocol$objectives_text,
      design_cluster_rct   = protocol$design_cluster_rct,
      design_crossover_rct = protocol$design_crossover_rct,
      cluster_rct_note     = protocol$cluster_rct_note,
      crossover_rct_note   = protocol$crossover_rct_note,
      eligib_p_detail = protocol$eligib_p_detail,
      eligib_i_detail = protocol$eligib_i_detail,
      eligib_c_detail = protocol$eligib_c_detail,
      databases = protocol$databases, db_other = protocol$db_other,
      sleepi_text = protocol$sleepi_text,
      registries = protocol$registries, reg_other_text = protocol$reg_other_text,
      grey_lit   = protocol$grey_lit,  grey_lit_other  = protocol$grey_lit_other,
      search_index_terms   = protocol$search_index_terms,
      search_no_outcomes   = protocol$search_no_outcomes,
      search_no_not        = protocol$search_no_not,
      search_rct_filter    = protocol$search_rct_filter,
      search_strategy_text = protocol$search_strategy_text,
      contact_authors      = protocol$contact_authors,
      study_records_data_mgmt  = protocol$study_records_data_mgmt,
      study_records_selection  = protocol$study_records_selection,
      study_records_extraction = protocol$study_records_extraction,
      outcomes = protocol$outcomes,
      effect_measure_dichot = protocol$effect_measure_dichot,
      effect_measure_cont   = protocol$effect_measure_cont,
      synthesis_criteria_text = protocol$synthesis_criteria_text,
      model_type = protocol$model_type, rare_event = protocol$rare_event,
      sensitivity_selected = protocol$sensitivity_selected,
      sensitivity_details  = protocol$sensitivity_details,
      other_analyses       = protocol$other_analyses,
      subgroup_pop         = protocol$subgroup_pop,
      subgroup_pop_custom  = protocol$subgroup_pop_custom,
      subgroup_int         = protocol$subgroup_int,
      subgroup_int_custom  = protocol$subgroup_int_custom,
      subgroup_study       = protocol$subgroup_study,
      subgroup_study_custom= protocol$subgroup_study_custom,
      metabias_text = protocol$metabias_text,
      grade_text    = protocol$grade_text,
      reg_registry  = protocol$reg_registry,
      reg_number    = protocol$reg_number,
      reg_pending   = protocol$reg_pending,
      reg_other_name= protocol$reg_other_name,
      amendments_plan = protocol$amendments_plan,
      support_source  = protocol$support_source,
      support_role    = protocol$support_role,
      other_info_confirmed = protocol$other_info_confirmed
    )
  }

  output$dl_markdown <- downloadHandler(
    filename = "protocol.md",
    content  = function(file) writeLines(generate_protocol_md(protocol), file)
  )

  output$dl_json <- downloadHandler(
    filename = "protocol.json",
    content  = function(file)
      writeLines(jsonlite::toJSON(build_json_list(), auto_unbox = TRUE, pretty = TRUE), file)
  )

  output$dl_docx <- downloadHandler(
    filename = "protocol.docx",
    content  = function(file) {
      tmp_md <- tempfile(fileext = ".md")
      writeLines(generate_protocol_md(protocol), tmp_md)
      rmarkdown::render(tmp_md, output_format = "word_document",
                        output_file = file, quiet = TRUE)
    }
  )

  output$dl_all <- downloadHandler(
    filename = "protocol_bundle.zip",
    content  = function(file) {
      tmpdir <- tempfile()
      dir.create(tmpdir)
      md_path   <- file.path(tmpdir, "protocol.md")
      json_path <- file.path(tmpdir, "protocol.json")
      writeLines(generate_protocol_md(protocol), md_path)
      writeLines(jsonlite::toJSON(build_json_list(), auto_unbox = TRUE, pretty = TRUE),
                 json_path)
      files <- c("protocol.md", "protocol.json")
      has_pandoc <- tryCatch(
        requireNamespace("rmarkdown", quietly = TRUE) && rmarkdown::pandoc_available(),
        error = function(e) FALSE)
      if (has_pandoc) {
        tryCatch({
          rmarkdown::render(md_path, output_format = "word_document",
                            output_file = "protocol.docx", output_dir = tmpdir, quiet = TRUE)
          files <- c(files, "protocol.docx")
        }, error = function(e) NULL)
      }
      old_wd <- getwd(); setwd(tmpdir)
      zip(zipfile = file, files = files)
      setwd(old_wd)
    }
  )

}  # end server

# ── generate_protocol_md ─────────────────────────────────────────────────────────

generate_protocol_md <- function(p) {
  pv <- p$p %||% ""; iv <- p$i %||% ""; cv <- p$c %||% ""; ov <- p$o %||% ""; tv <- p$t %||% ""
  pd <- if (nchar(pv) == 0) "[Participants]" else pv
  id <- if (nchar(iv) == 0) "[Intervention]" else iv
  cd <- if (nchar(cv) == 0) "[Comparator]"   else cv
  od <- if (nchar(ov) == 0) "[Outcomes]"     else ov

  is_upd   <- isTRUE(p$is_update)
  title_end <- if (is_upd) "an updated systematic review and meta-analysis"
               else        "a protocol for a systematic review and meta-analysis"
  title    <- glue("Effect of {id} for {pd} compared with {cd}: {title_end}")

  # Research question
  rq_stored <- trimws(p$research_question %||% "")
  review_q  <- if (nchar(rq_stored) > 0) rq_stored
               else glue("What is the effect of {id} for {pd} on {od} compared with {cd}?")

  # ── Authors ──
  authors       <- p$authors       %||% list()
  guarantor_idx <- p$guarantor_idx %||% 0

  author_text <- if (length(authors) == 0) "_No authors listed._" else
    paste(sapply(seq_along(authors), function(i) {
      a    <- authors[[i]]
      line <- paste0(i, ". **", a$name, "**")
      if (nchar(a$affiliation %||% "") > 0) line <- paste0(line, ", ", a$affiliation)
      if (nchar(a$email %||% "") > 0)       line <- paste0(line, " (", a$email, ")")
      if (isTRUE(a$is_corresp)) {
        line <- paste0(line, " \\[corresponding\\]")
        if (nchar(a$address %||% "") > 0)
          line <- paste0(line, "  \n   Address: ", a$address)
      }
      line
    }), collapse = "\n")

  contrib_text <- if (length(authors) == 0) "_No contributions recorded._" else {
    ct_lines <- sapply(CONTRIB_TYPES, function(ct) {
      who <- Filter(Negate(is.na), sapply(authors, function(a) {
        if (ct %in% (a$contributions %||% c())) a$name else NA }))
      if (length(who) == 0) return(NULL)
      paste0("**", ct, ":** ", paste(who, collapse = ", "))
    })
    ct_lines <- ct_lines[!sapply(ct_lines, is.null)]
    guar <- if (guarantor_idx > 0 && guarantor_idx <= length(authors))
      paste0("**Guarantor:** ", authors[[guarantor_idx]]$name)
    else "**Guarantor:** _[not designated]_"
    paste(c(ct_lines, guar), collapse = "\n\n")
  }

  # ── Introduction ──
  rat_cond <- p$rationale_condition %||% ""
  rat_gap  <- p$rationale_gap       %||% ""
  # backward compat
  if (nchar(trimws(rat_cond)) == 0 && nchar(trimws(p$rationale %||% "")) > 0) {
    rat_cond <- p$rationale
  }
  rat_cond_text <- if (nchar(trimws(rat_cond)) == 0) "_[To be completed]_" else rat_cond
  rat_gap_text  <- if (nchar(trimws(rat_gap))  == 0) "_[To be completed]_" else rat_gap
  upd_note_text <- trimws(p$rationale_update %||% "")
  upd_note <- if (!is_upd) ""
              else if (nchar(upd_note_text) > 0) paste0("\n\n**Why an update is needed:** ", upd_note_text)
              else "\n\n_[Describe why an update is needed — see Garner et al. BMJ 2016.]_"

  obj_text <- trimws(p$objectives_text %||% "")
  if (nchar(obj_text) == 0)
    obj_text <- glue("In this study, we will conduct a systematic review and meta-analyse of the ",
                     "efficacy and acceptability of {id} in {pd} compared with {cd} on ",
                     "outcomes including {od}.")

  # ── Eligibility ──
  cluster_note  <- trimws(p$cluster_rct_note %||% "The intracluster correlation coefficient (ICC) will be accounted for in the analysis.")
  cluster_txt   <- if (identical(p$design_cluster_rct %||% "include", "include"))
    paste0("Cluster RCTs will be included; ", tolower(substring(cluster_note, 1, 1)), substring(cluster_note, 2))
  else "Cluster RCTs will be excluded."
  crossover_note <- trimws(p$crossover_rct_note %||% "Only data from the first phase will be used to avoid the carryover effect.")
  crossover_txt <- if (identical(p$design_crossover_rct %||% "include", "include"))
    paste0("Crossover RCTs will be included; ", tolower(substring(crossover_note, 1, 1)), substring(crossover_note, 2))
  else "Crossover RCTs will be excluded."
  p_detail <- if (nchar(p$eligib_p_detail %||% "") > 0)
    paste0("\n\n**Eligibility criteria:** ", p$eligib_p_detail) else ""
  i_detail <- if (nchar(p$eligib_i_detail %||% "") > 0)
    paste0("\n\n**Intervention details:** ", p$eligib_i_detail) else ""
  c_detail <- if (nchar(p$eligib_c_detail %||% "") > 0)
    paste0("\n\n**Comparator details:** ", p$eligib_c_detail) else ""

  # ── Information Sources ──
  use_sleepi <- "SLEEPI" %in% (p$databases %||% c())
  dbs <- setdiff(p$databases %||% c(), "SLEEPI")
  db_other_items <- if (nchar(trimws(p$db_other %||% "")) > 0)
    trimws(strsplit(p$db_other, ",")[[1]]) else c()
  all_dbs <- c(dbs, db_other_items)
  sleepi_body <- trimws(p$sleepi_text %||% SLEEPI_TEXT_DEFAULT)
  db_text <- if (use_sleepi) sleepi_body
    else if (length(all_dbs) == 0) "_No databases selected._"
    else paste0("The following electronic databases will be searched: ",
                paste(all_dbs, collapse = ", "), ".")

  regs <- c(p$registries %||% c())
  if (nchar(trimws(p$reg_other_text %||% "")) > 0)
    regs <- c(regs, trimws(strsplit(p$reg_other_text, ",")[[1]]))
  reg_sent <- if (length(regs) > 0)
    paste0("\n\nTrial registries: ", paste(regs, collapse = ", "), ".") else ""

  grey <- c(p$grey_lit %||% c())
  if (nchar(trimws(p$grey_lit_other %||% "")) > 0)
    grey <- c(grey, trimws(strsplit(p$grey_lit_other, ",")[[1]]))
  grey_sent <- if (length(grey) > 0)
    paste0("\n\nGrey literature sources: ", paste(grey, collapse = ", "), ".") else ""

  # ── Search strategy ──
  ss_text <- trimws(p$search_strategy_text %||% "")
  ss_body <- if (use_sleepi) ""
    else if (nchar(ss_text) > 0)
      paste0("\n\n> **Example search strategy:**\n>\n",
             paste(paste0("> ", strsplit(ss_text, "\n")[[1]]), collapse = "\n"))
    else ""

  # ── Study Records ──
  dm_text  <- p$study_records_data_mgmt  %||% DEFAULT_DATA_MGMT
  sel_text <- p$study_records_selection  %||% DEFAULT_SELECTION
  ext_text <- p$study_records_extraction %||% DEFAULT_EXTRACTION
  contact_txt <- if (isTRUE(p$contact_authors))
    " Corresponding authors will be contacted to request missing or unclear data." else ""

  # ── Outcomes ──
  outcomes <- p$outcomes %||% list()
  prim <- Filter(function(o) isTRUE(o$is_primary),  outcomes)
  sec  <- Filter(function(o) !isTRUE(o$is_primary), outcomes)

  fmt_outcome <- function(o, priority_note = NULL) {
    o_domain <- as.character(o$domain %||% "")
    o_name   <- as.character(o$name   %||% "")
    o_type   <- as.character(o$type   %||% "")
    s <- paste0("- **", o_domain, "**")
    if (nchar(o_name) > 0) {
      measures <- trimws(strsplit(o_name, ",")[[1]])
      if (length(measures) > 1) {
        meas_str <- paste0(measures[1], " (priority)",
                           if (length(measures) > 1)
                             paste0("; also: ", paste(measures[-1], collapse = ", ")))
        s <- paste0(s, ": ", meas_str)
      } else {
        s <- paste0(s, ": ", o_name)
      }
    }
    s <- paste0(s, " [", o_type, "]")
    if (!is.null(priority_note)) s <- paste0(s, " ", priority_note)
    s
  }
  prim_text <- if (length(prim) == 0) "_[No primary outcomes defined]_"
               else paste(mapply(fmt_outcome, prim,
                                 lapply(seq_along(prim), function(i)
                                   if (i == 1) "" else NULL)),
                          collapse = "\n")
  sec_text  <- if (length(sec)  == 0) "_[No secondary outcomes defined]_"
               else paste(sapply(sec, fmt_outcome), collapse = "\n")

  t_line <- if (nchar(tv) > 0) paste0("**Time points assessed:** ", tv, "\n\n") else ""

  # ── Risk of bias ──
  rob_outcomes <- if (length(prim) > 0)
    paste(sapply(prim, function(o) as.character(o$domain %||% "")), collapse = ", ")
  else "all pre-specified outcomes"

  # ── Data synthesis ──
  has_dichot <- any(sapply(outcomes, function(o) identical(as.character(o$type %||% ""), "dichotomous")))
  has_cont   <- any(sapply(outcomes, function(o) identical(as.character(o$type %||% ""), "continuous")))
  effect_text <- ""
  if (has_dichot) effect_text <- paste0(effect_text,
    "For dichotomous outcomes, effects will be expressed as ",
    p$effect_measure_dichot %||% "OR",
    " with 95% confidence intervals. Effects will also be expressed as control event rate (CER) ",
    "and experimental event rate (EER) for clinical interpretability (Heimke et al., ",
    "BMJ Ment Health 2024).\n\n")
  if (has_cont) {
    em_cont <- p$effect_measure_cont %||% c("SMD")
    if (length(em_cont) == 0) em_cont <- c("SMD")
    em_cont_str <- paste(em_cont, collapse = " and ")
    effect_text <- paste0(effect_text,
      "For continuous outcomes, effects will be expressed as ",
      em_cont_str,
      " with 95% confidence intervals.\n\n")
  }
  if (nchar(effect_text) == 0) effect_text <- "_[Add outcomes to generate]_\n\n"

  synthesis_criteria <- trimws(p$synthesis_criteria_text %||%
    "Quantitative synthesis will be conducted if at least two studies report comparable outcomes with similar populations and interventions. Otherwise, narrative synthesis will be performed.")
  if (nchar(synthesis_criteria) == 0)
    synthesis_criteria <- "_[To be completed]_"

  model_txt <- if (identical(p$model_type %||% "random", "random"))
    "Given the expected clinical and methodological heterogeneity, we will use a random-effects model. Heterogeneity will be assessed by visual inspection of the forest plot and the prediction interval."
  else
    "A common-effect model will be used, as rare events are expected."

  # Sensitivity
  sens_sel  <- p$sensitivity_selected %||% c()
  sens_details <- p$sensitivity_details %||% list()
  sens_lines <- lapply(SENSITIVITY_DEFAULTS, function(s) {
    if (!s$id %in% sens_sel) return(NULL)
    det <- trimws(sens_details[[s$id]] %||% "")
    line <- paste0("- ", s$label)
    if (nchar(det) > 0) line <- paste0(line, ": ", det)
    line
  })
  sens_lines <- sens_lines[!sapply(sens_lines, is.null)]

  sens_custom_items <- p$sensitivity_custom %||% list()
  custom_sens_lines <- Filter(Negate(is.null), lapply(sens_custom_items, function(sc) {
    if (!sc$id %in% sens_sel) return(NULL)
    det <- trimws(sens_details[[sc$id]] %||% "")
    line <- paste0("- ", sc$label)
    if (nchar(det) > 0) line <- paste0(line, ": ", det)
    line
  }))
  other_anals <- p$other_analyses %||% list()
  sens_text <- if (length(sens_lines) > 0 || length(custom_sens_lines) > 0 || length(other_anals) > 0) {
    parts <- c()
    if (length(sens_lines) > 0)
      parts <- c(parts, paste(unlist(sens_lines), collapse = "\n"))
    if (length(custom_sens_lines) > 0)
      parts <- c(parts, paste(unlist(custom_sens_lines), collapse = "\n"))
    if (length(other_anals) > 0) {
      oa_lines <- sapply(other_anals, function(oa) {
        line <- paste0("- ", oa$name)
        if (nchar(oa$detail %||% "") > 0) line <- paste0(line, ": ", oa$detail)
        line
      })
      parts <- c(parts, paste(oa_lines, collapse = "\n"))
    }
    paste0("The following sensitivity analyses are pre-specified:\n\n",
           paste(parts, collapse = "\n"))
  } else "_[No sensitivity analyses specified]_"

  # Subgroup
  sg_sections <- list()
  sg_details <- p$subgroup_details %||% list()
  fmt_sub_item <- function(item, cat_prefix) {
    sid <- paste0("sub_detail_", cat_prefix, "_", gsub("[^a-zA-Z0-9]", "_", item))
    det <- trimws(sg_details[[sid]] %||% "")
    if (nchar(det) > 0) paste0("- ", item, ": ", det) else paste0("- ", item)
  }
  pop_items   <- unique(c(p$subgroup_pop   %||% c(), unlist(p$subgroup_pop_custom   %||% list())))
  int_items   <- unique(c(p$subgroup_int   %||% c(), unlist(p$subgroup_int_custom   %||% list())))
  study_items <- unique(c(p$subgroup_study %||% c(), unlist(p$subgroup_study_custom %||% list())))
  if (length(pop_items)   > 0) sg_sections[["Population characteristics"]]   <-
    sapply(pop_items,   function(i) fmt_sub_item(i, "pop"))
  if (length(int_items)   > 0) sg_sections[["Intervention characteristics"]] <-
    sapply(int_items,   function(i) fmt_sub_item(i, "int"))
  if (length(study_items) > 0) sg_sections[["Study characteristics"]]        <-
    sapply(study_items, function(i) fmt_sub_item(i, "study"))

  subs_text <- if (length(sg_sections) == 0) "_[No subgroup analyses specified]_" else {
    paste0("Subgroup analyses are planned for:\n\n",
           paste(sapply(names(sg_sections), function(cat) {
             items <- sg_sections[[cat]]
             paste0("**", cat, ":**\n\n", paste(items, collapse = "\n"))
           }), collapse = "\n\n"))
  }

  # ── Search strategy section text ──
  search_strategy_section <- if (use_sleepi) {
    paste0(sleepi_body, "\n\n")
  } else {
    base <- paste0(
      "The search strategy will use index terms (MeSH/Emtree) combined with free-text words ",
      "for both participants (P) and intervention (I). Outcomes will not be included in the ",
      "search string. A validated RCT filter will be used. The full search strategy for at ",
      "least one database will be appended to this protocol.")
    if (nchar(ss_text) > 0)
      paste0(base, "\n\n", ss_body, "\n\n")
    else
      paste0(base, "\n\n")
  }

  # ── Information Sources & Search Strategy combined section ──
  SLEEPI_COMBINED_TEXT <- paste0(
    "We will use the Systematic Living Evidence Evaluation of Psychotherapies for Insomnia ",
    "(SLEEPI) database, which is based on regularly updated searches on MEDLINE, Embase, ",
    "PsycINFO, and Cochrane CENTRAL. We focused on peer-reviewed English-language studies to ",
    "ensure methodological quality and feasibility of accurate assessment. Conference abstracts, ",
    "dissertations, preprints and results posted only on registries were not included. These ",
    "decisions were made in consultation with the METAPSY project ",
    "([https://www.metapsy.org/](https://www.metapsy.org/)), which is building living systematic ",
    "reviews covering a broad range of psychotherapies across an entire research domain. Full ",
    "details of the search methods including the search strings are available at ",
    "[https://osf.io/c82xu/](https://osf.io/c82xu/).")
  info_search_section <- if (use_sleepi) {
    paste0("## Information Sources and Search Strategy\n\n", SLEEPI_COMBINED_TEXT, "\n\n")
  } else {
    paste0("## Information Sources\n\n", db_text, reg_sent, grey_sent, "\n\n",
           "## Search Strategy\n\n", search_strategy_section)
  }

  # Meta-bias & GRADE
  mb_text <- if (nchar(trimws(p$metabias_text %||% "")) > 0) p$metabias_text
             else DEFAULT_METABIAS
  gr_text <- if (nchar(trimws(p$grade_text %||% "")) > 0) p$grade_text
             else DEFAULT_GRADE

  # ── Registration ──
  reg_name <- if (identical(p$reg_registry %||% "PROSPERO", "Other"))
    p$reg_other_name %||% "[registry name]"
  else p$reg_registry %||% "PROSPERO"
  reg_num_text <- if (isTRUE(p$reg_pending %||% TRUE)) " (registration number pending)"
    else if (nchar(p$reg_number %||% "") > 0) paste0(": ", p$reg_number)
    else ""
  reg_text <- paste0("This protocol will be prospectively registered in ", reg_name, reg_num_text, ".")

  # ── Support ──
  support_src <- trimws(p$support_source %||% "")
  support_text <- if (nchar(support_src) == 0) {
    "**Sources of support:** None.\n\n**Role of funder:** Not applicable."
  } else {
    role <- trimws(p$support_role %||% "")
    role_text <- if (nchar(role) == 0)
      "The funder(s) had no role in study design, data collection, analysis, interpretation, or writing."
    else role
    paste0("**Sources of support:** ", support_src, "\n\n**Role of funder:** ", role_text)
  }

  # ── Amendments ──
  amend_default <- paste0("If the protocol requires amendment, the changes will be ",
    "documented and reported transparently in the final publication, with explanations ",
    "for each modification.")
  amend_text <- if (nchar(trimws(p$amendments_plan %||% "")) > 0) p$amendments_plan
                else amend_default

  # ── References: collect all and sort ABC ──
  ref_list <- c(
    paste0("- ", PRISMA_P_CITATION),
    paste0("- ", PRISMA_2020_CITATION),
    paste0("- ", ROB2_CITATION),
    if (has_dichot) paste0("- ", HEIMKE_CITATION) else NULL,
    if (is_upd)     paste0("- ", GARNER_2016_CITATION) else NULL,
    paste0("- ", APP_CITATION)
  )
  ref_section <- paste(sort(ref_list), collapse = "\n\n")

  # ── Assemble ──
  glue(
    "---\n",
    "note: >\n",
    "  このプロトコルは '{app_cit}' で作成されたプロトコルのドラフトです。\n",
    "  内容に関する責任はAuthor自身にあります。\n",
    "  Introductionに適宜引用文献を追加・補足してください。\n",
    "prisma_p_ref: \"{prisma_cit}\"\n",
    "---\n\n",
    "# {title}\n\n",
    "---\n\n",
    "# Authors\n\n{author_text}\n\n",
    "---\n\n",
    "# Review Question\n\n{review_q}\n\n",
    "---\n\n",
    "# Introduction\n\n",
    "## Rationale\n\n",
    "### Why the condition/intervention matters\n\n{rat_cond_text}{upd_note}\n\n",
    "### Evidence gap\n\n{rat_gap_text}\n\n",
    "## Objectives\n\n{obj_text}\n\n",
    "---\n\n",
    "# Methods\n\n",
    "This review follows the Preferred Reporting Items for Systematic Reviews and Meta-Analyses ",
    "(PRISMA) 2020 guidelines (Page et al., 2021). This protocol was prepared in accordance with ",
    "the PRISMA-P 2015 statement (Moher et al., 2015).\n\n",
    "## Eligibility Criteria\n\n",
    "### Study design\n\n",
    "Randomised controlled trials (RCTs) will be included. ",
    "{cluster_txt} {crossover_txt}\n\n",
    "### Participants\n\n",
    "**Population:** {pd}{p_detail}\n\n",
    "### Interventions and Comparators\n\n",
    "**Intervention:** {id}{i_detail}\n\n",
    "**Comparator:** {cd}{c_detail}\n\n",
    "### Outcomes\n\n",
    "**Primary outcome(s):**\n\n{prim_text}\n\n",
    "**Secondary outcomes:**\n\n{sec_text}\n\n",
    "{t_line}",
    "{info_search_section}",
    "## Study Records\n\n",
    "### Data management\n\n{dm_text}\n\n",
    "### Selection process\n\n{sel_text}\n\n",
    "### Data collection process\n\n{ext_text}{contact_txt}\n\n",
    "## Data Items\n\n",
    "Study characteristics and numerical data required to calculate effect sizes will be extracted.\n\n",
    "## Outcomes and Prioritization\n\n",
    "See Eligibility Criteria \u2014 Outcomes above.\n\n",
    "## Risk of Bias Assessment\n\n",
    "Risk of bias in individual studies will be assessed using the Risk of Bias 2 (RoB 2) ",
    "tool (Sterne et al., 2019) at the outcome level for: {rob_outcomes}. Results will ",
    "inform sensitivity analyses and the GRADE assessment.\n\n",
    "## Data Synthesis\n\n",
    "### Criteria for quantitative synthesis\n\n",
    "{synthesis_criteria}\n\n",
    "### Summary measures and synthesis methods\n\n",
    "{effect_text}",
    "{model_txt}\n\n",
    "### Sensitivity analyses\n\n",
    "{sens_text}\n\n",
    "### Subgroup analyses\n\n",
    "{subs_text}\n\n",
    "## Meta-bias Assessment\n\n{mb_text}\n\n",
    "## Confidence in Cumulative Evidence\n\n{gr_text}\n\n",
    "---\n\n",
    "# Administrative Information\n\n",
    "## Registration\n\n{reg_text}\n\n",
    "## Amendments\n\n{amend_text}\n\n",
    "## Funding and Support\n\n{support_text}\n\n",
    "## Author Contributions\n\n{contrib_text}\n\n",
    "---\n\n",
    "# References\n\n",
    "{ref_section}\n",
    app_cit   = APP_CITATION,
    prisma_cit = PRISMA_P_CITATION,
    .sep = ""
  )
}

# ── Run ──────────────────────────────────────────────────────────────────────────
shinyApp(ui = ui, server = server)
