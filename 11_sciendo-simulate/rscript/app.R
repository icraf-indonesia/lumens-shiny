library(conflicted)

conflict_prefer("xml_find_all", "xml2")
conflict_prefer("filter", "dplyr")
conflict_prefer("select", "dplyr")
conflict_prefer("extract", "tidyr")

source('function_sciendo_simulate.R')
source('../../helper.R')
options(repos = c(CRAN = "https://cloud.r-project.org"))

install_load(
  "shiny", "shinyFiles", "shinyvalidate", "shinyjs", "bslib", "sf", "raster",
  "dplyr", "remotes", "rmarkdown", "XML", "splitstackshape", "shinyalert",
  "terra", "tibble", "ggplot2", "magrittr", "tidyr", "tidyterra", "DT",
  "readr", "plotly", "scales", "ggthemes", "rlang", "xml2", "tidyverse",
  "readxl", "openxlsx", "openxlsx2", "conflicted", "stringr", "mapview",
  "tools", "leafsync", "leaflet", "shiny.i18n"
)

if (!("LUMENSR" %in% rownames(installed.packages()))) {
  install_github("icraf-indonesia/LUMENSR", force = T)
  do.call("library", list("LUMENSR"))
}

library(LUMENSR)

i18n <- Translator$new(
  translation_csvs_path = "translations",
  translation_csv_config = "translations/config.yaml"
)
i18n$set_translation_language("id")

tr <- function(key, lang = i18n$get_translation_language()) {
  df <- i18n$get_translations()
  if (key %in% rownames(df) && lang %in% colnames(df)) {
    val <- df[key, lang]
    if (!is.null(val) && !is.na(val) && length(val) > 0) return(val)
  }
  key
}

ui <- fluidPage(
  useShinyjs(),
  usei18n(i18n),
  theme = bs_theme(version = 5),
  extendShinyjs(text = jscode, functions = c("closeWindow")),
  tags$head(
    tags$link(rel = "shortcut icon", href = "favicon.ico")  
  ),
  div(
    class = "d-flex justify-content-between align-items-center mb-3 mt-2 pb-2 border-bottom",
    h2("SCIENDO Simulate", style = "margin: 0; font-weight: normal;"),
    div(
      class = "dropdown lang-dropdown",
      tags$button(
        class = "btn btn-lang-toggle dropdown-toggle d-flex align-items-center",
        type = "button",
        id = "langDropdownBtn",
        `data-bs-toggle` = "dropdown",
        `aria-expanded` = "false",
        title = "Bahasa Indonesia",
        tags$span(id = "current_lang_flag", HTML('<svg class="flag-icon" viewBox="0 0 20 14" width="22" height="15"><rect width="20" height="7" fill="#dc3545"/><rect y="7" width="20" height="7" fill="#ffffff"/></svg>'))
      ),
      tags$ul(
        class = "dropdown-menu dropdown-menu-end shadow-sm",
        `aria-labelledby` = "langDropdownBtn",
        tags$li(
          tags$a(
            id = "opt_lang_id",
            class = "dropdown-item active",
            href = "#",
            title = "Bahasa Indonesia",
            onclick = "Shiny.setInputValue('selected_language', 'id', {priority: 'event'}); return false;",
            HTML('<svg class="flag-icon" viewBox="0 0 20 14" width="22" height="15"><rect width="20" height="7" fill="#dc3545"/><rect y="7" width="20" height="7" fill="#ffffff"/></svg>')
          )
        ),
        tags$li(
          tags$a(
            id = "opt_lang_en",
            class = "dropdown-item",
            href = "#",
            title = "English",
            onclick = "Shiny.setInputValue('selected_language', 'en', {priority: 'event'}); return false;",
            HTML('<svg class="flag-icon" viewBox="0 0 60 30" width="22" height="15"><clipPath id="sim_dd_uk1"><path d="M0,0 v30 h60 v-30 z"/></clipPath><clipPath id="sim_dd_uk2"><path d="M30,15 h30 v15 z v15 h-30 z h-30 v-15 z v-15 h30 z"/></clipPath><g clip-path="url(#sim_dd_uk1)"><path d="M0,0 v30 h60 v-30 z" fill="#012169"/><path d="M0,0 L60,30 M60,0 L0,30" stroke="#fff" stroke-width="6"/><path d="M0,0 L60,30 M60,0 L0,30" clip-path="url(#sim_dd_uk2)" stroke="#C8102E" stroke-width="4"/><path d="M30,0 v30 M0,15 h60" stroke="#fff" stroke-width="10"/><path d="M30,0 v30 M0,15 h60" stroke="#C8102E" stroke-width="6"/></g></svg>')
          )
        )
      )
    )
  ),
  sidebarLayout(
    sidebarPanel(
      fileInput("map1_file",
                label = label_with_help(i18n$t("lbl_map1_file"), "map1_file"),
                accept = c("image/tiff"), placeholder = tr("ph_map1_file", "id")),
      numericInput("init_year",
                   label = label_with_help(i18n$t("lbl_init_year"), "init_year"),
                   value = 2025),
      radioButtons("zone_type", label = label_with_help(i18n$t("lbl_zone_type"), "zone_type"),
                   choiceNames = list(i18n$t("choice_raster"), i18n$t("choice_shapefiles")), choiceValues = list("raster", "shapefile"), inline = TRUE),
      conditionalPanel(
        condition = "input.zone_type == 'shapefile'",
        fileInput("mapz_file",
                  label = label_with_help(i18n$t("lbl_mapz_file_shp"), "mapz_file"),
                  accept = c(".shp", ".dbf", ".sbn", ".sbx", ".shx", ".prj"),
                  multiple = TRUE,
                  placeholder = tr("ph_mapz_file_shp", "id"))
      ),
      conditionalPanel(
        condition = "input.zone_type == 'raster'",
        fileInput("mapz_file", label = label_with_help(i18n$t("lbl_mapz_file_rast"), "mapz_file"), accept = c("image/tiff"), placeholder = tr("ph_mapz_file_rast", "id"))
      ),
      fileInput("lc_file",
                label = label_with_help(i18n$t("lbl_lc_file"), "lc_file"),
                accept = c(".csv", ".xlsx", ".xls"), placeholder = tr("ph_lc_file", "id")),
      fileInput("rc_file",
                label = label_with_help(i18n$t("lbl_rc_file"), "rc_file"),
                accept = c(".tif", ".xml"), multiple = TRUE, placeholder = tr("ph_rc_file", "id")),
      numericInput("repetition",
                   label = label_with_help(i18n$t("lbl_repetition"), "repetition"),
                   value = 2, min = 1, step = 1),
      uiOutput("sim_years_preview"),
      
      tags$head(
        tags$style(HTML("
      .selectize-dropdown-content .option {
        padding-left: 20px;
      }
      .alloc-disabled {
        opacity: 0.5;
        pointer-events: none;
        user-select: none;
        filter: grayscale(0.3);
      }
      .alloc-info-row {
        display: flex;
        align-items: center;
        gap: 6px;
        margin-bottom: 6px;
      }
      .alloc-info-row .form-group {
        margin-bottom: 0;
        flex: 1;
      }
      .alloc-label {
        display: flex;
        justify-content: space-between;
        align-items: flex-start;
        gap: 4px;
        width: 100%;
      }
      .alloc-help-icon {
        display: inline-flex;
        align-items: center;
        color: #0d6efd;
        cursor: pointer;
        flex-shrink: 0;
        margin-top: 2px;
        line-height: 1;
      }
      
      .lang-dropdown .btn-lang-toggle {
        background-color: #ffffff;
        border: 1px solid #ced4da;
        padding: 5px 8px;
        border-radius: 6px;
        cursor: pointer;
        box-shadow: 0 1px 2px rgba(0,0,0,0.05);
        transition: all 0.15s ease-in-out;
      }
      .lang-dropdown .btn-lang-toggle:hover,
      .lang-dropdown .btn-lang-toggle:focus {
        background-color: #f1f3f5;
        border-color: #adb5bd;
      }
      .lang-dropdown .btn-lang-toggle::after {
        margin-left: 5px;
        vertical-align: middle;
        font-size: 11px;
        color: #6c757d;
      }
      .lang-dropdown .dropdown-menu {
        min-width: unset !important;
        width: auto !important;
        padding: 4px !important;
        border-radius: 6px !important;
        border: 1px solid rgba(0,0,0,0.12) !important;
        box-shadow: 0 4px 12px rgba(0,0,0,0.1);
      }
      .lang-dropdown .dropdown-item {
        padding: 6px 10px !important;
        border-radius: 4px !important;
        cursor: pointer !important;
        display: flex !important;
        align-items: center !important;
        justify-content: center !important;
        transition: background-color 0.15s !important;
      }
      .lang-dropdown .dropdown-item:hover {
        background-color: #f1f3f5 !important;
      }
      .lang-dropdown .dropdown-item.active {
        background-color: #e7f1ff !important;
      }
      .flag-icon {
        width: 22px !important;
        height: 15px !important;
        border-radius: 2px !important;
        box-shadow: 0 0 1px rgba(0,0,0,0.4) !important;
        display: inline-block !important;
        vertical-align: middle !important;
        flex-shrink: 0 !important;
      }
      .alloc-help-icon a,
      .alloc-help-icon .action-button {
        color: inherit !important;
        text-decoration: none !important;
        background: none !important;
        border: none !important;
        padding: 0 !important;
        cursor: pointer !important;
      }
      .alloc-help-icon:hover,
      .alloc-help-icon:hover a {
        color: #0a58ca !important;
      }
      .alloc-3col .form-group > label {
        min-height: 3em;
        display: block;
      }
      .alloc-tmpl-row .btn {
        display: inline-flex;
        align-items: center;
        justify-content: center;
        gap: 6px;
      }
      .alloc-tmpl-row .form-group {
        margin-bottom: 0;
      }
      .dir-btn-wrapper {
        position: relative;
        width: 100%;
      }
      .dir-btn-wrapper .btn {
        width: 100%;
        text-align: center;
      }
      .dir-help-overlay {
        position: absolute;
        right: 12px;
        top: 50%;
        transform: translateY(-50%);
        z-index: 10;
      }
      .cmp-dir-group {
        display: flex;
        align-items: stretch;
        width: 100%;
        max-width: 100%;
      }
      .cmp-dir-group .shiny-label-null {
        display: none !important;
      }
      .cmp-dir-group > .shiny-bound-input {
        flex: 0 0 auto;
        display: inline-flex;
        align-items: center;
        height: 38px !important;
        min-height: 38px !important;
        box-sizing: border-box !important;
        padding: 0.375rem 0.75rem;
        font-size: 0.875rem;
        line-height: 1.5;
        margin: 0 !important;
        border-top-right-radius: 0 !important;
        border-bottom-right-radius: 0 !important;
        border-right: 0 !important;
        white-space: nowrap;
      }
      .cmp-dir-group > .form-group,
      .cmp-dir-group > .shiny-input-container {
        display: flex !important;
        align-items: stretch !important;
        flex: 1 1 auto !important;
        width: 1% !important;
        min-width: 0 !important;
        margin: 0 !important;
        padding: 0 !important;
      }
      .cmp-dir-group .form-control {
        height: 38px !important;
        min-height: 38px !important;
        box-sizing: border-box !important;
        margin: 0 !important;
        border-top-left-radius: 0 !important;
        border-bottom-left-radius: 0 !important;
        width: 100% !important;
      }
      .cmp-slot-row .form-group,
      .cmp-slot-row .shiny-input-container {
        width: 100% !important;
        max-width: 100% !important;
        margin-bottom: 0 !important;
      }
      #cmp-inputs-details > summary::-webkit-details-marker {
        display: none;
      }
      #cmp-inputs-details[open] > summary .cmp-chevron {
        transform: rotate(180deg);
      }
      #cmp-inputs-details > summary .cmp-chevron {
        transition: transform 0.2s ease;
        display: inline-block;
      }
      .cmp-export-bar .cmp-dir-group > .shiny-bound-input,
      .cmp-export-bar .cmp-dir-group .form-control {
        height: 32px !important;
        min-height: 32px !important;
        font-size: 0.85rem !important;
      }
      .cmp-slot-row label.control-label,
      .cmp-slot-row label.form-label {
        display: block;
        margin-bottom: 4px !important;
        font-weight: 500;
      }
      .cmp-btn-nowrap {
        white-space: nowrap;
      }
    "))
      ),
      
      div(style = "display: flex; flex-direction: column; gap: 10px;",
          dir_button_with_help(
            "tm_path",
            tr("lbl_tm_path", "id"),
            tr("tip_tm_path", "id"),
            "tm_path",
            label_key = "lbl_tm_path"
          ),
          verbatimTextOutput("print_tm_dir", placeholder = TRUE),
          
          dir_button_with_help(
            "dcf_path",
            tr("lbl_dcf_path", "id"),
            tr("tip_dcf_path", "id"),
            "dcf_path",
            label_key = "lbl_dcf_path"
          ),
          verbatimTextOutput("print_dcf_dir", placeholder = TRUE),
          
          dir_button_with_help(
            "wd",
            tr("lbl_wd", "id"),
            tr("tip_wd", "id"),
            "wd",
            label_key = "lbl_wd"
          ),
          verbatimTextOutput("print_output_dir", placeholder = TRUE),
          
          textInput("scenario_label",
                    label = i18n$t("lbl_scenario_label"),
                    value = "",
                    placeholder = tr("ph_scenario_label", "id")),
          
          accordion(
            open = FALSE,
            accordion_panel(
              title = i18n$t("accordion_adv_settings"),
              icon = icon("gear"),
              value = "advanced_settings",
              
              selectizeInput("memory_allocation",
                             label = label_with_help(i18n$t("lbl_memory_allocation"), "memory_allocation"),
                             choices = c("Seimbang" = 1, "Utamakan Memori" = 0, "Utamakan Disk" = 2, 
                                         "Hanya Memori" = 3, "Agresif" = 4),
                             options = list(render = I("
                   {
                     option: function(item, escape) {
                       var explanations = {
                         '1': 'Balanced: This memory management policy keeps input maps in memory and tries to keep resulting maps in memory whenever possible. However, resulting maps will be kept in disk if there is not enough free memory available to store them, or if Dinamica EGO suspects that by storing them in memory, it will hurt its ability of allocating memory to perform other types of operations in the future.',
                         '0': 'Prefer Memory: This memory management policy keeps input maps and resulting maps in memory whenever possible. However, maps will be kept in disk and brought back to memory piece by piece if there is not enough free memory available to store them. Beware that a model execution might fail if there is not enough free memory left in the system to perform other types of operations.',
                         '2': 'Prefer Disk: This memory management policy keeps all maps in disk, including the resulting ones, and brings them back to memory piece by piece, as necessary.',
                         '3': 'Memory Only: This memory management policy keeps input maps and resulting maps only in memory. However, if there is not enough free memory available to store the maps, an ERROR will be reported and the model script execution will be aborted.',
                         '4': 'Aggressive: This memory management policy keeps all input maps in disk and keeps resulting maps in memory whenever possible. However, maps will be kept in disk and brought back to memory piece by piece if there is not enough free memory available to store them. Beware that a model execution might fail if there is not enough free memory left in the system to perform other types of operations.'
                       };
                       var tooltip = explanations[item.value] || 'No explanation available';
                       return '<div style=\"padding-left: 20px;\" title=\"' + tooltip + '\">' + escape(item.label) + '</div>';
                     }
                   }
                 "))),
              
              selectizeInput("dinamica_temp_option",
                             label = label_with_help(i18n$t("lbl_temp_folder"), "temp_folder"),
                             choices = c("Default" = "default",
                                         "Folder Output" = "output_dir"),
                             selected = "default"),
              
              dir_button_with_help(
                "dinamica_path",
                tr("lbl_dinamica_path", "id"),
                tr("tip_dinamica_path", "id"),
                "dinamica_path",
                label_key = "lbl_dinamica_path"
              ),
              verbatimTextOutput("print_dinamica_path", placeholder = TRUE),
              tags$hr(),
              
              tags$div(
                class = "alloc-info-row",
                checkboxInput("alloc_custom",
                              i18n$t("chk_alloc_custom"),
                              value = FALSE),
                alloc_help_icon("custom")
              ),
              tags$div(
                id = "alloc_params_wrapper",
                class = "alloc-disabled",
                
                uiOutput("alloc_pixel_info"),
                
                numericInput("alloc_percent",
                             label = tags$div(
                               class = "alloc-label",
                               tags$span(HTML("Percent of Transitions by Expansion (0\u20131)")),
                               alloc_help_icon("percent")
                             ),
                             value = 0.5, min = 0, max = 1, step = 0.05),
                
                fluidRow(
                  class = "alloc-3col",
                  column(4, 
                         tags$div(
                           class = "alloc-label",
                           tags$span(i18n$t("lbl_exp_mean")),
                           alloc_help_icon("exp_mean")
                         ),
                         numericInput("alloc_exp_mean", label = NULL, value = 2, min = 0, step = 0.1),
                         uiOutput("feedback_exp_mean")
                  ),
                  column(4, 
                         tags$div(
                           class = "alloc-label",
                           tags$span(i18n$t("lbl_exp_var")),
                           alloc_help_icon("exp_var")
                         ),
                         numericInput("alloc_exp_var", label = NULL, value = 1, min = 0, step = 0.1),
                         uiOutput("feedback_exp_var")
                  ),
                  column(4, 
                         tags$div(
                           class = "alloc-label",
                           tags$span(HTML("Expansion Patch<br>Isometry (0\u20132)")),
                           alloc_help_icon("exp_iso")
                         ),
                         numericInput("alloc_exp_iso", label = NULL, value = 1, min = 0, max = 2, step = 0.1)
                  )
                ),
                
                fluidRow(
                  class = "alloc-3col",
                  column(4, 
                         tags$div(
                           class = "alloc-label",
                           tags$span(i18n$t("lbl_gen_mean")),
                           alloc_help_icon("gen_mean")
                         ),
                         numericInput("alloc_gen_mean", label = NULL, value = 1, min = 0, step = 0.1),
                         uiOutput("feedback_gen_mean")
                  ),
                  column(4, 
                         tags$div(
                           class = "alloc-label",
                           tags$span(i18n$t("lbl_gen_var")),
                           alloc_help_icon("gen_var")
                         ),
                         numericInput("alloc_gen_var", label = NULL, value = 1, min = 0, step = 0.1),
                         uiOutput("feedback_gen_var")
                  ),
                  column(4, 
                         tags$div(
                           class = "alloc-label",
                           tags$span(HTML("Generation Patch<br>Isometry (0\u20132)")),
                           alloc_help_icon("gen_iso")
                         ),
                         numericInput("alloc_gen_iso", label = NULL, value = 1, min = 0, max = 2, step = 0.1)
                  )
                ),
                
                tags$hr(),
                
                tags$p(
                  style = "margin-bottom: 8px; display: flex; align-items: center; gap: 6px;",
                  tags$span(i18n$t("lbl_override")),
                  alloc_help_icon("override")
                ),
                
                tags$div(
                  class = "alloc-tmpl-row",
                  style = "display: flex; gap: 10px; margin-bottom: 10px;",
                  tags$div(style = "flex: 1;",
                           actionButton("generate_alloc_template", i18n$t("btn_gen_template"),
                                        icon = icon("file-excel"),
                                        style = "font-size: 14px; padding: 6px 10px; width: 100%; height: 38px;")
                  ),
                  tags$div(style = "flex: 1;",
                           downloadButton("download_alloc_template", i18n$t("btn_download_template"),
                                          icon = icon("download"),
                                          style = "font-size: 14px; padding: 6px 10px; width: 100%; height: 38px;")
                  )
                ),
                
                fileInput("alloc_override_file",
                          label = i18n$t("lbl_upload_override"),
                          accept = c(".csv", ".xlsx", ".xls"), placeholder = tr("ph_upload_override", "id"),
                          width = "100%")
              )
            )
          ),
          
          actionButton("processSimulate", i18n$t("btn_run_analysis"), 
                       style = "font-size: 18px; padding: 10px 15px; background-color: #4CAF50; color: white;"),
          
          hidden(
            actionButton("openReport", i18n$t("btn_open_report"),
                         style = "font-size: 18px; padding: 10px 15px; background-color: #008CBA; color: white;")
          ),
          hidden(
            actionButton("open_output_folder", i18n$t("btn_open_output_folder"),
                         style = "font-size: 18px; padding: 10px 15px; background-color: #008CBA; color: white;")
          ),
          actionButton("returnButton", i18n$t("btn_return_main"), 
                       style = "font-size: 18px; padding: 10px 15px; background-color: #FA8072; color: white;")
      )
    ),
    mainPanel(
      tabsetPanel(
        tabPanel(i18n$t("tab_user_guide"), 
                 uiOutput("user_guide_content")
        ),
        tabPanel(
          title = i18n$t("tab_compare"),
          value = "compare_scenarios",
          tags$details(
            id = "cmp-inputs-details",
            open = "open",
            class = "mb-3 border rounded bg-white",
            tags$summary(
              class = "px-3 py-2 bg-light border-bottom fw-semibold d-flex justify-content-between align-items-center",
              style = "cursor: pointer; user-select: none; list-style: none;",
              tags$span(i18n$t("cmp_inputs_toggle")),
              tags$span(class = "small text-muted cmp-chevron", "\u25BC")
            ),
            div(
              style = "padding: 12px 14px;",
              div(
                class = "d-flex justify-content-between align-items-start gap-2 mb-2",
                div(
                  h5(i18n$t("cmp_title"), style = "margin: 0 0 2px 0; font-weight: 600;"),
                  tags$small(class = "text-muted", i18n$t("cmp_subtitle"))
                ),
                div(
                  class = "d-flex gap-1 flex-shrink-0",
                  actionButton("cmp_add_slot", i18n$t("cmp_add_btn"), class = "btn-sm btn-outline-primary cmp-btn-nowrap"),
                  actionButton("cmp_remove_slot", i18n$t("cmp_remove_btn"), class = "btn-sm btn-outline-secondary cmp-btn-nowrap")
                )
              ),
              lapply(1:4, function(i) {
                slot_ui <- div(
                  id = paste0("cmp_slot_row_", i),
                  class = "p-2 mb-2 border rounded bg-light cmp-slot-row",
                  div(
                    class = "row g-2 align-items-end",
                    div(
                      class = "col-md-4",
                      textInput(paste0("cmp_label_", i), tagList(i18n$t("cmp_scen_lbl_prefix"), paste0(" ", i)), value = "", placeholder = tr("ph_scenario_label", "id"), width = "100%")
                    ),
                    div(
                      class = "col-md-8",
                      tags$label(class = "form-label", `for` = paste0("cmp_dir_", i), tagList(i18n$t("cmp_scen_dir_prefix"), paste0(" ", i))),
                      div(
                        class = "cmp-dir-group",
                        shinyDirButton(paste0("cmp_browse_", i), "Browse...", "Select simulation output folder", class = "btn btn-outline-secondary btn-sm"),
                        textInput(paste0("cmp_dir_", i), label = NULL, value = "", placeholder = tr("ph_cmp_folder", "id"))
                      )
                    )
                  )
                )
                if (i > 2) shinyjs::hidden(slot_ui) else slot_ui
              }),
              uiOutput("cmp_conditional_inputs_ui"),
              div(
                class = "d-flex gap-2 mt-2",
                actionButton("btn_compare_preview", i18n$t("cmp_preview_btn"), style = "background-color: #008CBA; color: white; font-weight: 600;")
              ),
              div(class = "mt-2", uiOutput("cmp_preflight_banner"))
            )
          ),
          shinyjs::hidden(
            div(
              id = "cmp_results_wrapper",
              style = "padding: 12px 14px; border: 1px solid #ddd; border-radius: 5px; background-color: #fff;",
              div(
                class = "d-flex flex-wrap align-items-center justify-content-between gap-2 p-2 mb-3 border rounded bg-light cmp-export-bar",
                div(
                  class = "d-flex align-items-center gap-2 flex-grow-1",
                  style = "min-width: 260px;",
                  tags$label(class = "form-label mb-0 fw-semibold small text-nowrap", `for` = "cmp_out_dir", i18n$t("cmp_export_lbl")),
                  div(
                    class = "cmp-dir-group flex-grow-1",
                    shinyDirButton("cmp_out_browse", "Browse...", "Select output directory", class = "btn btn-outline-secondary btn-sm"),
                    textInput("cmp_out_dir", label = NULL, value = "", placeholder = tr("ph_cmp_folder", "id"))
                  )
                ),
                div(
                  class = "d-flex gap-2 flex-shrink-0",
                  actionButton("btn_generate_compare", i18n$t("cmp_export_btn"), class = "btn-sm", style = "background-color: #008CBA; color: white; font-weight: 600; white-space: nowrap;"),
                  shinyjs::hidden(actionButton("btn_open_compare_report", i18n$t("cmp_open_btn"), class = "btn-sm", style = "background-color: #4CAF50; color: white; font-weight: 600; white-space: nowrap;"))
                )
              ),
              tabsetPanel(
                id = "cmp_results_tabs",
                tabPanel(title = i18n$t("cmp_subtab_maps"), value = "cmp_sub_maps", div(class = "pt-3", uiOutput("cmp_maps_ui"))),
                tabPanel(title = i18n$t("cmp_subtab_charts"), value = "cmp_sub_charts", div(class = "pt-3", uiOutput("cmp_charts_ui"))),
                tabPanel(title = i18n$t("cmp_subtab_land_tbl"), value = "cmp_sub_land_tbl", div(class = "pt-3", uiOutput("cmp_land_tbl_ui"))),
                tabPanel(title = i18n$t("cmp_subtab_pu_tbl"), value = "cmp_sub_pu_tbl", div(class = "pt-3", uiOutput("cmp_pu_tbl_ui")))
              )
            )
          )
        ),
        tabPanel(i18n$t("tab_log"),
                 textOutput("selected_directory"),
                 textOutput("dinamica_path"),
                 textOutput("tm_directory"),
                 textOutput("dcf_directory"),
                 verbatimTextOutput("status_messages"),
                 verbatimTextOutput("error_messages"),
                 verbatimTextOutput("success_message")
        )
      )
    )
  )
)

server <- function(input, output, session) {
  options(shiny.maxRequestSize = 100 * 1024^2)
  current_lang <- reactiveVal("id")
  
  update_file_input_placeholders <- function(lang) {
    ph_map1  <- tr("ph_map1_file", lang)
    ph_mapz  <- if (isTRUE(input$zone_type == "raster")) tr("ph_mapz_file_rast", lang) else tr("ph_mapz_file_shp", lang)
    ph_lc    <- tr("ph_lc_file", lang)
    ph_rc    <- tr("ph_rc_file", lang)
    ph_ov    <- tr("ph_upload_override", lang)
    ph_lbl   <- tr("ph_scenario_label", lang)
    ph_dir   <- tr("ph_cmp_folder", lang)
    js <- sprintf("
      $('#map1_file').closest('.form-group').find('input[type=text]').attr('placeholder', '%s');
      $('#mapz_file').closest('.form-group').find('input[type=text]').attr('placeholder', '%s');
      $('#lc_file').closest('.form-group').find('input[type=text]').attr('placeholder', '%s');
      $('#rc_file').closest('.form-group').find('input[type=text]').attr('placeholder', '%s');
      $('#alloc_override_file').closest('.form-group').find('input[type=text]').attr('placeholder', '%s');
      $('#scenario_label, #cmp_label_1, #cmp_label_2, #cmp_label_3, #cmp_label_4').attr('placeholder', '%s');
      $('#cmp_dir_1, #cmp_dir_2, #cmp_dir_3, #cmp_dir_4, #cmp_out_dir').attr('placeholder', '%s');
    ", ph_map1, ph_mapz, ph_lc, ph_rc, ph_ov, ph_lbl, ph_dir)
    shinyjs::runjs(js)
  }
  
  update_memory_choices <- function(lang) {
    curr <- isolate(input$memory_allocation)
    choices <- if (lang == "en") {
      c("Balanced" = 1, "Prefer Memory" = 0, "Prefer Disk" = 2, "Memory Only" = 3, "Aggressive" = 4)
    } else {
      c("Seimbang" = 1, "Utamakan Memori" = 0, "Utamakan Disk" = 2, "Hanya Memori" = 3, "Agresif" = 4)
    }
    updateSelectizeInput(session, "memory_allocation", choices = choices, selected = curr)
  }

  writable_drives <- detect_writable_non_c_drives()

  update_temp_folder_choices <- function(lang) {
    curr <- isolate(input$dinamica_temp_option)
    if (is.null(curr) || !nzchar(curr)) curr <- "default"
    base_choices <- if (lang == "en") {
      c("Default" = "default", "Output Folder" = "output_dir")
    } else {
      c("Default" = "default", "Folder Output" = "output_dir")
    }
    drive_choices <- stats::setNames(writable_drives, writable_drives)
    choices <- c(base_choices, drive_choices)
    if (!(curr %in% unname(choices))) curr <- "default"
    updateSelectizeInput(session, "dinamica_temp_option", choices = choices, selected = curr)
  }

  update_temp_folder_choices(isolate(current_lang()))
  
  svg_flag_id <- '<svg class="flag-icon" viewBox="0 0 20 14" width="22" height="15"><rect width="20" height="7" fill="#dc3545"/><rect y="7" width="20" height="7" fill="#ffffff"/></svg>'
  svg_flag_en <- '<svg class="flag-icon" viewBox="0 0 60 30" width="22" height="15"><clipPath id="sim_dd_uk1"><path d="M0,0 v30 h60 v-30 z"/></clipPath><clipPath id="sim_dd_uk2"><path d="M30,15 h30 v15 z v15 h-30 z h-30 v-15 z v-15 h30 z"/></clipPath><g clip-path="url(#sim_dd_uk1)"><path d="M0,0 v30 h60 v-30 z" fill="#012169"/><path d="M0,0 L60,30 M60,0 L0,30" stroke="#fff" stroke-width="6"/><path d="M0,0 L60,30 M60,0 L0,30" clip-path="url(#sim_dd_uk2)" stroke="#C8102E" stroke-width="4"/><path d="M30,0 v30 M0,15 h60" stroke="#fff" stroke-width="10"/><path d="M30,0 v30 M0,15 h60" stroke="#C8102E" stroke-width="6"/></g></svg>'
  
  observeEvent(input$selected_language, {
    lang <- input$selected_language
    req(lang)
    current_lang(lang)
    shiny.i18n::update_lang(lang)
    i18n$set_translation_language(lang)
    
    if (lang == "id") {
      shinyjs::html("current_lang_flag", svg_flag_id)
      shinyjs::runjs("$('#langDropdownBtn').attr('title', 'Bahasa Indonesia');")
      shinyjs::addClass("opt_lang_id", "active")
      shinyjs::removeClass("opt_lang_en", "active")
    } else {
      shinyjs::html("current_lang_flag", svg_flag_en)
      shinyjs::runjs("$('#langDropdownBtn').attr('title', 'English');")
      shinyjs::addClass("opt_lang_en", "active")
      shinyjs::removeClass("opt_lang_id", "active")
    }
    
    update_file_input_placeholders(lang)
    update_memory_choices(lang)
    update_temp_folder_choices(lang)
  }, ignoreInit = TRUE)
  
  output$user_guide_content <- renderUI({
    div(
      style = "height: 800px; overflow-y: auto; padding: 15px; border: 1px solid #ddd; border-radius: 5px; background-color: #fff;",
      if (current_lang() == "en" && file.exists("../helpfile/sciendo_simulate_quick_user_guide.md")) {
        includeMarkdown("../helpfile/sciendo_simulate_quick_user_guide.md")
      } else {
        includeMarkdown("../helpfile/sciendo_simulate_quick_user_guide_ID.md")
      }
    )
  })
  rv <- reactiveValues(
    wd = NULL,
    dinamica_path = NULL,
    report_file = NULL,
    map1_file = NULL,
    mapz_file = NULL,
    mapz_df = NULL,
    lc_path = NULL,
    lc_df = NULL,
    zone_df = NULL,
    dcf_path = NULL,
    tm_path = NULL,
    period_value = NULL,
    memory_allocation = NULL,
    rc = NULL,
    rc_xml = NULL,
    alloc_override_df = NULL,
    alloc_template    = NULL,
    cell_area_ha      = 0.09,
    pixel_resolution_m = 30.0
  )
  
  volumes <- c(
    Home = fs::path_home(), "R Installation" = R.home(), 
    getVolumes()()
  )

  # --- Compare Scenarios Tab Server Logic ---
  cmp_rv <- reactiveValues(
    n_slots = 2L,
    report_path = NULL,
    validated = NULL,
    comp_data = NULL,
    preflight_status = NULL,
    preflight_msg = NULL,
    map1_file = NULL,
    mapz_file = NULL,
    mapz_shp_path = NULL,
    lc_df = NULL,
    zone_df = NULL,
    last_auto_wd = NULL
  )

  # Auto-fill Scenario 1 when left-side output directory (rv$wd) is selected
  observeEvent(rv$wd, {
    req(rv$wd)
    wd_str <- as.character(rv$wd)
    if (!nzchar(wd_str)) return()
    cur_dir1 <- trimws(as.character(isolate(input$cmp_dir_1) %||% ""))
    if (!nzchar(cur_dir1) || identical(cur_dir1, cmp_rv$last_auto_wd)) {
      updateTextInput(session, "cmp_dir_1", value = wd_str)
      cmp_rv$last_auto_wd <- wd_str
      cur_lbl1 <- trimws(as.character(isolate(input$cmp_label_1) %||% ""))
      if (!nzchar(cur_lbl1)) {
        left_lbl <- trimws(as.character(isolate(input$scenario_label) %||% ""))
        updateTextInput(session, "cmp_label_1", value = if (nzchar(left_lbl)) left_lbl else basename(wd_str))
      }
    }
  })

  output$cmp_conditional_inputs_ui <- renderUI({
    need_t1 <- is.null(rv$map1_file)
    need_pu <- is.null(rv$mapz_file)
    need_lc <- is.null(rv$lc_df)
    if (!need_t1 && !need_pu && !need_lc) return(NULL)
    lang <- current_lang()
    lc_card_title <- if (identical(lang, "en")) "Land Use / Cover" else "Tutupan Lahan"
    pu_card_title <- if (identical(lang, "en")) "Planning Unit" else "Unit Perencanaan"
    card_style <- "background: #fff; border: 1px solid #dee2e6; border-radius: 6px; padding: 10px 12px; height: 100%; display: flex; flex-direction: column; gap: 10px;"
    hdr_style  <- "display: flex; align-items: center; justify-content: space-between; gap: 8px; min-height: 28px; padding-bottom: 6px; border-bottom: 1px solid #eef0f2; font-weight: 600; font-size: 13px; color: #1e293b;"

    tagList(
      div(
        class = "mb-2 pb-2 border-bottom cmp-slot-row",
        tags$div(class = "text-muted small mb-2", tr("cmp_baseline_sub", lang)),
        div(
          class = "row g-3 align-items-stretch",
          if (need_t1 || need_lc) {
            div(
              class = if (need_pu) "col-md-6" else "col-md-12",
              div(
                style = card_style,
                div(style = hdr_style, tags$span(lc_card_title)),
                if (need_t1) {
                  fileInput("cmp_map1_file", tr("lbl_map1_file", lang), accept = c("image/tiff"), placeholder = tr("ph_map1_file", lang), width = "100%")
                },
                if (need_lc) {
                  fileInput("cmp_lc_file", tr("lbl_lc_file", lang), accept = c(".csv", ".xlsx", ".xls"), placeholder = tr("ph_lc_file", lang), width = "100%")
                }
              )
            )
          },
          if (need_pu) {
            div(
              class = if (need_t1 || need_lc) "col-md-6" else "col-md-12",
              div(
                style = card_style,
                div(
                  style = hdr_style,
                  tags$span(pu_card_title),
                  tags$div(
                    style = "font-weight: 400; font-size: 12.5px;",
                    radioButtons(
                      "cmp_zone_type", NULL,
                      choiceNames = list(tr("choice_raster", lang), tr("choice_shapefiles", lang)),
                      choiceValues = list("raster", "shapefile"),
                      selected = "raster",
                      inline = TRUE
                    )
                  )
                ),
                conditionalPanel(
                  condition = "input.cmp_zone_type == 'raster'",
                  style = "display: flex; flex-direction: column; gap: 10px;",
                  fileInput("cmp_mapz_rast_file", tr("lbl_mapz_file_rast", lang), accept = c("image/tiff"), placeholder = tr("ph_mapz_file_rast", lang), width = "100%"),
                  fileInput("cmp_zone_lookup_file", tr("lbl_cmp_pu_lookup", lang), accept = c(".csv", ".xlsx", ".xls"), placeholder = tr("ph_cmp_pu_lookup", lang), width = "100%")
                ),
                conditionalPanel(
                  condition = "input.cmp_zone_type == 'shapefile'",
                  fileInput("cmp_mapz_shp_file", tr("lbl_mapz_file_shp", lang), accept = c(".shp", ".dbf", ".sbn", ".sbx", ".shx", ".prj"), multiple = TRUE, placeholder = tr("ph_mapz_file_shp", lang), width = "100%")
                )
              )
            )
          }
        )
      )
    )
  })

  observeEvent(input$cmp_map1_file, {
    req(input$cmp_map1_file)
    cmp_rv$map1_file <- rename_uploaded_file(input$cmp_map1_file)
  })

  observeEvent(input$cmp_lc_file, {
    req(input$cmp_lc_file)
    lc_path_cmp <- rename_uploaded_file(input$cmp_lc_file)
    df_c <- tryCatch(read_table_flexible(lc_path_cmp), error = function(e) NULL)
    if (!is.null(df_c) && ncol(df_c) >= 2L && nrow(df_c) >= 1L) {
      df <- data.frame("ID_LC" = as.integer(as.character(df_c[[1]])), stringsAsFactors = FALSE)
      df$LC <- as.character(df_c[[2]])
      if ("color_palette" %in% names(df_c)) {
        df$color_palette <- as.character(df_c$color_palette)
      }
      cmp_rv$lc_df <- df
    }
  })

  observeEvent(input$cmp_mapz_rast_file, {
    req(input$cmp_mapz_rast_file)
    cmp_rv$mapz_file <- rename_uploaded_file(input$cmp_mapz_rast_file)
    cmp_rv$mapz_shp_path <- NULL
  })

  observeEvent(input$cmp_zone_lookup_file, {
    req(input$cmp_zone_lookup_file)
    tbl_path <- rename_uploaded_file(input$cmp_zone_lookup_file)
    df_z <- tryCatch(read_table_flexible(tbl_path), error = function(e) NULL)
    if (!is.null(df_z) && ncol(df_z) >= 2L) {
      cmp_rv$zone_df <- data.frame(
        ID = as.integer(as.character(df_z[[1]])),
        PU = as.character(df_z[[2]]),
        stringsAsFactors = FALSE
      )
    }
  })

  observeEvent(input$cmp_mapz_shp_file, {
    req(input$cmp_mapz_shp_file)
    infiles <- input$cmp_mapz_shp_file
    dir_shp <- dirname(infiles$datapath[1])
    for (i in seq_len(nrow(infiles))) {
      file.rename(infiles$datapath[i], file.path(dir_shp, infiles$name[i]))
    }
    shp_idx <- grep("\\.shp$", infiles$name, ignore.case = TRUE)
    if (length(shp_idx) > 0L) {
      cmp_rv$mapz_shp_path <- file.path(dir_shp, infiles$name[shp_idx[1]])
      cmp_rv$mapz_file <- NULL
    }
  })

  observeEvent(input$cmp_add_slot, {
    if (cmp_rv$n_slots < 4L) {
      cmp_rv$n_slots <- cmp_rv$n_slots + 1L
      shinyjs::show(paste0("cmp_slot_row_", cmp_rv$n_slots))
    }
  })

  observeEvent(input$cmp_remove_slot, {
    if (cmp_rv$n_slots > 2L) {
      shinyjs::hide(paste0("cmp_slot_row_", cmp_rv$n_slots))
      cmp_rv$n_slots <- cmp_rv$n_slots - 1L
    }
  })

  lapply(1:4, function(i) {
    browse_id <- paste0("cmp_browse_", i)
    dir_id    <- paste0("cmp_dir_", i)
    lbl_id    <- paste0("cmp_label_", i)
    shinyDirChoose(input, browse_id, roots = volumes, session = session)
    observeEvent(input[[browse_id]], {
      sel <- parseDirPath(volumes, input[[browse_id]])
      if (length(sel) > 0 && nzchar(sel[1])) {
        updateTextInput(session, dir_id, value = as.character(sel[1]))
        meta_f <- file.path(as.character(sel[1]), "sciendo_metadata.json")
        if (file.exists(meta_f) && !nzchar(trimws(input[[lbl_id]] %||% ""))) {
          m <- tryCatch(jsonlite::fromJSON(meta_f), error = function(e) NULL)
          if (!is.null(m$scenario_label) && nzchar(m$scenario_label)) {
            updateTextInput(session, lbl_id, value = m$scenario_label)
          }
        }
      }
    })
  })

  shinyDirChoose(input, "cmp_out_browse", roots = volumes, session = session)
  observeEvent(input$cmp_out_browse, {
    sel <- parseDirPath(volumes, input$cmp_out_browse)
    if (length(sel) > 0 && nzchar(sel[1])) {
      updateTextInput(session, "cmp_out_dir", value = as.character(sel[1]))
    }
  })

  output$cmp_preflight_banner <- renderUI({
    req(cmp_rv$preflight_status, cmp_rv$preflight_msg)
    cls <- switch(cmp_rv$preflight_status,
      "ok"      = "alert alert-success",
      "warning" = "alert alert-warning",
      "error"   = "alert alert-danger",
      "alert alert-info"
    )
    tags$div(class = cls, cmp_rv$preflight_msg)
  })

  run_compare_preflight_and_load <- function() {
    n <- cmp_rv$n_slots
    specs <- lapply(seq_len(n), function(i) {
      list(
        label = input[[paste0("cmp_label_", i)]],
        dir   = input[[paste0("cmp_dir_", i)]]
      )
    })

    eff_t1 <- rv$map1_file %||% cmp_rv$map1_file
    eff_pu <- rv$mapz_file %||% cmp_rv$mapz_file
    eff_pu_df <- rv$zone_df %||% cmp_rv$zone_df
    eff_lc_df <- rv$lc_df %||% cmp_rv$lc_df

    # Rasterize shapefile PU if provided in Compare tab
    if (is.null(eff_pu) && !is.null(cmp_rv$mapz_shp_path) && file.exists(cmp_rv$mapz_shp_path)) {
      ref_for_shp <- eff_t1
      if (is.null(ref_for_shp) || !file.exists(ref_for_shp)) {
        for (sp in specs) {
          d_sp <- trimws(as.character(sp$dir %||% ""))
          if (nzchar(d_sp) && dir.exists(d_sp)) {
            tifs_sp <- list.files(d_sp, pattern = "^landscape\\d{4}\\.tif$", full.names = TRUE)
            if (length(tifs_sp) > 0L) { ref_for_shp <- tifs_sp[1]; break }
          }
        }
      }
      if (!is.null(ref_for_shp) && file.exists(ref_for_shp)) {
        rast_out <- tryCatch({
          ref_r <- terra::rast(ref_for_shp)
          sf_pu <- sf::st_read(cmp_rv$mapz_shp_path, quiet = TRUE)
          valid_cols <- sapply(sf::st_drop_geometry(sf_pu), function(x) is.numeric(x) || is.factor(x) || is.character(x))
          id_field <- names(sf::st_drop_geometry(sf_pu))[valid_cols][1]
          if (is.null(id_field) || is.na(id_field) || !nzchar(id_field)) {
            sf_pu$IDS <- seq_len(nrow(sf_pu))
            id_field <- "IDS"
          }
          attr_df <- sf::st_drop_geometry(sf_pu)
          if (ncol(attr_df) >= 2L) {
            pu_id_vals <- suppressWarnings(as.integer(as.character(attr_df[[1]])))
            if (any(is.na(pu_id_vals))) pu_id_vals <- seq_len(nrow(attr_df))
            cmp_rv$zone_df <- unique(data.frame(
              ID = pu_id_vals,
              PU = as.character(attr_df[[2]]),
              stringsAsFactors = FALSE
            ))
          }
          r_pu_tmp <- rasterise_multipolygon(sf_pu, raster_res = terra::res(ref_r), field = id_field)
          r_pu_aligned <- terra::resample(r_pu_tmp, ref_r, method = "near")
          pu_tif_tmp <- file.path(tempdir(), "cmp_planning_unit_rasterized.tif")
          terra::writeRaster(r_pu_aligned, pu_tif_tmp, overwrite = TRUE)
          pu_tif_tmp
        }, error = function(e) {
          message("Compare shapefile rasterization failed: ", e$message)
          NULL
        })
        if (!is.null(rast_out)) {
          eff_pu <- rast_out
          eff_pu_df <- cmp_rv$zone_df
        }
      }
    }

    val <- tryCatch(
      validate_and_load_scenarios(
        specs,
        override_lc_t1_path  = eff_t1,
        override_zone_path   = eff_pu,
        override_zone_lookup = eff_pu_df,
        override_lc_lookup   = eff_lc_df,
        require_t1_pu        = TRUE
      ),
      error = function(e) list(status = "error", message = paste("Pre-flight error:", e$message))
    )
    cmp_rv$preflight_status <- val$status
    cmp_rv$preflight_msg <- val$message
    val
  }

  # Invalidate cached comparison data whenever any compare input changes
  observe({
    lapply(1:4, function(i) {
      input[[paste0("cmp_label_", i)]]
      input[[paste0("cmp_dir_", i)]]
    })
    input$cmp_add_slot
    input$cmp_remove_slot
    input$cmp_map1_file
    input$cmp_lc_file
    input$cmp_zone_type
    input$cmp_mapz_rast_file
    input$cmp_zone_lookup_file
    input$cmp_mapz_shp_file
    isolate({
      cmp_rv$validated <- NULL
      cmp_rv$comp_data <- NULL
      cmp_rv$report_path <- NULL
      shinyjs::hide("btn_open_compare_report")
    })
  })

  observeEvent(input$btn_compare_preview, {
    val <- run_compare_preflight_and_load()
    if (identical(val$status, "error")) {
      shinyjs::hide("btn_open_compare_report")
      shinyjs::hide("cmp_results_wrapper")
      showNotification(val$message, type = "error", duration = 8)
      return()
    }

    withProgress(message = tr("cmp_preview_loading", current_lang()), value = 0.4, {
      tryCatch({
        cd <- build_comparison_data(val)
        cmp_rv$validated <- val
        cmp_rv$comp_data <- cd
        cmp_rv$report_path <- NULL
        shinyjs::hide("btn_open_compare_report")
        shinyjs::show("cmp_results_wrapper")
        shinyjs::runjs("var d = document.getElementById('cmp-inputs-details'); if (d) d.open = false;")
        shinyjs::runjs("setTimeout(function(){ if (window.sciendoResizeCompareMaps) window.sciendoResizeCompareMaps(); }, 180);")
      }, error = function(e) {
        cmp_rv$preflight_status <- "error"
        cmp_rv$preflight_msg <- paste("Comparison failed:", e$message)
        shinyjs::hide("cmp_results_wrapper")
        showNotification(cmp_rv$preflight_msg, type = "error", duration = 8)
      })
    })
  })

  output$cmp_maps_ui <- renderUI({
    req(cmp_rv$comp_data)
    lbls <- get_compare_report_labels(current_lang())
    build_compare_maps_widget(cmp_rv$comp_data, legend_title = lbls$legend_title)
  })

  output$cmp_charts_ui <- renderUI({
    req(cmp_rv$comp_data)
    build_compare_charts_widget(cmp_rv$comp_data, lang = current_lang())
  })

  output$cmp_land_tbl_ui <- renderUI({
    req(cmp_rv$comp_data)
    cd <- cmp_rv$comp_data
    lbls <- get_compare_report_labels(current_lang())
    build_compare_dt_with_year_filter(cd$landscape_df, "land-table-wrap", "land-yr-filter", cd$scenarios, cd$years, lbls, page_len = 12)
  })

  output$cmp_pu_tbl_ui <- renderUI({
    req(cmp_rv$comp_data)
    cd <- cmp_rv$comp_data
    lbls <- get_compare_report_labels(current_lang())
    build_compare_pu_tables_widget(cd$pu_df, cd$scenarios, cd$years, lbls)
  })

  observeEvent(input$cmp_results_tabs, {
    tab <- input$cmp_results_tabs
    if (identical(tab, "cmp_sub_maps")) {
      shinyjs::runjs("setTimeout(function(){ if (window.sciendoResizeCompareMaps) window.sciendoResizeCompareMaps(); }, 80);")
    } else if (identical(tab, "cmp_sub_charts")) {
      shinyjs::runjs("setTimeout(function(){ if (window.sciendoResizeCompareCharts) window.sciendoResizeCompareCharts(); }, 80);")
    } else if (tab %in% c("cmp_sub_land_tbl", "cmp_sub_pu_tbl")) {
      shinyjs::runjs("setTimeout(function(){ if (window.jQuery) jQuery('#cmp_results_wrapper table.dataTable').each(function(){ try { jQuery(this).DataTable().columns.adjust(); } catch(e){} }); }, 80);")
    }
  })

  observeEvent(input$btn_generate_compare, {
    out_dir <- trimws(as.character(input$cmp_out_dir %||% ""))
    if (!nzchar(out_dir)) {
      cmp_rv$preflight_status <- "error"
      cmp_rv$preflight_msg <- tr("cmp_err_out_dir", current_lang())
      showNotification(cmp_rv$preflight_msg, type = "error", duration = 6)
      return()
    }

    val <- cmp_rv$validated
    if (is.null(val) || identical(val$status, "error")) {
      val <- run_compare_preflight_and_load()
      if (identical(val$status, "error")) {
        shinyjs::hide("btn_open_compare_report")
        showNotification(val$message, type = "error", duration = 8)
        return()
      }
      cmp_rv$validated <- val
    }

    withProgress(message = tr("cmp_export_btn", current_lang()), value = 0.4, {
      tryCatch({
        rep_path <- generate_sciendo_compare_report(
          cmp_rv$validated,
          output_dir = out_dir,
          lang = current_lang(),
          comp_data = cmp_rv$comp_data
        )
        cmp_rv$report_path <- rep_path
        shinyjs::show("btn_open_compare_report")
        showNotification(tr("cmp_msg_success", current_lang()), type = "message")
      }, error = function(e) {
        cmp_rv$preflight_status <- "error"
        cmp_rv$preflight_msg <- paste("Report generation failed:", e$message)
        showNotification(cmp_rv$preflight_msg, type = "error", duration = 8)
      })
    })
  })

  observeEvent(input$btn_open_compare_report, {
    report_path <- cmp_rv$report_path
    out_dir <- trimws(as.character(input$cmp_out_dir %||% ""))
    if ((is.null(report_path) || !nzchar(report_path) || !file.exists(report_path)) && nzchar(out_dir) && dir.exists(out_dir)) {
      cands <- list.files(out_dir, pattern = "^sciendo_compare_report_.*\\.html$", full.names = TRUE)
      if (length(cands) > 0L) {
        report_path <- cands[which.max(file.info(cands)$mtime)]
      }
    }
    if (!is.null(report_path) && nzchar(report_path) && file.exists(report_path)) {
      norm_path <- normalizePath(report_path, winslash = if (.Platform$OS.type == "windows") "\\" else "/", mustWork = FALSE)
      showNotification(if (identical(current_lang(), "en")) "Opening comparison report..." else "Membuka laporan perbandingan...", type = "message")
      if (.Platform$OS.type == "windows") {
        shell.exec(norm_path)
      } else {
        utils::browseURL(norm_path)
      }
    } else {
      showNotification(if (identical(current_lang(), "en")) "Comparison report file not found." else "File laporan perbandingan tidak ditemukan.", type = "error")
    }
  })
  
  is_numeric_str <- function(s) {
    return(!is.na(as.integer(as.character(s))))
  }
  
  output$sim_years_preview <- renderUI({
    lang <- current_lang()
    init_yr <- suppressWarnings(as.integer(input$init_year))
    n_rep   <- suppressWarnings(as.integer(input$repetition))
    pv      <- suppressWarnings(as.integer(rv$period_value))

    if (length(init_yr) == 1L && !is.na(init_yr) &&
        length(n_rep) == 1L && !is.na(n_rep) && n_rep >= 1L &&
        length(pv) == 1L && !is.na(pv) && pv >= 1L) {
      yrs <- init_yr + seq_len(n_rep) * pv
      tags$div(
        class = "text-muted small",
        style = "margin-top: -10px; margin-bottom: 12px; line-height: 1.35;",
        paste(tr("lbl_sim_years_prefix", lang), paste(yrs, collapse = ", "))
      )
    } else {
      NULL
    }
  })

  # Read file inputs
  observeEvent(input$map1_file, {
    map1 <- input$map1_file
    if(is.null(map1))
      return()
    
    rv$map1_file <- rename_uploaded_file(map1)
    if (!is.null(map1$name)) {
      detected_yr <- extract_year_from_filename(map1$name[1])
      if (!is.na(detected_yr)) {
        updateNumericInput(session, "init_year", value = detected_yr)
      }
    }
    tryCatch({
      r_tmp <- terra::rast(rv$map1_file)
      res_xy <- terra::res(r_tmp)
      area_ha <- (res_xy[1] * res_xy[2]) / 10000
      if (!is.na(area_ha) && area_ha > 0) {
        rv$cell_area_ha <- area_ha
        rv$pixel_resolution_m <- round(mean(res_xy), 1)
      }
    }, error = function(e) {
      rv$cell_area_ha <- 0.09
      rv$pixel_resolution_m <- 30.0
    })
  })
  
  observeEvent(input$mapz_file, {
    mapz <- input$mapz_file
    if (is.null(mapz)) return()
    
    if (is.null(input$zone_type) || input$zone_type == "raster") {
      rv$mapz_file <- rename_uploaded_file(mapz)
    } else {
      # Check if map1_file is uploaded first
      if (is.null(rv$map1_file)) {
        lang <- current_lang()
        showModal(modalDialog(
          title = tr("modal_map1_missing_title", lang),
          div(
            p(tr("modal_map1_missing_p1", lang)),
            p(tr("modal_map1_missing_p2", lang))
          ),
          easyClose = TRUE,
          footer = modalButton(tr("btn_close", lang))
        ))
        showNotification(
          tr("notif_map1_missing_pu", lang),
          type = "error",
          duration = 10
        )
        return()
      }
      
      # Check if all shapefile components are present
      has_shp <- any(grepl("\\.shp$", mapz$name, ignore.case = TRUE))
      has_shx <- any(grepl("\\.shx$", mapz$name, ignore.case = TRUE))
      has_dbf <- any(grepl("\\.dbf$", mapz$name, ignore.case = TRUE))
      has_prj <- any(grepl("\\.prj$", mapz$name, ignore.case = TRUE))
      
      if (!has_shp || !has_shx || !has_dbf || !has_prj) {
        showNotification(
          "Please upload all shapefile components (.shp, .shx, .dbf, .prj)",
          type = "error",
          duration = 8
        )
        return()
      }
      
      shp <- mapz
      prev_wd <- getwd()
      uploaded_dir <- dirname(shp$datapath[1])
      setwd(uploaded_dir)
      for (i in 1:nrow(shp)) {
        file.rename(shp$datapath[i], shp$name[i])
      }
      setwd(prev_wd)
      
      shp_path <- paste(uploaded_dir, shp$name[grep(pattern="*\\.shp$", shp$name, ignore.case = TRUE)][1], sep = "/")
      zone_sf <- tryCatch({
        sf::st_read(shp_path, quiet = TRUE)
      }, error = function(e) {
        showNotification(paste("Error reading shapefile:", e$message), type = "error", duration = 8)
        NULL
      })
      if (is.null(zone_sf)) return()
      
      numeric_cols <- sapply(zone_sf, function(x) is.numeric(x) || is.factor(x) || is.character(x))
      if (sum(numeric_cols) == 0) {
        showNotification(
          "Shapefile must contain at least one numeric, factor, or character column for rasterization.",
          type = "error",
          duration = 10
        )
        return()
      }
      
      id_field <- names(zone_sf)[numeric_cols][1]
      if (is.null(id_field) || length(id_field) == 0) {
        zone_sf$IDS <- seq_len(nrow(zone_sf))
        id_field <- "IDS"
      }
      
      tryCatch({
        map1_raster <- raster::raster(rv$map1_file)
        raster_res <- raster::res(map1_raster)
        
        zone <- zone_sf %>%
          rasterise_multipolygon(
            raster_res = raster_res,
            field = id_field
          )
        
        zone_tif_path <- file.path(uploaded_dir, "planning_unit_rasterized.tif")
        raster::writeRaster(zone %>% raster::raster(), zone_tif_path, datatype = "INT1U", overwrite = TRUE)
        
        rv$mapz_file <- zone_tif_path
        rv$mapz_rast <- zone %>% raster::raster()
        
        showNotification("Shapefile planning unit successfully rasterized!", type = "message", duration = 6)
      }, error = function(e) {
        showNotification(
          paste("Error processing raster resolution:", e$message),
          type = "error",
          duration = 10
        )
      })
    }
  })
  
  output$sim_years_preview <- renderUI({
    lang <- current_lang()
    init_yr <- suppressWarnings(as.integer(input$init_year))
    n_rep   <- suppressWarnings(as.integer(input$repetition))
    pv      <- suppressWarnings(as.integer(rv$period_value))

    if (length(init_yr) == 1L && !is.na(init_yr) &&
        length(n_rep) == 1L && !is.na(n_rep) && n_rep >= 1L &&
        length(pv) == 1L && !is.na(pv) && pv >= 1L) {
      yrs <- init_yr + seq_len(n_rep) * pv
      tags$div(
        class = "text-muted small",
        style = "margin-top: -10px; margin-bottom: 12px; line-height: 1.35;",
        paste(tr("lbl_sim_years_prefix", lang), paste(yrs, collapse = ", "))
      )
    } else {
      NULL
    }
  })

  # Read file inputs
  observeEvent(input$rc_file, {
    rc <- input$rc_file
    if (is.null(rc)) return()
    
    has_tif <- any(grepl("\\.tif$", rc$name, ignore.case = TRUE))
    has_xml <- any(grepl("\\.xml$", rc$name, ignore.case = TRUE))
    
    if (!has_tif || !has_xml) {
      showNotification(
        "Please upload both a .tif and a .xml file.",
        type = "error",
        duration = 5
      )
      return() 
    }
    
    prev_wd <- getwd()
    uploaded_dir <- dirname(rc$datapath[1])
    setwd(uploaded_dir)
    
    # rename uploaded files to their original names
    for (i in 1:nrow(rc)) {
      file.rename(rc$datapath[i], rc$name[i])
    }
    
    # save paths
    tif_file <- rc$name[grep("\\.tif$", rc$name, ignore.case = TRUE)]
    xml_file <- rc$name[grep("\\.xml$", rc$name, ignore.case = TRUE)]
    rv$rc <- file.path(uploaded_dir, tif_file)
    rv$rc_xml <- file.path(uploaded_dir, xml_file)
    
    xml_data <- xml2::read_xml(rv$rc_xml)  
    
    # Extract PU classes
    pu_classes <- xml_data %>%
      xml2::xml_find_all(".//PUClasses/Class") %>% 
      purrr::map_df(~ tibble(
        ID = xml2::xml_attr(., "ID"),
        PU = xml2::xml_attr(., "PU"))
      )
    
    # Extract period value
    period_value <- xml_data %>%
      xml2::xml_find_first(".//Period/Value") %>%
      xml2::xml_text() %>%
      as.numeric()
    
    rv$zone_df <- pu_classes
    rv$period_value <- period_value
    
    setwd(prev_wd)
  })
  
  
  
  # Read lc lookup table
  observeEvent(input$lc_file, {
    f <- input$lc_file
    if (is.null(f)) {
      rv$lc_path <- NULL
      return()
    }
    
    rv$lc_path <- rename_uploaded_file(f)
    
    df_c <- tryCatch({
      read_table_flexible(rv$lc_path)
    }, error = function(e) {
      showNotification(paste("Error reading file:", e$message),
                       type = "error", duration = 6)
      NULL
    })
    
    if (is.null(df_c)) {
      rv$lc_path <- NULL
      return()
    }
    
    
    if(nrow(df_c) == 0 || ncol(df_c) < 2) {
      showNotification("Land cover lookup table must have at least 2 columns (ID and LC).", type = "error")
      return()
    }
    if(nrow(df_c) < 2)
      return()
    if(!is_numeric_str(df_c[1, 1]))
      return()
    
    df <- data.frame("ID_LC" = as.integer((as.character(df_c[, 1]))))
    df$LC <- df_c[, 2]
    if ("color_palette" %in% names(df_c)) {
      df$color_palette <- as.character(df_c$color_palette)
    }
    rv$lc_df <- df
  })
  
  # Set working directory 
  shinyDirChoose(
    input, 
    'wd',
    roots = volumes,
    session = session
  )
  
  observe({
    if (!is.null(input$wd)) {
      rv$wd <- parseDirPath(volumes, input$wd)
    }
  })
  
  output$selected_directory <- renderText({
    if(!is.null(rv$wd)) {
      paste0("Selected output directory: ",  rv$wd)
    } else {
      "No output directory selected"
    }
  })
  
  output$print_output_dir <- renderPrint({
    if(!is.null(rv$wd)) {
      cat(paste(rv$wd))
    } else {
      cat(tr("ph_print_wd", current_lang()))
    }
  })
  
  # Set transition matrix directory
  shinyDirChoose(
    input, 
    'tm_path',
    roots = volumes,
    session = session
  )
  
  observe({
    if (!is.null(input$tm_path)) {
      parsed <- parseDirPath(volumes, input$tm_path)
      if (length(parsed) > 0 && nzchar(parsed[1])) {
        rv$tm_path <- parsed
      }
    }
  })
  
  output$print_tm_dir <- renderPrint({
    if(!is.null(rv$tm_path)) {
      cat(paste(rv$tm_path))
    } else {
      cat(tr("ph_print_tm_dir", current_lang()))
    }
  })
  
  # Set dcf directory
  shinyDirChoose(
    input, 
    'dcf_path',
    roots = volumes,
    session = session
  )
  
  observe({
    if (!is.null(input$dcf_path)) {
      parsed <- parseDirPath(volumes, input$dcf_path)
      if (length(parsed) > 0 && nzchar(parsed[1])) {
        rv$dcf_path <- parsed
      }
    }
  })
  
  output$print_dcf_dir <- renderPrint({
    if(!is.null(rv$dcf_path)) {
      cat(paste(rv$dcf_path))
    } else {
      cat(tr("ph_print_dcf_dir", current_lang()))
    }
  })
  
  # Set DINAMICA Path
  shinyDirChoose(
    input, 
    'dinamica_path',
    roots = volumes,
    session = session
  )
  
  observe({
    if (!is.null(input$dinamica_path) && !identical(parseDirPath(volumes, input$dinamica_path), character(0))) {
      rv$dinamica_path <- parseDirPath(volumes, input$dinamica_path)
    } else if (is.null(rv$dinamica_path)) {
      program_files <- c("C:/Program Files/", "C:/Program Files (x86)/")
      dinamica_dirs <- list.files(program_files, pattern = "^Dinamica EGO", full.names = TRUE, recursive = FALSE)
      
      if (length(dinamica_dirs) == 0) {
        showNotification("No DINAMICA EGO installation found.", type = "error")
        rv$dinamica_path <- NULL
      } else {
        rv$dinamica_path <- sort(dinamica_dirs, decreasing = TRUE)[1]
      }
    }
  })
  
  output$dinamica_path <- renderText({
    if(!is.null(rv$dinamica_path)) {
      paste0("Selected DINAMICA path: ",  rv$dinamica_path)
    } else {
      "No DINAMICA EGO path selected (Optional)"
    }
  })
  
  output$print_dinamica_path <- renderPrint({
    if(!is.null(rv$dinamica_path)) {
      cat(paste(rv$dinamica_path))
    } else {
      cat(tr("ph_print_dinamica", current_lang()))
    }
  })
  
  # Function to rename uploaded file
  rename_uploaded_file <- function(input_file) {
    if (is.null(input_file)) return(NULL)
    
    old_path <- input_file$datapath
    new_path <- file.path(dirname(old_path), input_file$name)
    file.rename(old_path, new_path)
    return(new_path)
  }
  
  #### Click-to-open help modals ####
  lapply(names(alloc_help_texts), function(id) {
    observeEvent(input[[paste0("alloc_help_", id)]], {
      lang <- current_lang()
      title_key <- paste0("help_", id, "_title")
      body_key  <- paste0("help_", id, "_body")
      
      modal_title <- tr(title_key, lang)
      modal_body  <- tr(body_key, lang)
      
      if (modal_title == title_key && id %in% names(alloc_help_texts)) {
        modal_title <- alloc_help_texts[[id]]$title
        modal_body  <- alloc_help_texts[[id]]$body
      }
      
      showModal(modalDialog(
        title = tagList(icon("circle-info"), " ", modal_title),
        HTML(modal_body),
        easyClose = TRUE,
        footer = modalButton(tr("btn_close", lang)),
        size = "m"
      ))
    })
  })
  
  # Allocate Transitions
  observe({
    if (isTRUE(input$alloc_custom)) {
      shinyjs::removeClass("alloc_params_wrapper", "alloc-disabled")
    } else {
      shinyjs::addClass("alloc_params_wrapper", "alloc-disabled")
    }
  })
  
  # Dynamic feedback for patch size ha -> pixel conversion
  output$alloc_pixel_info <- renderUI({
    lang <- current_lang()
    if (!is.null(rv$map1_file)) {
      msg <- sprintf(tr("info_pixel_res_detected", lang), rv$pixel_resolution_m, rv$cell_area_ha)
      tags$div(
        class = "alert alert-info py-1 px-2 mb-2", style = "font-size: 12px; margin-top: 5px;",
        msg
      )
    } else {
      tags$div(
        class = "alert alert-secondary py-1 px-2 mb-2", style = "font-size: 12px; margin-top: 5px;",
        tr("info_pixel_res_default", lang)
      )
    }
  })
  
  .calc_px_badge <- function(val_ha, cell_ha, is_variance = FALSE) {
    if (is.null(val_ha) || is.na(val_ha) || val_ha < 0) return(NULL)
    if (!is_variance && val_ha <= 0) return(NULL)
    px <- if (is_variance) max(0, round(val_ha / cell_ha)) else max(1, round(val_ha / cell_ha))
    tags$div(style = "font-size: 11px; color: #0d6efd; font-weight: 600; margin-top: -2px; margin-bottom: 6px;",
             sprintf("\u2248 %s px", format(px, big.mark = ",")))
  }
  
  output$feedback_exp_mean <- renderUI({ .calc_px_badge(input$alloc_exp_mean, rv$cell_area_ha, is_variance = FALSE) })
  output$feedback_exp_var  <- renderUI({ .calc_px_badge(input$alloc_exp_var, rv$cell_area_ha, is_variance = TRUE) })
  output$feedback_gen_mean <- renderUI({ .calc_px_badge(input$alloc_gen_mean, rv$cell_area_ha, is_variance = FALSE) })
  output$feedback_gen_var  <- renderUI({ .calc_px_badge(input$alloc_gen_var, rv$cell_area_ha, is_variance = TRUE) })

  
  # Generate template
  observeEvent(input$generate_alloc_template, {
    if (is.null(rv$lc_df)) {
      showNotification(
        "Please upload the Land Use/Cover Lookup Table (CSV) first.",
        type = "warning", duration = 5
      )
      return()
    }
    rv$alloc_template <- make_alloc_trans_template(rv$lc_df)
    showNotification(
      "Template generated. Click 'Download Template' to save it.",
      type = "message", duration = 5
    )
  })
  
  # Download template (xlsx)
  output$download_alloc_template <- downloadHandler(
    filename = function() {
      paste0("allocate_transitions_template_", Sys.Date(), ".xlsx")
    },
    content = function(file) {
      tmpl <- rv$alloc_template
      if (is.null(tmpl)) {
        if (is.null(rv$lc_df)) {
          showNotification(
            "Please upload the Land Use/Cover Lookup Table (CSV) first.",
            type = "warning", duration = 5
          )
          openxlsx::write.xlsx(data.frame(), file)
          return()
        }
        tmpl <- make_alloc_trans_template(rv$lc_df)
        rv$alloc_template <- tmpl
      }
      openxlsx::write.xlsx(tmpl, file)
    }
  )
  
  # Parse override upload 
  observeEvent(input$alloc_override_file, {
    f <- input$alloc_override_file
    if (is.null(f)) {
      rv$alloc_override_df <- NULL
      return()
    }
    
    df <- tryCatch({
      read_table_flexible(f$datapath)
    }, error = function(e) {
      showNotification(paste("Error reading file:", e$message),
                       type = "error", duration = 6)
      NULL
    })
    
    if (is.null(df)) {
      rv$alloc_override_df <- NULL
      return()
    }
    
    required <- c("from_id", "to_id",
                  "percent", "exp_mean", "exp_var", "exp_iso",
                  "gen_mean", "gen_var", "gen_iso")
    missing_cols <- setdiff(required, names(df))
    if (length(missing_cols) > 0) {
      showNotification(
        paste("Template is missing required columns:",
              paste(missing_cols, collapse = ", ")),
        type = "error", duration = 6
      )
      rv$alloc_override_df <- NULL
      return()
    }
    
    # Coerce id columns to integer
    df$from_id <- as.integer(df$from_id)
    df$to_id   <- as.integer(df$to_id)
    
    rv$alloc_override_df <- df
    showNotification(
      "Override template loaded. Non-empty cells will override inputs and defaults.",
      type = "message", duration = 5
    )
  })
  
  # Auto-fill from SCIENDO Train handoff (if launched via Continue to Simulate)
  tryCatch(isolate(local({
    handoff_path <- Sys.getenv("LUMENS_SCIENDO_HANDOFF", unset = "")
    if (!nzchar(handoff_path) || !file.exists(handoff_path)) {
      fallback_path <- file.path(dirname(tempdir()), "lumens_sciendo_handoff.json")
      if (file.exists(fallback_path)) {
        age_mins <- as.numeric(difftime(Sys.time(), file.info(fallback_path)$mtime, units = "mins"))
        if (!is.na(age_mins) && age_mins <= 5) {
          handoff_path <- fallback_path
        }
      }
    }
    if (!nzchar(handoff_path) || !file.exists(handoff_path)) return()
    Sys.unsetenv("LUMENS_SCIENDO_HANDOFF")

    handoff <- tryCatch(jsonlite::fromJSON(handoff_path), error = function(e) NULL)
    tryCatch(unlink(handoff_path, force = TRUE), error = function(e) NULL)
    if (is.null(handoff)) return()

    lang <- if (!is.null(handoff$lang) && handoff$lang %in% c("en", "id")) handoff$lang else isolate(current_lang())
    current_lang(lang)
    shiny.i18n::update_lang(lang)
    update_memory_choices(lang)
    update_temp_folder_choices(lang)

    if (!is.null(handoff$map1_file) && file.exists(handoff$map1_file)) {
      rv$map1_file <- handoff$map1_file
      tryCatch({
        r_tmp <- terra::rast(rv$map1_file)
        res_xy <- terra::res(r_tmp)
        area_ha <- (res_xy[1] * res_xy[2]) / 10000
        if (!is.na(area_ha) && area_ha > 0) {
          rv$cell_area_ha <- area_ha
          rv$pixel_resolution_m <- round(mean(res_xy), 1)
        }
      }, error = function(e) NULL)
    }

    if (!is.null(handoff$init_year) && !is.na(handoff$init_year)) {
      updateNumericInput(session, "init_year", value = as.numeric(handoff$init_year))
    }

    zt <- if (!is.null(handoff$zone_type) && handoff$zone_type %in% c("raster", "shapefile")) handoff$zone_type else "raster"
    updateRadioButtons(session, "zone_type", selected = zt)

    zone_display_name <- NULL
    if (!is.null(handoff$mapz_file) && file.exists(handoff$mapz_file)) {
      zone_display_name <- basename(handoff$mapz_file)
      if (identical(zt, "raster")) {
        rv$mapz_file <- handoff$mapz_file
      } else if (!is.null(rv$map1_file) && file.exists(rv$map1_file)) {
        tryCatch({
          zone_sf <- sf::st_read(handoff$mapz_file, quiet = TRUE)
          numeric_cols <- sapply(zone_sf, function(x) is.numeric(x) || is.factor(x) || is.character(x))
          if (sum(numeric_cols) > 0) {
            id_field <- names(zone_sf)[numeric_cols][1]
            map1_raster <- raster::raster(rv$map1_file)
            zone <- zone_sf %>%
              rasterise_multipolygon(
                raster_res = raster::res(map1_raster),
                field = id_field
              )
            zone_tif_path <- file.path(dirname(handoff$mapz_file), "planning_unit_rasterized.tif")
            raster::writeRaster(zone %>% raster::raster(), zone_tif_path, datatype = "INT1U", overwrite = TRUE)
            rv$mapz_file <- zone_tif_path
            rv$mapz_rast <- zone %>% raster::raster()
          }
        }, error = function(e) {
          showNotification(paste("Error pre-filling zone shapefile:", e$message), type = "warning", duration = 8)
        })
      }
    }

    if (!is.null(handoff$lc_path) && file.exists(handoff$lc_path)) {
      rv$lc_path <- handoff$lc_path
      df_c <- tryCatch(read_table_flexible(rv$lc_path), error = function(e) NULL)
      if (!is.null(df_c) && nrow(df_c) >= 2 && ncol(df_c) >= 2 && is_numeric_str(df_c[1, 1])) {
        df <- data.frame("ID_LC" = as.integer(as.character(df_c[, 1])))
        df$LC <- df_c[, 2]
        if ("color_palette" %in% names(df_c)) {
          df$color_palette <- as.character(df_c$color_palette)
        }
        rv$lc_df <- df
      }
    }

    if (!is.null(handoff$rc_tif) && file.exists(handoff$rc_tif) &&
        !is.null(handoff$rc_xml) && file.exists(handoff$rc_xml)) {
      rv$rc <- handoff$rc_tif
      rv$rc_xml <- handoff$rc_xml
      tryCatch({
        xml_data <- xml2::read_xml(rv$rc_xml)
        rv$zone_df <- xml_data %>%
          xml2::xml_find_all(".//PUClasses/Class") %>%
          purrr::map_df(~ tibble(
            ID = xml2::xml_attr(., "ID"),
            PU = xml2::xml_attr(., "PU")
          ))
        rv$period_value <- xml_data %>%
          xml2::xml_find_first(".//Period/Value") %>%
          xml2::xml_text() %>%
          as.numeric()
      }, error = function(e) NULL)
    }

    if (!is.null(handoff$tm_path) && dir.exists(handoff$tm_path)) {
      rv$tm_path <- handoff$tm_path
    }
    if (!is.null(handoff$dcf_path) && dir.exists(handoff$dcf_path)) {
      rv$dcf_path <- handoff$dcf_path
    }
    if (!is.null(handoff$dinamica_path) && nzchar(handoff$dinamica_path) && dir.exists(handoff$dinamica_path)) {
      rv$dinamica_path <- handoff$dinamica_path
    }
    if (!is.null(handoff$memory_allocation)) {
      updateSelectizeInput(session, "memory_allocation", selected = as.character(handoff$memory_allocation))
    }
    if (!is.null(handoff$dinamica_temp_option)) {
      updateSelectizeInput(session, "dinamica_temp_option", selected = as.character(handoff$dinamica_temp_option))
    }

    prefill_map1_name <- if (!is.null(rv$map1_file)) basename(rv$map1_file) else NULL
    prefill_lc_name   <- if (!is.null(rv$lc_path)) basename(rv$lc_path) else NULL
    prefill_rc_name   <- if (!is.null(rv$rc) && !is.null(rv$rc_xml)) {
      paste(basename(rv$rc), basename(rv$rc_xml), sep = ", ")
    } else NULL

    session$onFlushed(function() {
      set_file_text <- function(input_id, fname) {
        if (is.null(fname) || !nzchar(fname)) return()
        txt <- jsonlite::toJSON(fname, auto_unbox = TRUE)
        shinyjs::runjs(sprintf(
          "(function(){
            var $fg = $('[id=\"%s\"]').closest('.form-group');
            $fg.find('input[type=text]').val(%s);
            var $prog = $fg.find('.shiny-file-input-progress');
            $prog.css('visibility', 'visible').show();
            $prog.find('.progress-bar').css('width', '100%%').text('Upload complete');
          })();",
          input_id, txt
        ))
      }

      if (!is.null(prefill_map1_name)) set_file_text("map1_file", prefill_map1_name)
      if (!is.null(zone_display_name)) set_file_text("mapz_file", zone_display_name)
      if (!is.null(prefill_lc_name))   set_file_text("lc_file", prefill_lc_name)
      if (!is.null(prefill_rc_name))   set_file_text("rc_file", prefill_rc_name)

      showNotification(
        ui = tags$div(
          tags$strong(tr("notif_prefilled_title", lang)),
          tags$br(),
          tags$span(tr("notif_prefilled_body", lang))
        ),
        type = "warning",
        duration = 15,
        id = "prefill_notice"
      )
    }, once = TRUE)
  })), error = function(e) {
    showNotification(paste("Auto-fill error:", e$message), type = "error", duration = 10)
  })

  # Input validation
  iv <- InputValidator$new()
  
  iv$add_rule("map1_file", function(value) if (is.null(value) && is.null(rv$map1_file)) tr("val_map1_req", current_lang()) else NULL)
  iv$add_rule("mapz_file", function(value) if (is.null(value) && is.null(rv$mapz_file)) tr("val_mapz_req", current_lang()) else NULL)
  iv$add_rule("rc_file", function(value) if (is.null(value) && is.null(rv$rc)) tr("val_rc_req", current_lang()) else NULL)
  iv$add_rule("lc_file", function(value) if (is.null(value) && is.null(rv$lc_path)) tr("val_lc_req", current_lang()) else NULL)
  iv$add_rule("tm_path", function(value) if (is.null(value) && is.null(rv$tm_path)) tr("val_tm_req", current_lang()) else NULL)
  iv$add_rule("dcf_path", function(value) if (is.null(value) && is.null(rv$dcf_path)) tr("val_dcf_req", current_lang()) else NULL)
  iv$add_rule("wd", function(value) if (is.null(value)) tr("val_wd_req", current_lang()) else NULL)
  iv$add_rule("memory_allocation", function(value) if (is.null(value)) tr("val_memory_req", current_lang()) else NULL)
  iv$add_rule("repetition", function(value) {
    if (is.null(value) || is.na(value)) return(tr("val_provide_val", current_lang()))
    if (!is.numeric(value) || value < 1 || value != floor(value)) return(tr("val_gt_0", current_lang()))
    NULL
  })
  
  # Raster cube input validation
  iv$add_rule("rc_file", function(value) {
    if (is.null(value)) return(NULL)  
    
    has_tif <- any(grepl("\\.tif$", value$name, ignore.case = TRUE))
    has_xml <- any(grepl("\\.xml$", value$name, ignore.case = TRUE))
    
    if (!has_tif || !has_xml) {
      return(tr("val_rc_both", current_lang()))
    }
    
    NULL
  })
  
  # Only validate allocate transition parameters when the checkbox is enabled
  iv$add_rule("alloc_percent", function(value) {
    if (!isTRUE(input$alloc_custom)) return(NULL)
    if (is.null(value) || is.na(value)) return(tr("val_provide_val", current_lang()))
    if (value < 0 || value > 1) return(tr("val_between_0_1", current_lang()))
    NULL
  })
  iv$add_rule("alloc_exp_mean", function(value) {
    if (!isTRUE(input$alloc_custom)) return(NULL)
    if (is.null(value) || is.na(value)) return(tr("val_provide_val", current_lang()))
    if (value <= 0) return(tr("val_gt_0", current_lang()))
    NULL
  })
  iv$add_rule("alloc_exp_var", function(value) {
    if (!isTRUE(input$alloc_custom)) return(NULL)
    if (is.null(value) || is.na(value)) return(tr("val_provide_val", current_lang()))
    if (value < 0) return(tr("val_gte_0", current_lang()))
    NULL
  })
  iv$add_rule("alloc_exp_iso", function(value) {
    if (!isTRUE(input$alloc_custom)) return(NULL)
    if (is.null(value) || is.na(value)) return(tr("val_provide_val", current_lang()))
    if (value < 0 || value > 2) return(tr("val_between_0_2", current_lang()))
    NULL
  })
  iv$add_rule("alloc_gen_mean", function(value) {
    if (!isTRUE(input$alloc_custom)) return(NULL)
    if (is.null(value) || is.na(value)) return(tr("val_provide_val", current_lang()))
    if (value <= 0) return(tr("val_gt_0", current_lang()))
    NULL
  })
  iv$add_rule("alloc_gen_var", function(value) {
    if (!isTRUE(input$alloc_custom)) return(NULL)
    if (is.null(value) || is.na(value)) return(tr("val_provide_val", current_lang()))
    if (value < 0) return(tr("val_gte_0", current_lang()))
    NULL
  })
  iv$add_rule("alloc_gen_iso", function(value) {
    if (!isTRUE(input$alloc_custom)) return(NULL)
    if (is.null(value) || is.na(value)) return(tr("val_provide_val", current_lang()))
    if (value < 0 || value > 2) return(tr("val_between_0_2", current_lang()))
    NULL
  })
  
 # Process simulate
  observeEvent(input$processSimulate, {
    if(!iv$is_valid()) {
      iv$enable()
      showNotification(
        "Please correct the errors in the form and try again",
        id = "submit_message", type = "error")
      return()
    }
    
    showNotification("Analysis is running. Please wait...", type = "message", duration = NULL, id = "running_notification")
    
    # Prepare allocate-transition parameters
    alloc_params <- NULL
    alloc_override <- NULL
    if (isTRUE(input$alloc_custom)) {
      cell_ha <- if (!is.null(rv$cell_area_ha) && rv$cell_area_ha > 0) rv$cell_area_ha else 0.09
      alloc_params <- list(
        percent  = input$alloc_percent,
        exp_mean = max(1, round(input$alloc_exp_mean / cell_ha)),
        exp_var  = max(0, round(input$alloc_exp_var / cell_ha)),
        exp_iso  = input$alloc_exp_iso,
        gen_mean = max(1, round(input$alloc_gen_mean / cell_ha)),
        gen_var  = max(0, round(input$alloc_gen_var / cell_ha)),
        gen_iso  = input$alloc_gen_iso
      )
      alloc_override <- rv$alloc_override_df
      if (!is.null(alloc_override)) {
        for (col in c("exp_mean", "gen_mean")) {
          if (col %in% names(alloc_override)) {
            val <- alloc_override[[col]]
            alloc_override[[col]] <- ifelse(!is.na(val) & val > 0, pmax(1, round(val / cell_ha)), val)
          }
        }
        for (col in c("exp_var", "gen_var")) {
          if (col %in% names(alloc_override)) {
            val <- alloc_override[[col]]
            alloc_override[[col]] <- ifelse(!is.na(val) & val >= 0, pmax(0, round(val / cell_ha)), val)
          }
        }
      }
    }
    
    withProgress(message = "Running SCIENDO Simulate", value = 0, {
      tryCatch({
        result <- run_sciendo_simulate_process(
          lc_t1_path = rv$map1_file,
          initial_year = input$init_year,
          period_value = rv$period_value,
          lc_lookup_table_path = rv$lc_path,
          lc_lookup_table = rv$lc_df,
          zone_lookup_table = rv$zone_df,
          zone_path = rv$mapz_file,
          ers_path = rv$rc, 
          n_rep = input$repetition,
          tm_path = rv$tm_path,
          dcf_path = rv$dcf_path,
          dinamica_path = rv$dinamica_path,
          output_dir = rv$wd,
          memory_allocation = input$memory_allocation,
          temp_option = input$dinamica_temp_option,
          alloc_params = alloc_params,
          alloc_override_df = alloc_override,
          scenario_label = input$scenario_label,
          lang = current_lang(),
          progress_callback = function(value, detail) {
            setProgress(value = value, message = detail)
          }
        )
        
        rv$report_file <- result$report_file
        output$status_messages <- renderText("STATUS: Analysis completed successfully!")
        output$success_message <- renderText("Analysis completed successfully! You can now open the output folder.")
        output$error_messages <- renderText(NULL)
        removeNotification("running_notification")
        showNotification("Analysis completed successfully!", type = "message")
        shinyjs::show("openReport")
        shinyjs::show("open_output_folder")
      }, error = function(e) {
        removeNotification("running_notification")
        output$success_message <- renderText(NULL)
        if (inherits(e, "ego_temp_read_error") || is_ego_temp_read_error(e$message)) {
          lang <- current_lang()
          log_msg <- tr("err_ego_temp_read_log", lang)
          notif_msg <- tr("err_ego_temp_read_notif", lang)
          output$status_messages <- renderText(log_msg)
          output$error_messages <- renderText(log_msg)
          showNotification(notif_msg, type = "error", duration = NULL)
        } else {
          output$status_messages <- renderText(paste("Error in analysis:", e$message))
          output$error_messages <- renderText(paste("Error in analysis:", e$message))
          showNotification("Error in analysis. Please check the error messages.", type = "error")
        }
      })
    })
    
  })
  
  observeEvent(input$openReport, {
    report_path <- rv$report_file
    if (is.null(report_path) || !nzchar(report_path) || !file.exists(report_path)) {
      report_path <- paste0(rv$wd, "/sciendo_simulate_report_", Sys.Date(), ".html")
    }
    if (!file.exists(report_path) && !is.null(rv$wd) && dir.exists(rv$wd)) {
      cands <- list.files(rv$wd, pattern = "^sciendo_simulate_report_.*\\.html$", full.names = TRUE)
      if (length(cands) > 0L) {
        report_path <- cands[which.max(file.info(cands)$mtime)]
      }
    }
    if (!is.null(report_path) && file.exists(report_path)) {
      showNotification("Opening report...", type = "message")
      utils::browseURL(report_path)
    } else {
      showNotification("Report file not found.", type = "error")
    }
  })
  
  # Open output folder
  observeEvent(input$open_output_folder, {
    if (!is.null(rv$wd)) {
      if (.Platform$OS.type == "windows") {
        shell.exec(rv$wd)
      } else {
        system2("open", rv$wd)
      }
    }
  })
  
  session$onSessionEnded(function() {
    stopApp()
  })
  
  observeEvent(input$returnButton, {
    lang <- current_lang()
    shinyalert(
      title = tr("confirm_title", lang),
      text =  tr("confirm_text", lang),
      showCancelButton = TRUE,
      cancelButtonText = tr("btn_close", lang),
      confirmButtonText = "OK",
      size = "xs",
      type = "warning",
      inputId = "alert"
    )
  })
  
  observeEvent(input$alert, {
    if(input$alert) {
      js$closeWindow()
      message("Return to main menu!")  
      shinyjs::delay(1000, stopApp())
    }
  })
}

shinyApp(ui = ui, server = server)
