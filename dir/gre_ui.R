## ============================================================================
##  RAISINS Growth Rate Estimation and Trend Analysis - Quick Tour  (ported from RAISINS RBD)
##  Tour options, events and look come from greyskull (raisins_run_tour);
##  only the steps and the welcome / complete / skipped boxes are this app's.
## ============================================================================

## Welcome "take a tour?" box, shown once after login (placed in gre_ui()).
gre_welcome_overlay <- function() {
  tags$div(
    id = "welcome_modal_overlay",
    onclick = "if(event.target === this) this.style.display = 'none';",
    style = "display:none; position:fixed; top:0; left:0; width:100%; height:100%;
           background:rgba(0,0,0,0.55); z-index:9999; justify-content:center;
           align-items:center;",
    tags$div(
      style = "background:#fff; border-radius:12px; padding:40px 36px; max-width:500px;
             width:90%; box-sizing:border-box; max-height:90vh; overflow:auto;
             text-align:center; box-shadow:0 8px 32px rgba(0,0,0,0.25);
             font-family:sans-serif;",

      # Dynamic greeting injected by JS
      tags$h3(id = "welcome_user_name",
              HTML("Welcome! &#128075;"),
              style = "color:#6f2c91; margin-bottom:6px;"),

      tags$h4("Welcome to RAISINS Growth Rate Estimation and Trend Analysis!",
              style = "color:#444; margin-bottom:10px; font-weight:normal;"),

      tags$p("Would you like a quick guided tour of the app before you begin?",
             style = "color:#555; font-size:14px; margin-bottom:24px;"),

      tags$div(
        actionButton(
          "welcome_skip_tour",
          HTML("&#9889; Go straight to analysis"),
          style = "flex:1 1 180px; background:#28a745; color:#ffffff; border:none;
             padding:10px 20px; border-radius:8px; font-size:14px; cursor:pointer;"
        ),
        actionButton(
          "welcome_take_tour",
          HTML("&#128506; Give me a quick tour"),
          style = "flex:1 1 180px; background:#6f2c91; color:#ffffff; border:none;
             padding:10px 20px; border-radius:8px; font-size:14px; cursor:pointer;"
        ),
        style = "display:flex; flex-wrap:wrap; gap:14px; justify-content:center;"
      )
    )
  )
}

## ============================================================================
##  RAISINS Growth Rate Estimation and Trend Analysis - Analysis tab UI  (gre_ui)
##  Layout follows RAISINS fsQCA: centred pills, the sidebar on the first pill
##  only, full-width results with one shared settings bar on the results pills.
##  Shared input IDs reused so the greyskull invoice / View Data / login wiring
##  keeps working unchanged:
##     rcbd_file1  (upload)   rcbd_submit (run)   demo_data_select (demo picker)
##     rcbd_ViewData / rcbd_instr_filecheck (View Data)   instr_bttns_FAQs (FAQs)
##     rcbd_logout (logout fab rendered by greyskull::raisins_page)
## ============================================================================

# Calculator GIF loader for results tables (RBD's rcbd_calculator_loader);
# its sizing CSS is in ui.R. Plots keep the plain spinner, as in RBD.
gre_calculator_loader <- function(output) {
  div(
    class = "rcbd-calculator-loader",
    shinycustomloader::withLoader(
      output,
      type = "image",
      loader = "https://firebasestorage.googleapis.com/v0/b/raisins-2025.firebasestorage.app/o/RAISINS_CRD%2Fcrd.GIF?alt=media",
      proxy.height = "0px"
    )
  )
}

gre_tab_download_ui <- function(key) {
  div(class = "gre-tab-export",
      radioButtons(paste0("gre_format_", key), "Document format",
        choices = c("HTML", "PDF", "Word", "Excel"), inline = TRUE),
      downloadButton(paste0("gre_download_", key), "Download this section", class = "btn-success"))
}

## ---- Small page pieces shared by the pills (same look as RAISINS fsQCA) ------
gre_results_wait <- "Complete the settings, then press 'Run Analysis!' in the sidebar. Results appear here."

# Shown on a results pill until Run has been pressed.
gre_wait_note <- function() {
  conditionalPanel("output.submitClicked !== true",
                   div(class = "alert alert-info", gre_results_wait))
}

# The shared settings bar is moved into this slot on the active results pill.
gre_bar_slot <- function() div(class = "gre-bar-slot")

# Round picture button that picks a plot, the same as iconButtonUI in RBD.
gre_icon_button <- function(id, img, label) {
  div(
    class = "gre-plot-icon",
    actionButton(
      id,
      label = HTML(sprintf(
        '<img src="%s" alt="" style="width:90%%; height:90%%; object-fit:contain; border-radius:50%%; background-color:#fef7ea; padding:10px;">',
        img)),
      `aria-label` = label,
      style = "width:100px; height:100px; border-radius:50%; background:linear-gradient(135deg,#e29e3d,#f7d59c); border:none; box-shadow:0 2px 5px rgba(0,0,0,0.2); padding:0;"
    ),
    tags$div(label, style = "font-weight:bold; margin-top:8px;")
  )
}

# The plot chosen with the picture buttons (output.gre_active_plot in gre_server).
gre_plot_panel <- function(key, ...) {
  conditionalPanel(sprintf("output.gre_active_plot == '%s'", key), ...)
}

# Buttons that move to the "Compare groups" row when a group column is used.
gre_ungrouped_only <- function(...) conditionalPanel("output.gre_grouped !== true", ...)

# Results content, shown after Run.
gre_results <- function(...) {
  conditionalPanel("output.submitClicked == true", div(class = "gre-styled-results", ...))
}

## ---- Frame styles: colours, pills and notes, as in RAISINS fsQCA ------------
gre_frame_css <- function() {
  tags$style(HTML("
/* Pills */
.nav-pills > li > a { color: #804303; }
.nav-pills > li.active > a,
.nav-pills > li.active > a:focus,
.nav-pills > li.active > a:hover { color: #000000; background-color: #f0df75; }
ul.nav-pills { display: flex !important; justify-content: center !important; flex-wrap: wrap !important; }
.tab-content > .tab-pane { padding-bottom: 90px; }
#gre_mainpanel { min-width: 0; }
/* Import and reshape: show why a file cannot be reshaped (other output errors stay hidden). */
#gre_import_status.shiny-output-error-validation { visibility: visible; color: #a94442; font-weight: 600; }

/* Plot picture buttons */
.gre-plot-group { text-align:center; font-weight:700; font-size:17px; color:#804303; margin:22px 0 12px; }
.gre-plot-icons { display:flex; flex-wrap:wrap; justify-content:center; gap:18px 10px; max-width:1000px; margin:0 auto; }
.gre-plot-icon { text-align:center; width:150px; }

/* Download bar on the results tabs, the same look as the Statistical Report's */
.gre-tab-export { margin:24px 0 8px; padding:18px 22px; border:1px solid #cbd7cd; border-radius:4px; background:#f6f8f4;
                  display:flex; align-items:center; justify-content:space-between; gap:16px 24px; flex-wrap:wrap; }
.gre-tab-export .shiny-input-container { margin-bottom:0; width:auto; }
.gre-tab-export .btn { padding:11px 22px; font-weight:600; }
@media (max-width:850px) { .gre-tab-export { justify-content:center; text-align:center; } }

/* A plot's explanation of why it cannot be drawn (other output errors stay hidden). */
.raisins-plot-canvas .shiny-output-error-validation { visibility: visible; color: #7a201b; padding: 26px 8px; height: auto !important; font-size: 15px; }
.raisins-plot-canvas .shiny-output-error-validation:before { display: none; }

/* How these were calculated */
.gre-formulas { margin:6px 0 14px; border:1px solid #e3e3e3; border-radius:6px; background:#fafafa; }
.gre-formulas > summary { cursor:pointer; padding:8px 14px; font-weight:600; color:#176603; }
.gre-formula { padding:10px 14px; border-top:1px solid #ececec; font-size:14px; }
.gre-formula-eq { overflow-x:auto; }

/* Notes and data checks */
.gre-busy { display:none; position:fixed; right:110px; bottom:22px; z-index:2000;
            background:#fff7db; border:1px solid #f0df75; border-radius:6px;
            padding:8px 14px; font-size:13px; box-shadow:0 2px 8px rgba(0,0,0,.15); }
.gre-datacheck { border:1px solid #f0d58a; background:#fffbea; border-radius:6px;
                 padding:6px 12px; margin:6px 0 10px; font-size:12px; }
.gre-datacheck.has-error { border-color:#ebccd1; background:#fdf3f3; }
.gre-datacheck-head { font-weight:bold; margin-bottom:3px; }
.gre-datacheck ul { list-style:none; padding-left:2px; margin:0; }
.gre-datacheck li { margin:3px 0; overflow-wrap:anywhere; }
.gre-chk-mark { display:inline-block; width:16px; font-weight:bold; color:#b8860b; }
.gre-datacheck.has-error .gre-chk-mark, .gre-datacheck.has-error li { color:#a94442; }
.gre-summary { display:flex; flex-wrap:wrap; gap:4px 22px; font-size:12px; color:#444;
               background:#f7f7f7; border:1px solid #e3e3e3; border-radius:4px;
               padding:6px 12px; margin-bottom:8px; }
.gre-summary b { margin-right:4px; }
.gre-compact .alert { font-size:12px; padding:6px 12px; margin-bottom:8px; }
.gre-compact .alert ul { margin:0; padding-left:16px; }
.gre-note { font-size:12px; color:#666; margin:2px 0 12px; }
.gre-help-link { margin-left:6px; font-size:15px; }
.gre-ai-row { margin-bottom:6px; }
.gre-ai-row button { margin-right:6px; }
.gre-styled-results h4 { margin-top:22px; }

/* Guided picker highlight; @keyframes violet-neon-pulse is in greyskull.css */
.brand-picker1.violet-neon-highlight button.dropdown-toggle,
.brand-picker2.violet-neon-highlight button.dropdown-toggle,
.brand-picker3.violet-neon-highlight button.dropdown-toggle {
  background-color: #b8fffa;
  color: black;
  border: 2px solid #a855f7 !important;
  box-shadow:
    0 0 0 3px #7c3aed,
    0 0 18px 6px rgba(139,92,246,0.7),
    0 0 40px 14px rgba(167,139,250,0.45) !important;
  animation: violet-neon-pulse 1s infinite alternate;
}
"))
}

## ---- Statistical Report styles, as in RAISINS fsQCA ------------------------
gre_report_css <- function() {
  tags$style(HTML(paste0(
    ".stat-report-body{max-width:1180px;margin:24px auto 36px;line-height:1.55;} ",
    ".stat-report-heading{font-family:Cambria,Georgia,serif;font-size:29px;color:#293c31;margin:0 0 10px;} ",
    ".stat-report-intro{color:#59655e;margin-bottom:24px;max-width:960px;} ",
    ".stat-report-grid{display:grid;grid-template-columns:minmax(0,1.6fr) minmax(285px,1fr);gap:24px;align-items:start;} ",
    ".stat-report-panel{border:1px solid #dce3dc;border-radius:6px;padding:20px 22px;background:#fff;min-width:0;} ",
    ".gre-report-details{max-width:1180px;margin:24px auto;gap:20px;align-items:stretch;} ",
    ".gre-report-details .stat-report-panel{min-width:0;border-radius:14px;border:1px solid #d7e5de;background:linear-gradient(155deg,#f4faf7 0%,#fff 55%);box-shadow:0 5px 18px rgba(35,76,59,.07);} ",
    ".gre-report-details .stat-report-panel legend{padding:4px 10px;border-radius:8px;background:#e7f3ec;color:#28563f;} ",
    ".gre-report-details .control-label{color:#314b3f;font-weight:600;} ",
    ".gre-report-details .form-control{border:1px solid #c9d9d0;border-radius:8px;box-shadow:none;} ",
    ".gre-report-details .form-control:focus{border-color:#388873;box-shadow:0 0 0 2px rgba(56,136,115,.16);} ",
    ".stat-report-panel legend{font-family:Cambria,Georgia,serif;font-size:19px;font-weight:600;color:#31483b;border:0;margin:0 0 4px;padding:0;width:auto;} ",
    ".stat-report-note{font-size:13px;color:#6b756f;margin-bottom:16px;} ",
    ".stat-report-tables .shiny-options-group{display:grid;grid-template-columns:repeat(2,minmax(0,1fr));gap:10px 14px;} ",
    ".stat-report-sections .shiny-options-group{display:grid;gap:9px;} ",
    ".stat-report-panel .checkbox{margin:0;padding:11px 10px;border:1px solid #e5e9e4;border-radius:4px;background:#fcfdfb;} ",
    ".stat-report-panel .checkbox:focus-within,.stat-report-panel .checkbox:hover{border-color:#a8bcae;background:#f5f8f3;} ",
    ".stat-report-panel .checkbox label{padding-left:24px;display:block;line-height:1.45;} ",
    ".stat-report-panel input[type=checkbox]{accent-color:#276344;margin-top:5px;} ",
    ".stat-report-option-title{display:block;font-size:15px;font-weight:600;color:#304338;} ",
    ".stat-report-option-description{display:block;font-size:12px;color:#738078;font-weight:400;margin-top:3px;} ",
    ".stat-report-export{margin-top:24px;padding:18px 22px;border:1px solid #cbd7cd;border-radius:4px;background:#f6f8f4;display:flex;align-items:center;justify-content:space-between;gap:24px;flex-wrap:wrap;} ",
    ".stat-report-export .shiny-input-container{margin-bottom:0;} .stat-report-export .btn{padding:11px 22px;font-weight:600;} ",
    "@media(max-width:850px){.stat-report-grid{grid-template-columns:1fr}.stat-report-export{justify-content:center}} ",
    "@media(max-width:520px){.stat-report-tables .shiny-options-group{grid-template-columns:1fr}.stat-report-panel{padding:16px}}")))
}

## ---- Browser scripts ---------------------------------------------------------
gre_frame_js <- function() {
  tags$script(HTML("
// Scroll only the Shiny app or its nearest scroll container, never the hosting page.
// Used by the error-support alert to bring the assistance form into view.
function raisinsScrollTo(el, block) {
  if (!el) return;
  var parent = el.parentElement;
  while (parent && parent !== document.body && parent !== document.documentElement) {
    var oy = window.getComputedStyle(parent).overflowY;
    if ((oy === 'auto' || oy === 'scroll') && parent.scrollHeight > parent.clientHeight) break;
    parent = parent.parentElement;
  }
  var useWindow = !parent || parent === document.body || parent === document.documentElement;
  var rect = el.getBoundingClientRect();
  var viewTop = useWindow ? 0 : parent.getBoundingClientRect().top;
  var viewH   = useWindow ? window.innerHeight : parent.clientHeight;
  var offset  = rect.top - viewTop;
  if (block === 'center') offset -= (viewH - rect.height) / 2;
  if (useWindow) {
    window.scrollTo({ top: window.pageYOffset + offset, behavior: 'smooth' });
  } else {
    parent.scrollTo({ top: parent.scrollTop + offset, behavior: 'smooth' });
  }
}

// Guided picker walk-through (as in RBD). The pickers come from renderUI, so
// retry until the element exists.
Shiny.addCustomMessageHandler('highlightControl', function(message) {
  var id = message.id;
  function tryVioletHighlight(attempts){
    if(attempts === undefined) attempts = 0;
    var sel = document.getElementById(id);
    if(sel){
      var container = sel.closest('.shiny-input-container') ||
                      sel.closest('.form-group') || sel;
      var brandWrapper = container.closest('.brand-picker1') ||
                         container.closest('.brand-picker2') ||
                         container.closest('.brand-picker3') ||
                         container;
      var btn = brandWrapper.querySelector('button.dropdown-toggle') ||
                container.querySelector('button.dropdown-toggle') ||
                brandWrapper.querySelector('button') ||
                container.querySelector('button') ||
                container;
      $('.violet-neon-highlight').removeClass('violet-neon-highlight');
      brandWrapper.classList.add('violet-neon-highlight');
      if(btn){ btn.classList.add('violet-neon-highlight'); }
      raisinsScrollTo(brandWrapper, 'center');
    } else if(attempts < 30){
      setTimeout(function(){ tryVioletHighlight(attempts+1); }, 200);
    }
  }
  tryVioletHighlight(0);
});

Shiny.addCustomMessageHandler('removeHighlight', function(message){
  $('.violet-neon-highlight').removeClass('violet-neon-highlight');
});

// Calculator loader: shinycustomloader looks for '.recalculating' when Shiny
// fires shiny:recalculating, but Shiny 1.14 adds that class afterwards, so the
// GIF never opened. Drive it from the event's own output instead.
// Deferred one tick so the other loader scripts' handlers have already run.
$(document).on('shiny:recalculating', function (e) {
  var out = $(e.target);
  if (!out.closest('.rcbd-calculator-loader').length) return;
  setTimeout(function () {
    if (!out.hasClass('recalculating')) return;
    out.siblings('.load-container').removeClass('shiny-spinner-hidden').css('display', 'block');
    out.css('visibility', 'hidden');
  }, 0);
});
$(document).on('shiny:value shiny:error', function (e) {
  var out = $(e.target);
  if (!out.closest('.rcbd-calculator-loader').length) return;
  setTimeout(function () {
    out.siblings('.load-container').css('display', 'none');
    out.css('visibility', 'visible');
  }, 0);
});

// Series is a multi-select: advance only when its dropdown closes with a choice.
$(document).on('hidden.bs.select', '#gre_series', function () {
  var selected = $('#gre_series').val();
  if(selected && selected.length > 0){
    Shiny.setInputValue('variables_dropdown_closed', Math.random());
  }
});

// 'Working...' note: appears when a calculation takes longer than a moment.
(function () {
  var timer = null;
  $(document).on('shiny:busy', function () {
    clearTimeout(timer); timer = setTimeout(function () { $('#gre_busy').fadeIn(150); }, 1200);
  });
  $(document).on('shiny:idle', function () { clearTimeout(timer); $('#gre_busy').fadeOut(150); });
})();

// Move the shared settings bar into the slot of the active pill, or park it
// (hidden) when the pill has no slot.
(function () {
  function place() {
    var pane = $('#subtabs').closest('.tabbable').find('> .tab-content > .tab-pane.active');
    var slot = pane.find('.gre-bar-slot').first();
    $('#gre_results_bar').appendTo(slot.length ? slot : $('#gre_shared_controls'));
  }
  $(document).on('shown.bs.tab', '#subtabs a[data-toggle=\"tab\"]', place);
  $(document).on('shiny:connected', function () { setTimeout(place, 0); });
})();
"))
}

gre_ui <- function() {
  fluidPage(
    titlePanel(tags$div(tags$b("Growth Rate Estimation and Trend Analysis", style = "color:#000000"))),
    # Dynamic login page----
    useShinyjs(),
    introjsUI(),
    raisins_login_card(),
    ############################### suppress warning messages
    tags$style(
      type = "text/css",
      ".shiny-output-error { visibility: hidden; }",
      ".shiny-output-error:before { visibility: hidden; }"
    ),
    tags$head(gre_frame_css(), gre_frame_js()),
    gre_welcome_overlay(),
    gre_raone_bubble(),
    div(id = "gre_busy", class = "gre-busy",
        icon("spinner", class = "fa-spin"), " Working... large data or many series can take a while."),
    # Error assistance (RAISINS error support), shown above the pills
    uiOutput("gre_support_panel"),
    uiOutput("gre_table_css"),
    ######################
    tabsetPanel(
      id = "subtabs",
      type = "pills",

      # Pill 1: sidebar (upload, columns, Run) + main panel (summary, settings)
      tabPanel("Data & Settings", value = "Setup", icon = icon("sliders-h"),
        tags$br(),
        sidebarPanel(
          id = "sidebar",
          div(style = "position: relative;",
            actionButton("gre_upload_help", label = NULL, icon = icon("circle-question"),
              class = "btn-link btn-xs", title = "Help with data upload",
              `aria-label` = "Help with data upload", style = "position: absolute; right: 0; top: 0; z-index: 1;"),
            uiOutput("uploadfile")
          ),
          uiOutput("gre_year_ui"),
          uiOutput("gre_series_ui"),
          uiOutput("gre_group_ui"),
          tags$br(),
          tags$br(),
          conditionalPanel("output.gre_can_run === true",
            div(id = "rcbd_submit_wrapper", style = "display:flex;justify-content:center;",
                actionBttn(inputId = "rcbd_submit", label = "Run Analysis!",
                           color = "danger", style = "jelly"))),
          tags$br(),
          tags$br(),
          tags$br(),
          HTML(paste(
            "<br/>",
            "<span style='font-size: small;'>Developed and maintained by:</span><br/>"
          )),
          div(
            style = "text-align: center;",
            img(src = "https://firebasestorage.googleapis.com/v0/b/raisins-2025.firebasestorage.app/o/RAISINS_CRD%2Fstatoberry.png?alt=media", width = "200px", height = "50px"),
            HTML(paste(
              "<div style='display: block;'>",
              "<a href='http://www.statoberry.com' style='font-family: \"Times New Roman\", Times, serif; color: blue; text-decoration: none;'>www.statoberry.com</a>",
              "</div>",
              "<div style='display: block; margin-top: 10px;'>",
              "<i class='fas fa-question-circle' style='color: #343aeb;'></i> Help at: <a href='mailto:statistician@statoberry.com' style='font-family: \"Times New Roman\", Times, serif; color:#343aeb'>statistician@statoberry.com</a>",
              "</div>"
            ))
          ),
          style = "background-color: #fff7db;"
        ),
        mainPanel(
          id = "gre_mainpanel",
          uiOutput("gre_selection_status"),
          uiOutput("gre_modules_ui")
        )
      ),

      tabPanel("Growth Rates", value = "Growth", icon = icon("seedling"),
        tags$br(),
        gre_bar_slot(),
        gre_wait_note(),
        gre_results(
          gre_heading("Growth rates", "growth"),
          gre_calculator_loader(uiOutput("gre_growth_table")),
          gre_tab_download_ui("growth")
        )
      ),

      tabPanel("Trend", value = "Trend", icon = icon("chart-line"),
        tags$br(),
        gre_bar_slot(),
        gre_wait_note(),
        gre_results(
          gre_heading("Trend model comparison", "trend"),
          gre_calculator_loader(uiOutput("gre_trend_table")),
          tags$hr(),
          gre_heading("Mann-Kendall test and Sen's slope", "mk"),
          uiOutput("gre_mk_intro"),
          gre_calculator_loader(uiOutput("gre_mk_table")),
          gre_tab_download_ui("trend")
        )
      ),

      tabPanel("Instability & Decomposition", value = "Instability", icon = icon("wave-square"),
        tags$br(),
        gre_bar_slot(),
        gre_wait_note(),
        gre_results(
          gre_heading("Instability", "instab"),
          gre_calculator_loader(uiOutput("gre_instab_table")),
          tags$hr(),
          gre_heading("Area-yield decomposition", "decomp"),
          gre_calculator_loader(uiOutput("gre_decomp_table")),
          gre_tab_download_ui("instability")
        )
      ),

      tabPanel("Group Comparison", value = "Groups", icon = icon("chart-bar"),
        tags$br(),
        gre_bar_slot(),
        gre_wait_note(),
        gre_results(
          gre_heading("Group comparison", "groups"),
          uiOutput("gre_group_matrix_ui"),
          uiOutput("gre_group_comparison_table"),
          gre_tab_download_ui("groups")
        )
      ),

      tabPanel("Plots & Graphs", value = "Plots", icon = icon("chart-area"),
        tags$br(),
        gre_wait_note(),
        conditionalPanel("output.submitClicked == true",
          # With a group column: one button per comparison, then the single-group figures.
          conditionalPanel("output.gre_grouped === true",
            div(class = "gre-plot-group", "Compare groups"),
            div(class = "gre-plot-icons",
              gre_icon_button("gre_compare_forest", "Interaction2.png", "Compound Growth by Group"),
              gre_icon_button("gre_compare_paths", "Interaction.png", "Group Time Series"),
              gre_icon_button("gre_compare_index", "Line.png", "Indexed Growth"),
              gre_icon_button("gre_compare_trends", "Linecon.png", "Fitted Trend for Each Group"),
              gre_icon_button("gre_compare_instab", "Dist.png", "Instability by Group"),
              gre_icon_button("gre_compare_decomp", "Bar.png", "Area-Yield Decomposition by Group"),
              gre_icon_button("gre_compare_map", "3DPlot.png", "Growth-Instability Map"),
              gre_icon_button("gre_compare_fig_growth", "Summary.png", "Compound Growth (Publication Style)")
            ),
            tags$br(),
            uiOutput("gre_plot_group_ui")
          ),
          div(class = "gre-plot-group", "Publication figures"),
          div(class = "gre-plot-icons",
            gre_icon_button("gre_show_fig_trend", "Linecon.png", "Observed and Fitted Trend"),
            gre_ungrouped_only(gre_icon_button("gre_show_fig_growth", "Summary.png", "Compound Growth")),
            gre_icon_button("gre_show_fig_instab", "Dist.png", "Instability"),
            gre_icon_button("gre_show_fig_contrib", "Bar.png", "Area-Yield Contributions")
          ),
          div(class = "gre-plot-group", "Explore and check"),
          div(class = "gre-plot-icons",
            gre_icon_button("gre_show_explore", "Pair.png", "Explore Data"),
            gre_icon_button("gre_show_trend", "Line.png", "All Fitted Trends"),
            gre_icon_button("gre_show_diag", "QQ.png", "Growth Diagnostics"),
            gre_icon_button("gre_show_decomp", "Box.png", "Decomposition")
          ),
          div(class = "gre-plot-group", "Methods from recent studies"),
          div(class = "gre-plot-icons",
            gre_icon_button("gre_show_period", "Violin.png", "Period-Wise Growth"),
            gre_ungrouped_only(gre_icon_button("gre_show_map", "3DPlot.png", "Growth-Instability Map")),
            gre_icon_button("gre_show_change", "Interaction2.png", "Change Point"),
            gre_icon_button("gre_show_ita", "Circular.png", "Innovative Trend"),
            gre_icon_button("gre_show_sen", "3DLine.png", "Sen's Slope Trend")
          ),
          tags$br(),
          gre_plot_panel("fig_trend", gre_ws_ui("fig_trend", gre_ws_titles[["fig_trend"]],
            selector = uiOutput("gre_ws_fig_trend_series_ui"))),
          gre_plot_panel("fig_growth", gre_ws_ui("fig_growth", gre_ws_titles[["fig_growth"]],
            selector = uiOutput("gre_ws_fig_growth_series_ui"))),
          gre_plot_panel("fig_instab", gre_ws_ui("fig_instab", gre_ws_titles[["fig_instab"]])),
          gre_plot_panel("fig_contrib", gre_ws_ui("fig_contrib", gre_ws_titles[["fig_contrib"]])),
          gre_plot_panel("explore", gre_ws_ui("explore", "Explore Annual Series",
            selector = tagList(
              selectInput("gre_ws_explore_kind", "Chart",
                c("Indexed trajectories" = "indexed", "Annual change heatmap" = "heatmap",
                  "Paired-series scatter" = "scatter")),
              uiOutput("gre_ws_explore_options")))),
          gre_plot_panel("trend", gre_ws_ui("trend", "Fitted Trend Plot",
            selector = uiOutput("gre_ws_trend_series_ui"),
            extra = tagList(
              selectInput("gre_ws_trend_layout", "Several series",
                c("Automatic: separate panels when their scales differ" = "auto",
                  "One shared axis" = "same", "A separate panel for each" = "panels"), selectize = FALSE),
              fluidRow(
                column(6, checkboxInput("gre_ws_trend_points", "Show observed values", TRUE)),
                column(6, checkboxInput("gre_ws_trend_fit", "Show fitted trend line", TRUE)))))),
          gre_plot_panel("diag", gre_ws_ui("diag", "Growth Diagnostics", series_labels = FALSE,
            selector = tagList(
              selectInput("gre_ws_diag_kind", "Chart",
                c("Residuals over time" = "residual", "One-year residual lag" = "lag")),
              uiOutput("gre_ws_diag_series_ui")))),
          gre_plot_panel("group", gre_ws_ui("group", "Compare Groups",
            selector = tagList(
              selectInput("gre_ws_group_kind", "Chart",
                c("Compound growth by group" = "forest", "Group time series" = "paths",
                  "Indexed growth (first common year = 100)" = "index",
                  "Fitted trend for each group" = "trends", "Instability by group" = "instab",
                  "Area-yield decomposition by group" = "decomp")),
              uiOutput("gre_ws_group_series_ui")))),
          gre_plot_panel("decomp", gre_ws_ui("decomp", "Area-Yield Decomposition",
            extra = checkboxInput("gre_ws_decomp_values", "Show values on the bars", TRUE))),
          gre_plot_panel("period", gre_ws_ui("period", gre_ws_titles[["period"]],
            selector = tagList(
              selectInput("gre_ws_period_kind", "Measure",
                c("Compound growth rate" = "cgr", "Instability (Cuddy-Della Valle)" = "cdvi")),
              uiOutput("gre_ws_period_breaks_ui")))),
          gre_plot_panel("map", gre_ws_ui("map", gre_ws_titles[["map"]],
            selector = uiOutput("gre_ws_map_series_ui"))),
          gre_plot_panel("change", gre_ws_ui("change", gre_ws_titles[["change"]], series_labels = FALSE,
            selector = uiOutput("gre_ws_change_series_ui"))),
          gre_plot_panel("ita", gre_ws_ui("ita", gre_ws_titles[["ita"]], series_labels = FALSE,
            selector = uiOutput("gre_ws_ita_series_ui"))),
          gre_plot_panel("sen", gre_ws_ui("sen", gre_ws_titles[["sen"]], series_labels = FALSE,
            selector = uiOutput("gre_ws_sen_series_ui"))),
          gre_tab_download_ui("plots")
        )
      ),

      tabPanel("Data Quality", value = "DataQuality", icon = icon("clipboard-check"),
        tags$br(),
        gre_bar_slot(),
        gre_wait_note(),
        gre_results(
          gre_heading("Coverage and exclusions", "quality"),
          uiOutput("gre_quality_table"),
          gre_tab_download_ui("quality")
        )
      ),

      ## Same flow as the fsQCA Interpretation tab: robot check, button, typewriter
      ## with Copy / Quick, and the review warning.
      tabPanel("Interpretation", value = "Interpretation", icon = icon("grav"),
        tags$br(),
        gre_wait_note(),
        conditionalPanel(
          condition = "output.submitClicked == true",
          tags$div(id = "var_AI_path_intro_gre",
            tags$h3(
              style = "color: purple; text-align: justify; font-weight: bold;",
              "Welcome to RAISINS Assistant, your personal statistical interpretation assistant!",
              gre_help_link("interpretation")),
            tags$p(style = "color: blue; text-align: justify;",
              "With RAISINS Assistant, you can receive insightful and accurate interpretations of your data. Whether you're a student, researcher, or simply looking to gain better insights from your data, RAISINS Assistant has got you covered. Click on the checkbox below to ensure you are not a robot.")
          ),
          tags$div(id = "var_checkbox_path_gre",
            checkboxInput("checkforAI_gre",
              "I'm not a robot and I have checked that on running analysis there was no error reported",
              FALSE)
          ),
          uiOutput("gre_interp_group_ui"),
          uiOutput("var_AI_path_actionbttn_gre"),
          tags$style("#output_path_typing_gre { white-space: pre-line; font-size: 14px; }"),
          tags$br(),
          conditionalPanel(
            condition = "output.gre_interpretation_ready && input.checkforAI_gre",
            uiOutput("AI_typing_path_gre"),
            wellPanel(
              tags$div(id = "output_path_typing_gre"),
              style = "background-color: #ffe8b8; border: 1px solid #ddd; border-radius: 3px; padding: 15px;"
            )
          ),
          tags$br(),
          uiOutput("var_AI_path_end_gre"),
          gre_tab_download_ui("interpretation")
        )
      ),

      ## Same structure as the fsQCA Statistical Report: heading and intro, panels
      ## side by side, export bar at the bottom.
      tabPanel("Statistical Report", value = "Report", icon = icon("file-lines"),
        gre_report_css(),
        conditionalPanel("output.submitClicked == true",
          div(class = "stat-report-body",
            tags$h3(class = "stat-report-heading", "Statistical Analysis Report", gre_help_link("report")),
            tags$p(class = "stat-report-intro",
              "Prepare a consolidated account of the growth and trend analysis: the tables you select, each with a note, the figures and a written interpretation. Font, table style and digits follow the settings bar on the results tabs."),
            div(class = "stat-report-grid gre-report-details",
              tags$fieldset(class = "stat-report-panel",
                tags$legend(icon("heading"), " Report header"),
                p(class = "stat-report-note", "Set the title, branding, and logo placement for your report."),
                textInput("gre_report_title", "Report title", placeholder = "Growth Rate Estimation and Trend Analysis Report", width = "100%"),
                radioButtons("gre_header_mode", "Branding", c("Statoberry" = "default",
                             "No header" = "none", "Custom header" = "custom"), inline = TRUE),
                conditionalPanel("input.gre_header_mode == 'custom'",
                  textInput("gre_header_text", "Organisation or report header", placeholder = "e.g. Research and Analytics Unit", width = "100%"),
                  fileInput("gre_header_logo", "Logo (optional, PNG or JPEG, up to 5 MB)",
                            accept = c("image/png", "image/jpeg", ".png", ".jpg", ".jpeg")),
                  selectInput("gre_logo_alignment", "Logo alignment", c("Left" = "left", "Center" = "center",
                              "Right" = "right"), selected = "center"))),
              tags$fieldset(class = "stat-report-panel",
                tags$legend(icon("database"), " Data provenance"),
                p(class = "stat-report-note", "Record where the data came from and how to read the values."),
                textInput("gre_report_source", "Data source or publication", width = "100%",
                          placeholder = "e.g. Annual monitoring report, 2014-2023"),
                textInput("gre_report_units", "Units by series", width = "100%",
                          placeholder = "e.g. Count: cases; Revenue: USD thousands; Rate: %"),
                textAreaInput("gre_report_changes", "Known changes in coverage or reporting definitions",
                              rows = 2, width = "100%",
                              placeholder = "e.g. Two sites were added in 2020; reporting definitions stayed the same."))),
            uiOutput("gre_report_body"))
        ),
        tags$div(style = "margin-top:16px;", gre_wait_note())
      )
    ),

    # Shared result settings: one copy, moved into the active results pill by
    # the script in gre_frame_js() so every results pill shows it.
    div(
      id = "gre_shared_controls", style = "display:none;",
      conditionalPanel(
        "output.submitClicked == true", id = "gre_results_bar",
        wellPanel(
          style = "background-color:#eef2da; border:1px solid #ddd; border-radius:3px; padding:15px;",
          uiOutput("gre_view_ui"),
          fluidRow(
            column(2, numericInput("gre_digits", "Digits after decimal", value = 3, min = 0, max = 6)),
            column(2, selectInput("gre_font", "Select Font:",
                                  choices = raisins_font_choices, selected = "cambria")),
            column(2, selectInput("gre_table_style", "Table Style:",
                                  choices = raisins_tstyle_choices, selected = raisins_tstyle_value(NULL))),
            column(3, selectInput("gre_alpha", HTML("Level of significance (&alpha;):"),
                                  choices = c("0.05", "0.01", "0.10"), selected = "0.05"))
          )
        )
      )
    )
  )
}
