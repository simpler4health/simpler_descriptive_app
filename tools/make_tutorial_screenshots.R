# ==============================================================================
# Tutorial screenshots for the "Tutorial" tab
# ==============================================================================
# Starts the app locally in an invisible Chrome browser (shinytest2), clicks through
# every tab like a user, draws numbered badges (1, 2, 3...) next to the buttons and
# saves one screenshot per step to www/tutorial/ (existing files are replaced).
#
# Screenshots:
#   01_overview.png                tabs and top buttons
#   02_search_faq.png              Search FAQ panel (on the Homepage)
#   03_explore_datasets.png        Explore Variable: choosing the datasets (open picker)
#   04_explore_variable.png        Explore Variable tab (several datasets selected)
#   05_explore_questionnaires.png  Questionnaires tab of Explore Variable (waves / follow-up)
#   06_explore_registry.png        Disease registry tab of Explore Variable (ICD codes)
#   07_explore_cost.png            Cost sub-tab of Explore Variable
#   08_table.png                   Table tab (stratified table)
#   09_combination_plot.png        Combination Plot tab
#
# Development tool only: it is NOT part of the app or of the Docker image
# (the folder tools/ is listed in .renvignore and .dockerignore).
#
# Requirements (only on the developer's computer):
#   install.packages(c("shinytest2", "chromote", "png"))
#   Google Chrome or Microsoft Edge installed
#
# Run from the repository folder:
#   Rscript tools/make_tutorial_screenshots.R
# ==============================================================================

library(shinytest2)

out_dir <- "www/tutorial"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# ------------------------------------------------------------------------------
# Example selections used in the screenshots (change them if a name does not exist)
# ------------------------------------------------------------------------------
ex_datasets     <- c("Olink.target96_cycl1", "FFQ2009", "cvd")  # Explore Variable: Proteomics, questionnaire, registry
ex_ffq_column   <- "FFQ2009"                                  # Questionnaire column to click
ex_table_strat  <- "participant_sex"                          # Table: Stratify by
ex_table_vars   <- c("dxa_cycl1", "dxa_cycl2", "dead")        # Table: Variables
ex_plot_vars    <- c("FFQ1987", "FFQ1997", "dxa_cycl1", "dead") # Combination Plot: Variables
ex_plot_row     <- "participant_sex"                          # Combination Plot: Row variable
ex_faq_question <- "How do I apply for data?"                 # Search FAQ

# ------------------------------------------------------------------------------
# Data key and login
# The key is read from overview_data/key_code.txt and passed as an environment
# variable, so the app does not read the file itself. SIMPLER_USER / SIMPLER_PASS
# are removed: screenshots must be taken without the login screen.
# ------------------------------------------------------------------------------
if (!nzchar(Sys.getenv("SIMPLER_DATA_KEY"))) readRenviron("overview_data/key_code.txt")
Sys.unsetenv(c("SIMPLER_USER", "SIMPLER_PASS"))
stopifnot(nchar(Sys.getenv("SIMPLER_DATA_KEY")) == 64)

# If only Microsoft Edge is installed, uncomment and adjust this line:
# Sys.setenv(CHROMOTE_CHROME = "C:/Program Files (x86)/Microsoft/Edge/Application/msedge.exe")

# ------------------------------------------------------------------------------
# JavaScript helpers injected into the page
#   tutBadge(selector, n, side): draws badge n at the first visible element matching the
#     selector. side = 'left' / 'right' (outside the element, vertically centred),
#     'top' / 'bottom' (above / below the element, horizontally centred), 'lefttop'
#     (left of the element, next to its first line) or 'at:x,y' (inside the element,
#     at fractions x and y of its width and height; used for parts of the plot image).
#     Returns false if no element was found.
#   tutClear(): removes all badges
# ------------------------------------------------------------------------------
badge_js <- "
  if (!document.getElementById('tut-badge-css')) {
    var s = document.createElement('style');
    s.id = 'tut-badge-css';
    s.textContent = '.tut-badge{position:absolute;z-index:100000;width:26px;height:26px;' +
      'border-radius:50%;background:#d9534f;color:#fff;font:bold 14px Arial,sans-serif;' +
      'display:flex;align-items:center;justify-content:center;' +
      'box-shadow:0 0 0 2px #fff,0 2px 5px rgba(0,0,0,.35);pointer-events:none;}';
    document.head.appendChild(s);
  }
  window.tutBadge = function(sel, n, side) {
    var el = $(sel).filter(':visible').first();
    if (!el.length) return false;
    var o = el.offset(), w = el.outerWidth(), h = el.outerHeight(), size = 26, gap = 4;
    var left, top;
    if (side === 'right') {
      left = o.left + w + gap;          top = o.top + h / 2 - size / 2;
    } else if (side === 'top') {
      left = o.left + w / 2 - size / 2; top = o.top - size - gap;
    } else if (side === 'bottom') {
      left = o.left + w / 2 - size / 2; top = o.top + h + gap;
    } else if (side === 'lefttop') {
      left = o.left - size - gap;       top = o.top + 4;
    } else if (side.indexOf('at:') === 0) {
      var f = side.substring(3).split(',');
      left = o.left + parseFloat(f[0]) * w - size / 2;
      top  = o.top  + parseFloat(f[1]) * h - size / 2;
    } else {
      left = o.left - size - gap;       top = o.top + h / 2 - size / 2;
    }
    $('<div class=\"tut-badge\"></div>').text(n)
      .css({left: Math.max(left, 0), top: Math.max(top, 0)})
      .appendTo('body');
    return true;
  };
  window.tutClear = function() { $('.tut-badge').remove(); };
"

# Saves a screenshot to www/tutorial/, replacing the file if it already exists
# (get_screenshot() refuses to overwrite an existing file).
# crop = "badges":  keep the top of the page down to the lowest badge plus `margin`
#                   (at least `min_height` pixels)
# crop = "content": keep the page down to the end of its content (e.g. the blue banner
#                   at the bottom) plus `margin`, without the empty space below
# crop = "none":    the whole page
# The crop is done on the PNG file with the png package.
save_screenshot <- function(app, file_name, crop = c("badges", "content", "none"),
                            margin = 80, min_height = 350) {
  crop <- match.arg(crop)
  path <- file.path(out_dir, file_name)
  if (file.exists(path)) file.remove(path)
  app$get_screenshot(path, delay = 1)

  if (crop == "none") {
    message("Saved (whole page): ", path)
    return(invisible(path))
  }

  # Bottom (in CSS pixels) of the lowest badge, or of the lowest visible element of the page
  bottom <- if (crop == "badges") {
    app$get_js("
      var m = 0;
      $('.tut-badge').each(function() { m = Math.max(m, $(this).offset().top + $(this).outerHeight()); });
      m;
    ")
  } else {
    app$get_js("
      var m = 0;
      $('body *:visible').each(function() {
        var r = this.getBoundingClientRect();
        if (r.height > 0 && r.width > 0) m = Math.max(m, r.bottom + window.scrollY);
      });
      m;
    ")
  }
  page_h   <- app$get_js("Math.max(document.documentElement.scrollHeight, document.body.scrollHeight);")
  keep_css <- max(min_height, ceiling(bottom) + margin)

  img <- png::readPNG(path)
  # The PNG can have more pixels than CSS pixels (screen scaling): convert with the ratio
  ratio <- nrow(img) / page_h
  keep  <- min(nrow(img), ceiling(keep_css * ratio))
  png::writePNG(img[seq_len(keep), , , drop = FALSE], path)
  message("Saved (cropped to ", keep, " px high): ", path)
  invisible(path)
}

# Draws all badges of one screenshot. Each element of `badges` is c(selector, side).
# Prints the selectors that were not found.
add_badges <- function(app, badges) {
  app$run_js(badge_js)
  app$run_js("tutClear();")
  for (i in seq_along(badges)) {
    sel  <- badges[[i]][1]
    side <- if (length(badges[[i]]) > 1) badges[[i]][2] else "left"
    found <- app$get_js(sprintf("tutBadge(%s, %d, %s)",
                                jsonlite::toJSON(sel, auto_unbox = TRUE), i,
                                jsonlite::toJSON(side, auto_unbox = TRUE)))
    if (!isTRUE(found)) message("  badge ", i, " not found: ", sel)
  }
}

# Removes the badges (so they do not appear in the next screenshot)
clear_badges <- function(app) app$run_js("if (window.tutClear) tutClear();")

# ------------------------------------------------------------------------------
# Start the app
# ------------------------------------------------------------------------------
message("Starting the app...")
app <- AppDriver$new(
  app_dir      = ".",
  name         = "tutorial",
  width        = 1500,
  height       = 1000,
  load_timeout = 120 * 1000,   # data decryption and package loading can take a while
  timeout      = 60 * 1000
)
on.exit(app$stop(), add = TRUE)

# Wait until all images (logos) are loaded, so they appear in the screenshots.
# If an image still fails after 30 s, the script continues anyway.
tryCatch(
  app$wait_for_js(
    "Array.from(document.images).every(function(i) { return i.complete && i.naturalWidth > 0; })",
    timeout = 30 * 1000
  ),
  error = function(e) message("  Some images were not loaded after 30 s; continuing.")
)

# ------------------------------------------------------------------------------
# Screenshot 1: overview (tabs and top buttons)
# ------------------------------------------------------------------------------
message("Overview...")
app$set_inputs(tabs = "Homepage")
app$wait_for_idle(duration = 1000)

add_badges(app, list(
  c("a[data-value='Homepage']",         "top"),    # 1 Homepage tab
  c("a[data-value='Explore Variable']", "top"),    # 2 Explore Variable tab
  c("a[data-value='Table']",            "top"),    # 3 Table tab
  c("a[data-value='Combination Plot']", "top"),    # 4 Combination Plot tab
  c("a[data-value='Tutorial']",         "top"),    # 5 Tutorial tab
  c("#chat-fab",                        "left"),   # 6 Search FAQ
  c("#howto-apply-btn",                 "left"),   # 7 How to apply for data
  c("#apply-btn",                       "left")    # 8 Apply (iLab)
))
save_screenshot(app, "01_overview.png")
clear_badges(app)

# ------------------------------------------------------------------------------
# Screenshot 2: Search FAQ (on the Homepage, with less content behind the panel)
# ------------------------------------------------------------------------------
message("Search FAQ...")
app$run_js("$('#chat-fab').click();")
app$run_js(sprintf("$('#chat-input').val(%s); $('#chat-send').click();",
                   jsonlite::toJSON(ex_faq_question, auto_unbox = TRUE)))
app$wait_for_idle(duration = 2000)

# Scroll the message area so the question is visible at the top, followed by the answer
app$run_js("
  var box = document.getElementById('chat-messages');
  var q = $('#chat-messages .chat-msg-user').last()[0];
  if (box && q) box.scrollTop = q.offsetTop - box.offsetTop - 8;
")
app$wait_for_idle(duration = 500)

add_badges(app, list(
  c("#chat-fab",                          "left"),     # 1 Search FAQ button
  c("#chat-input",                        "left"),     # 2 Type a question
  c("#chat-send",                         "bottom"),   # 3 Send (below: no space on the right)
  c("#chat-messages .chat-msg-user:last", "left"),     # 4 Your question
  c("#chat-messages .chat-msg-bot:last",  "lefttop")   # 5 Answer (next to its first line)
))
save_screenshot(app, "02_search_faq.png")
clear_badges(app)

# Close the FAQ panel before continuing
app$run_js("$('#chat-panel').css('display', 'none');")

# ------------------------------------------------------------------------------
# Explore Variable: select variables in three datasets (one basket per dataset)
# ------------------------------------------------------------------------------
message("Explore Variable...")
app$set_inputs(tabs = "Explore Variable")
app$set_inputs(main_var = ex_datasets)
app$wait_for_idle(duration = 1000)

# ------------------------------------------------------------------------------
# Screenshot 3: choosing the datasets (picker open)
# ------------------------------------------------------------------------------
message("Datasets picker...")
app$run_js("$('button[data-id=\"main_var\"]').click();")
app$wait_for_idle(duration = 1000)
add_badges(app, list(
  c("button[data-id='main_var']",                    "left"),    # 1 Datasets picker
  c(".bs-searchbox input",                           "right"),   # 2 Search a dataset
  c(".bs-actionsbox .bs-select-all",                 "left"),    # 3 Select All / Deselect All (just before Select All)
  c(".dropdown-menu.open .dropdown-header:contains('Questionnaires') .text", "right"),  # 4 Group name (next to "Questionnaires")
  c(".dropdown-menu.open li.selected a",             "right")    # 5 Selected dataset (tick)
))
save_screenshot(app, "03_explore_datasets.png", margin = 250)   # more space below: open dataset list
clear_badges(app)
app$run_js("$('button[data-id=\"main_var\"]').click();")   # close the picker
app$wait_for_idle(duration = 500)

app$click("exp_variable")
app$wait_for_idle(duration = 3000)

# Shows one sub-tab of Explore Variable (Proteomics, Questionnaires, Disease registry, Cost)
show_ev_tab <- function(label) {
  app$run_js(sprintf("$('#ev_main_tabs a[data-value=%s]').tab('show');",
                     jsonlite::toJSON(label, auto_unbox = TRUE)))
  app$wait_for_idle(duration = 1500)
}
# Clicks the first visible variable button matching the selector
click_variable <- function(selector = ".ev-var-btn") {
  app$run_js(sprintf("$(%s).filter(':visible').first().click();",
                     jsonlite::toJSON(selector, auto_unbox = TRUE)))
  app$wait_for_idle(duration = 1500)
}

show_ev_tab("Questionnaires")
click_variable(sprintf(".ev-var-btn[data-col='%s']", ex_ffq_column))
show_ev_tab("Disease registry")
click_variable()
show_ev_tab("Proteomics")
click_variable()

# ------------------------------------------------------------------------------
# Screenshot 4: Explore Variable (Proteomics tab, baskets of the three datasets)
# Numbered in the order a user works: choose -> explore -> select -> check -> download
# ------------------------------------------------------------------------------
add_badges(app, list(
  c("a.tutorial-help-link",       "left"),     # 1 How to use this tab (top of the side panel)
  c("button[data-id='main_var']", "left"),     # 2 Datasets picker
  c("#exp_variable",              "left"),     # 3 Explore variable button
  c("#ev_main_tabs",              "left"),     # 4 One tab per dataset
  c(".ev-var-btn.btn-primary",    "right"),    # 5 Selected variable (blue button)
  c(".ev-row-check",              "left"),     # 6 Row checkbox
  c(".ev-col-select-btn",         "left"),     # 7 Select column
  c(".ev-select-all-btn",         "right"),    # 8 Select / Deselect all
  c(".dataTables_length",         "left"),     # 9 Show entries
  c("#ev_basket_sidebar",         "left"),     # 10 Selected variables (one basket per dataset)
  c("[id^='ev_reset_']",          "left"),     # 11 Reset
  c("#ev_download_excel",         "left")      # 12 Download variable information
))
save_screenshot(app, "04_explore_variable.png", crop = "content", margin = 20)
clear_badges(app)

# ------------------------------------------------------------------------------
# Screenshot 5: Questionnaires tab (one column per questionnaire wave: shows in which
# waves the same variable was collected, i.e. which variables have follow-up)
# ------------------------------------------------------------------------------
message("Questionnaires...")
show_ev_tab("Questionnaires")
add_badges(app, list(
  c("#ev_main_tabs a[data-value='Questionnaires']",                   "top"),    # 1 Questionnaires tab
  c(".ev-var-btn.btn-primary",                                       "right"),  # 2 Selected variable (chosen questionnaire)
  c("tr:has(.ev-var-btn.btn-primary) .ev-var-btn.btn-secondary",     "right"),  # 3 Same variable in other waves
  c(".ev-col-select-btn",                                            "left")    # 4 Select a whole questionnaire (column)
))
save_screenshot(app, "05_explore_questionnaires.png", crop = "content", margin = 20)
clear_badges(app)

# ------------------------------------------------------------------------------
# Screenshot 6: Disease registry tab (selected disease and its ICD codes)
# ------------------------------------------------------------------------------
message("Disease registry...")
show_ev_tab("Disease registry")
add_badges(app, list(
  c("#ev_main_tabs a[data-value='Disease registry']", "top"),    # 1 Disease registry tab
  c(".ev-var-btn.btn-primary",                        "right"),  # 2 Selected disease
  c("[id$='_icd']",                                   "left")    # 3 ICD codes of the selected diseases
))
save_screenshot(app, "06_explore_registry.png", crop = "content", margin = 20)   # down to the end of the content (ICD table and banner)
clear_badges(app)

# ------------------------------------------------------------------------------
# Screenshot 7: Cost sub-tab of Explore Variable
# ------------------------------------------------------------------------------
message("Cost...")
show_ev_tab("Cost")
add_badges(app, list(
  c("#ev_main_tabs a[data-value='Cost']", "top"),   # 1 Cost tab
  c("#ev_cost_table",                     "left"),  # 2 Cost per dataset
  c("#ev_cost_total",                     "left")   # 3 Estimated total cost
))
save_screenshot(app, "07_explore_cost.png", crop = "content", margin = 20)
clear_badges(app)

# ------------------------------------------------------------------------------
# Screenshot 8: Table
# ------------------------------------------------------------------------------
message("Table...")
app$set_inputs(tabs = "Table")
app$set_inputs(main_var_tab = ex_table_strat)
app$set_inputs(var_tab = ex_table_vars)
app$click("run_table")
app$wait_for_idle(duration = 3000)

add_badges(app, list(
  c("button[data-id='main_var_tab']",  "left"),    # 1 Stratify by
  c("button[data-id='var_tab']",       "left"),    # 2 Variables
  c("#run_table",                      "left"),    # 3 Run table
  c("#table_disclaimer",               "left"),    # 4 Note: participants removed
  c("#restab thead",                   "left"),    # 5 Header: groups and N
  c("#restab tbody tr:eq(1)",          "left"),    # 6 First variable: YES n (%) (row 0 is N=...)
  c("#restab th:contains('Removed')",  "top"),     # 7 Removed* column
  c("#restab p",                       "left"),    # 8 Footnote of Removed*
  c("#download_table",                 "left")     # 9 Download table (Word)
))
save_screenshot(app, "08_table.png", crop = "content", margin = 20)
clear_badges(app)

# ------------------------------------------------------------------------------
# Screenshot 9: Combination Plot
# ------------------------------------------------------------------------------
message("Combination Plot...")
app$set_inputs(tabs = "Combination Plot")
app$set_inputs(over_var = ex_plot_vars)
app$set_inputs(over_row = ex_plot_row)
app$click("run_plot2")
app$wait_for_idle(duration = 4000)

# Badges 7-10 point to parts of the plot image: 'at:x,y' = fractions of its width (x)
# and height (y). They are placed in empty areas next to each part, so they do not
# cover bars, dots or text. Adjust the numbers if the layout of the plot changes.
add_badges(app, list(
  c("button[data-id='over_var']", "left"),           # 1 Variables (2 to 10)
  c("button[data-id='over_row']", "left"),           # 2 Row variable (colours the set size bars)
  c("button[data-id='over_col']", "left"),           # 3 Column variable (colours the intersection bars)
  c("#min_size_plot2",            "left"),           # 4 Minimum intersection size
  c("#min_degree_plot2",          "left"),           # 5 Minimum sets combined
  c("#run_plot2",                 "left"),           # 6 Run combination plot
  c("#plot2 img",                 "at:0.27,0.25"),   # 7 Intersection size (left of the y axis title)
  c("#plot2 img",                 "at:0.86,0.87"),   # 8 Matrix: dots = variables combined (below it)
  c("#plot2 img",                 "at:0.28,0.56"),   # 9 Set size (above the horizontal bars)
  c("#plot2 img",                 "at:-0.012,0.95"), # 10 Caption: Removed* (left of the text)
  c("#download_plot2",            "left")            # 11 Download combination plot (PDF)
))
save_screenshot(app, "09_combination_plot.png", crop = "content", margin = 20)  # down to the end of the content (plot, caption and banner)
clear_badges(app)

message("Done. Screenshots saved in ", out_dir)