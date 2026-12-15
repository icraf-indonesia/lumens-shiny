library(shiny)

MODULE_PORT <- 875L
LOG_FILE_NAME <- "shinyapp.log"

launch_state <- new.env(parent = emptyenv())
launch_state$pending <- NULL
launch_state$active <- NULL
launch_state$bytes_read <- 0
launch_state$tail_running <- FALSE

is_port_open <- function(port = MODULE_PORT, host = "127.0.0.1") {
  con <- tryCatch(
    suppressWarnings(socketConnection(host = host, port = port, open = "r+", blocking = TRUE, timeout = 1)),
    error = function(e) NULL
  )
  if (is.null(con)) return(FALSE)
  close(con)
  TRUE
}

get_landing_url <- function(session) {
  cd <- session$clientData
  protocol <- cd$url_protocol
  hostname <- cd$url_hostname
  port <- cd$url_port
  pathname <- cd$url_pathname
  if (!nzchar(protocol) || !nzchar(hostname)) return("")
  port_part <- if (nzchar(port)) paste0(":", port) else ""
  paste0(protocol, "//", hostname, port_part, pathname)
}

get_module_url <- function(session, port = MODULE_PORT) {
  cd <- session$clientData
  protocol <- if (nzchar(cd$url_protocol)) cd$url_protocol else "http:"
  hostname <- if (nzchar(cd$url_hostname)) cd$url_hostname else "127.0.0.1"
  paste0(protocol, "//", hostname, ":", port, "/")
}

lumens_button <- function(id, label, abbr) {
  actionButton(
    id,
    tagList(
      tags$span(class = "btn-title", label),
      tags$span(class = "btn-abbr", abbr)
    )
  )
}

ui <- htmlTemplate("index.html",
                   button01 = lumens_button("buildButton", "Build", "Planning Unit Reconciliation - Build"),
                   button02 = lumens_button("reconcileButton", "Reconcile", "Planning Unit Reconciliation - Reconcile"),
                   button03 = lumens_button("prequesButton", "Pre-QUES", "Preliminary Quantification of Ecosystem Services"),
                   button04 = lumens_button("quescButton", "QUES-C", "Quantification of Environmental Services on Carbon"),
                   button05 = lumens_button("quesbButton", "QUES-B", "Quantification of Environmental Services on Biodiversity"),
                   button06 = lumens_button("queshButton", "QUES-H", "Quantification of Environmental Services on Hydrology"),
                   button07 = lumens_button("taProfitButton", "LU Profitability", "Land Use Profitability Analysis"),
                   button08 = lumens_button("reDescButton", "RE Descriptive", "Regional Economic Descriptive Analysis"),
                   button09 = lumens_button("reProjButton", "RE Projection", "Regional Economic Projection Analysis"),
                   button10 = lumens_button("scenarioBuilderButton", "Scenario Builder", "SCIENDO Scenario Builder"),
                   button11 = lumens_button("trainModelButton", "Train Model", "SCIENDO Train Model"),
                   button12 = lumens_button("simulateBuilderButton", "Simulate", "SCIENDO Simulate"),
                   button13 = lumens_button("lasemButton", "LaSEM", "Land Suitability Evaluation Module")
)

LUMENS_MODULES <- list(
  buildButton           = list(script = "call01.R", name = "PUR Build"),
  reconcileButton       = list(script = "call02.R", name = "PUR Reconcile"),
  prequesButton         = list(script = "call03.R", name = "Pre-QUES"),
  quescButton           = list(script = "call04.R", name = "QUES-C"),
  quesbButton           = list(script = "call05.R", name = "QUES-B"),
  queshButton           = list(script = "call06.R", name = "QUES-H"),
  taProfitButton        = list(script = "call07.R", name = "LU Profitability"),
  reDescButton          = list(script = "call08.R", name = "RE Descriptive"),
  reProjButton          = list(script = "call09.R", name = "RE Projection"),
  scenarioBuilderButton = list(script = "call10.R", name = "Scenario Builder"),
  trainModelButton      = list(script = "call11.R", name = "SCIENDO Train Model"),
  simulateBuilderButton = list(script = "call12.R", name = "SCIENDO Simulate"),
  lasemButton           = list(script = "call13.R", name = "LaSEM")
)

flush_launch_log <- function(log_file) {
  if (is.null(log_file) || !file.exists(log_file)) return(invisible(NULL))
  fsize <- file.info(log_file)$size
  if (is.na(fsize) || fsize <= launch_state$bytes_read) return(invisible(NULL))
  con <- tryCatch(file(log_file, open = "rb"), error = function(e) NULL)
  if (is.null(con)) return(invisible(NULL))
  on.exit(close(con), add = TRUE)
  if (launch_state$bytes_read > 0) seek(con, where = launch_state$bytes_read, origin = "start")
  raw_bytes <- readBin(con, what = "raw", n = as.integer(fsize - launch_state$bytes_read))
  nl_idx <- which(raw_bytes == as.raw(0x0a))
  if (length(nl_idx) == 0L) return(invisible(NULL))
  last_nl <- nl_idx[length(nl_idx)]
  txt <- rawToChar(raw_bytes[seq_len(last_nl)])
  Encoding(txt) <- "UTF-8"
  cat(gsub("\r", "", txt, fixed = TRUE), sep = "")
  utils::flush.console()
  launch_state$bytes_read <- launch_state$bytes_read + last_nl
}

append_log_footer <- function(log_file, module_name, r_script, reason = "exited") {
  if (is.null(log_file) || !file.exists(log_file)) return(invisible(NULL))
  footer <- sprintf(
    "===== [LUMENS] %s (%s) %s at %s =====",
    module_name, r_script, reason, format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  )
  tryCatch(cat(footer, "\n", file = log_file, append = TRUE, sep = ""), error = function(e) NULL)
}

start_active_log_tail <- function() {
  if (isTRUE(launch_state$tail_running)) return(invisible(NULL))
  launch_state$tail_running <- TRUE
  tick <- function() {
    active <- launch_state$active
    if (is.null(active)) {
      launch_state$tail_running <- FALSE
      return(invisible(NULL))
    }
    flush_launch_log(active$log_file)
    if (!is_port_open(MODULE_PORT)) {
      append_log_footer(active$log_file, active$module_name, active$r_script, reason = "exited")
      flush_launch_log(active$log_file)
      launch_state$active <- NULL
      launch_state$tail_running <- FALSE
    } else {
      later::later(tick, delay = 0.4)
    }
  }
  later::later(tick, delay = 0.4)
}

server <- function(input, output, session) {
  session$allowReconnect("force")
  is_polling <- reactiveVal(!is.null(launch_state$pending))

  if (!is.null(launch_state$pending)) {
    showNotification(
      paste0("Running ", launch_state$pending$module_name, "..."),
      type = "message",
      duration = NULL,
      id = "running_message"
    )
  }

  call_lumens_shiny_module <- function(r_script, module_name) {
    if (!is.null(launch_state$pending) || is_port_open(MODULE_PORT)) {
      showNotification("Another module is already starting or running.", type = "warning", duration = 4)
      return(invisible(NULL))
    }
    launch_state$active <- NULL

    showNotification(paste0("Running ", module_name, "..."), type = "message", duration = NULL, id = "running_message")

    log_file <- normalizePath(LOG_FILE_NAME, mustWork = FALSE)
    header <- sprintf(
      "===== [LUMENS] %s (%s) started at %s =====",
      module_name, r_script, format(Sys.time(), "%Y-%m-%d %H:%M:%S")
    )
    writeLines(header, log_file)
    launch_state$bytes_read <- file.info(log_file)$size

    landing_url <- get_landing_url(session)
    if (nzchar(landing_url)) {
      Sys.setenv(LUMENS_LANDING_URL = landing_url)
    }
    Sys.setenv(
      LUMENS_LAUNCH_BROWSER = "FALSE",
      LUMENS_MODULE_SCRIPT = r_script,
      LUMENS_LOG_FILE = log_file,
      LUMENS_LOG_FROM_LAUNCHER = "TRUE",
      R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep)
    )
    on.exit(
      Sys.unsetenv(c("LUMENS_LANDING_URL", "LUMENS_LAUNCH_BROWSER", "LUMENS_MODULE_SCRIPT", "LUMENS_LOG_FILE", "LUMENS_LOG_FROM_LAUNCHER", "R_LIBS")),
      add = TRUE
    )

    rscript_bin <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
    null_dev <- if (.Platform$OS.type == "windows") "NUL" else "/dev/null"

    message(sprintf("[LUMENS] Launching %s (%s)...", module_name, r_script))
    system2(
      rscript_bin,
      args = shQuote(r_script),
      stdout = "",
      stderr = "",
      stdin = null_dev,
      wait = FALSE
    )

    launch_state$pending <- list(
      module_name = module_name,
      r_script = r_script,
      started_at = Sys.time(),
      log_file = log_file
    )
    is_polling(TRUE)
  }

  observe({
    req(is_polling())
    launch <- launch_state$pending
    if (is.null(launch)) {
      removeNotification("running_message")
      is_polling(FALSE)
      return(invisible(NULL))
    }

    flush_launch_log(launch$log_file)

    if (is_port_open(MODULE_PORT)) {
      launch_state$active <- launch
      launch_state$pending <- NULL
      is_polling(FALSE)
      removeNotification("running_message")
      message(sprintf("[LUMENS] %s ready on port %d.", launch$module_name, MODULE_PORT))
      start_active_log_tail()
      session$sendCustomMessage("lumens_navigate", get_module_url(session, MODULE_PORT))
    } else if (as.numeric(difftime(Sys.time(), launch$started_at, units = "secs")) > 90) {
      append_log_footer(launch$log_file, launch$module_name, launch$r_script, reason = "timed out")
      flush_launch_log(launch$log_file)
      launch_state$pending <- NULL
      is_polling(FALSE)
      removeNotification("running_message")
      showNotification(paste0("Timed out starting ", launch$module_name, "."), type = "error", duration = 6)
    } else {
      invalidateLater(300, session)
    }
  })

  observeEvent(session$clientData$url_search, {
    search <- session$clientData$url_search
    if (!nzchar(search)) return(invisible(NULL))
    relaunch_script <- parseQueryString(search)[["relaunch"]]
    if (is.null(relaunch_script) || !nzchar(relaunch_script)) return(invisible(NULL))

    session$sendCustomMessage("lumens_clean_url", session$clientData$url_pathname)

    matched <- Filter(function(m) identical(m$script, relaunch_script), LUMENS_MODULES)
    if (length(matched) == 1L) {
      mod <- matched[[1L]]
      call_lumens_shiny_module(mod$script, mod$name)
    }
  }, once = TRUE)

  lapply(names(LUMENS_MODULES), function(btn_id) {
    mod <- LUMENS_MODULES[[btn_id]]
    observeEvent(input[[btn_id]], {
      call_lumens_shiny_module(mod$script, mod$name)
    })
  })
}

shinyApp(ui=ui, server=server)