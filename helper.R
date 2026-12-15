if(rmarkdown::pandoc_available() == FALSE) {
  APP_HOME <- unlist(strsplit(normalizePath(Sys.getenv("R_HOME")), "R-Portable"))[1]
  Sys.setenv(
    RSTUDIO_PANDOC = paste0(
      APP_HOME, 
      "RStudioPortable\\App\\RStudio\\bin\\pandoc"
    )
  )
}

if (!exists(".lumens_state", envir = globalenv(), inherits = FALSE)) {
  .lumens_state <- new.env(parent = emptyenv())
  .lumens_state$active_sessions <- 0L
  .lumens_state$stop_token <- 0L
  .lumens_state$explicit_close <- FALSE
  assign(".lumens_state", .lumens_state, envir = globalenv())
} else {
  .lumens_state <- get(".lumens_state", envir = globalenv(), inherits = FALSE)
}

jscode <- local({
  landing_url <- Sys.getenv("LUMENS_LANDING_URL", unset = "")
  module_script <- Sys.getenv("LUMENS_MODULE_SCRIPT", unset = "")
  relaunch_url <- if (nzchar(landing_url) && nzchar(module_script)) {
    sep <- if (grepl("\\?", landing_url)) "&" else "?"
    paste0(landing_url, sep, "relaunch=", utils::URLencode(module_script, reserved = TRUE))
  } else {
    ""
  }
  landing_json <- jsonlite::toJSON(landing_url, auto_unbox = TRUE)
  relaunch_json <- jsonlite::toJSON(relaunch_url, auto_unbox = TRUE)
  leave_action <- if (nzchar(landing_url)) {
    sprintf("window.location.replace(%s);", landing_json)
  } else {
    "window.close();"
  }
  paste0(
    "(function() {\n",
    "  var landingUrl = ", landing_json, ";\n",
    "  var relaunchUrl = ", relaunch_json, ";\n",
    "  if (!window.__lumensLifecycleAdded) {\n",
    "    window.__lumensLifecycleAdded = true;\n",
    "    window.__lumensAllowLeave = false;\n",
    "    window.__lumensUnloading = false;\n",
    "    window.addEventListener('beforeunload', function(e) {\n",
    "      if (window.__lumensAllowLeave) return;\n",
    "      if (/RStudio|QtWebEngine/i.test(navigator.userAgent)) return;\n",
    "      e.preventDefault();\n",
    "      e.returnValue = '';\n",
    "    });\n",
    "    window.addEventListener('pagehide', function() {\n",
    "      window.__lumensUnloading = true;\n",
    "      if (window.Shiny && Shiny.shinyapp && Shiny.shinyapp.$socket) {\n",
    "        try { Shiny.shinyapp.$socket.close(); } catch (e) {}\n",
    "      }\n",
    "    });\n",
    "    window.setInterval(function() {\n",
    "      if (window.__lumensAllowLeave || window.__lumensUnloading) return;\n",
    "      if (window.Shiny && Shiny.shinyapp && typeof Shiny.shinyapp.isConnected === 'function' && Shiny.shinyapp.isConnected()) {\n",
    "        try { Shiny.setInputValue('__lumens_keepalive', Date.now()); } catch (e) {}\n",
    "      }\n",
    "    }, 25000);\n",
    "    function showDisconnectCard() {\n",
    "      if (window.__lumensAllowLeave || window.__lumensUnloading) return;\n",
    "      if (document.getElementById('lumens-disconnect-card')) return;\n",
    "      var wrap = document.createElement('div');\n",
    "      wrap.id = 'lumens-disconnect-card';\n",
    "      wrap.setAttribute('style', 'position:fixed;inset:0;z-index:999999;display:flex;align-items:center;justify-content:center;pointer-events:auto;font-family:-apple-system,BlinkMacSystemFont,\"Segoe UI\",Roboto,Arial,sans-serif;');\n",
    "      var card = document.createElement('div');\n",
    "      card.setAttribute('style', 'background:#ffffff;color:#1e293b;border:1px solid #e2e8f0;border-radius:12px;padding:24px 28px;max-width:400px;width:90%;box-shadow:0 12px 32px rgba(0,0,0,0.25);text-align:center;');\n",
    "      var title = document.createElement('h4');\n",
    "      title.textContent = 'Session Disconnected';\n",
    "      title.setAttribute('style', 'margin:0 0 8px 0;font-size:18px;font-weight:600;color:#0f172a;');\n",
    "      var msg = document.createElement('p');\n",
    "      msg.textContent = 'Connection to the module was interrupted. Return to the main menu or reload the module to continue.';\n",
    "      msg.setAttribute('style', 'margin:0 0 18px 0;font-size:13px;line-height:1.5;color:#475569;');\n",
    "      var btns = document.createElement('div');\n",
    "      btns.setAttribute('style', 'display:flex;gap:10px;justify-content:center;flex-wrap:wrap;');\n",
    "      if (landingUrl) {\n",
    "        var backBtn = document.createElement('button');\n",
    "        backBtn.type = 'button';\n",
    "        backBtn.textContent = 'Return to Main Menu';\n",
    "        backBtn.setAttribute('style', 'background:#096456;color:#ffffff;border:none;border-radius:6px;padding:8px 16px;font-size:13px;font-weight:500;cursor:pointer;');\n",
    "        backBtn.onclick = function() { window.__lumensAllowLeave = true; window.location.replace(landingUrl); };\n",
    "        btns.appendChild(backBtn);\n",
    "      }\n",
    "      var reloadBtn = document.createElement('button');\n",
    "      reloadBtn.type = 'button';\n",
    "      reloadBtn.textContent = 'Reload Module';\n",
    "      reloadBtn.setAttribute('style', 'background:#f1f5f9;color:#1e293b;border:1px solid #cbd5e1;border-radius:6px;padding:8px 16px;font-size:13px;font-weight:500;cursor:pointer;');\n",
    "      reloadBtn.onclick = function() {\n",
    "        fetch(window.location.href, { method: 'HEAD', cache: 'no-store' }).then(function() {\n",
    "          window.__lumensAllowLeave = true;\n",
    "          window.location.reload();\n",
    "        }).catch(function() {\n",
    "          if (relaunchUrl) {\n",
    "            window.__lumensAllowLeave = true;\n",
    "            window.location.replace(relaunchUrl);\n",
    "          } else {\n",
    "            msg.textContent = 'The module server stopped while inactive. Please reopen it from LUMENS.';\n",
    "            reloadBtn.style.display = 'none';\n",
    "          }\n",
    "        });\n",
    "      };\n",
    "      btns.appendChild(reloadBtn);\n",
    "      card.appendChild(title);\n",
    "      card.appendChild(msg);\n",
    "      card.appendChild(btns);\n",
    "      wrap.appendChild(card);\n",
    "      document.body.appendChild(wrap);\n",
    "    }\n",
    "    if (window.jQuery) {\n",
    "      jQuery(document).on('shiny:disconnected', function() {\n",
    "        window.setTimeout(showDisconnectCard, 300);\n",
    "      });\n",
    "      jQuery(document).on('shiny:connected', function() {\n",
    "        var el = document.getElementById('lumens-disconnect-card');\n",
    "        if (el) el.remove();\n",
    "      });\n",
    "    }\n",
    "  }\n",
    "})();\n",
    "shinyjs.closeWindow = function() {\n",
    "  window.__lumensAllowLeave = true;\n",
    "  if (window.Shiny) {\n",
    "    try { Shiny.setInputValue('__lumens_explicit_close', Date.now()); } catch (e) {}\n",
    "  }\n",
    "  setTimeout(function() { ", leave_action, " }, 60);\n",
    "}"
  )
})

# Intercept unqualified stopApp() calls in modules so a browser refresh has a
# short grace period to reconnect before shutting down the Shiny server.
stopApp <- function(returnValue = invisible()) {
  if (.lumens_state$active_sessions > 0L) {
    return(invisible(returnValue))
  }
  token <- .lumens_state$stop_token + 1L
  .lumens_state$stop_token <- token
  delay_secs <- if (isTRUE(.lumens_state$explicit_close)) 0.25 else 2.5
  later::later(function() {
    if (identical(.lumens_state$stop_token, token) && .lumens_state$active_sessions <= 0L) {
      shiny::stopApp(returnValue = returnValue)
    }
  }, delay = delay_secs)
  invisible(returnValue)
}
assign("stopApp", stopApp, envir = globalenv())

run_lumens_module <- function(app_dir, port = 875L) {
  launch_browser <- tolower(Sys.getenv("LUMENS_LAUNCH_BROWSER", unset = "true")) != "false"
  from_launcher <- identical(Sys.getenv("LUMENS_LOG_FROM_LAUNCHER", unset = ""), "TRUE")

  log_file <- Sys.getenv("LUMENS_LOG_FILE", unset = "")
  if (!nzchar(log_file)) log_file <- normalizePath("shinyapp.log", mustWork = FALSE)
  if (!from_launcher) {
    writeLines(
      sprintf("===== [LUMENS] %s started at %s =====", app_dir, format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
      log_file
    )
  }

  log_con <- file(log_file, open = "at")
  .lumens_state$log_con <- log_con
  .lumens_state$log_flush_active <- TRUE
  sink(log_con, split = !from_launcher)
  sink(log_con, type = "message")

  flush_tick <- function() {
    if (!isTRUE(.lumens_state$log_flush_active) || is.null(.lumens_state$log_con)) return(invisible(NULL))
    tryCatch(flush(.lumens_state$log_con), error = function(e) NULL)
    later::later(flush_tick, delay = 0.5)
  }
  later::later(flush_tick, delay = 0.5)

  on.exit({
    .lumens_state$log_flush_active <- FALSE
    .lumens_state$log_con <- NULL
    if (sink.number(type = "message") > 0L) tryCatch(sink(type = "message"), error = function(e) NULL)
    if (sink.number() > 0L) tryCatch(sink(), error = function(e) NULL)
    tryCatch(flush(log_con), error = function(e) NULL)
    tryCatch(close(log_con), error = function(e) NULL)
    if (!from_launcher) {
      tryCatch(
        cat(sprintf("===== [LUMENS] %s exited at %s =====\n", app_dir, format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
            file = log_file, append = TRUE, sep = ""),
        error = function(e) NULL
      )
    }
  }, add = TRUE)

  app_obj <- shiny::shinyAppDir(app_dir)
  orig_server_source <- app_obj$serverFuncSource
  app_obj$serverFuncSource <- function() {
    orig_server <- orig_server_source()
    function(input, output, session) {
      .lumens_state$active_sessions <- .lumens_state$active_sessions + 1L
      .lumens_state$stop_token <- .lumens_state$stop_token + 1L
      .lumens_state$explicit_close <- FALSE

      shiny::observeEvent(input[["__lumens_explicit_close"]], {
        .lumens_state$explicit_close <- TRUE
      }, ignoreInit = TRUE)

      session$onSessionEnded(function() {
        .lumens_state$active_sessions <- max(0L, .lumens_state$active_sessions - 1L)
      })

      if (length(formals(orig_server)) >= 3L) {
        orig_server(input, output, session)
      } else {
        orig_server(input, output)
      }
    }
  }
  shiny::runApp(app_obj, launch.browser = launch_browser, port = port)
}

substrRight <- function(x, n){
  substr(x, nchar(x)-n+1, nchar(x))
}

EOX_ATTRIBUTION <- "EOxCloudless - https://cloudless.eox.at by EOX IT Services GmbH (Contains modified Copernicus Sentinel data 2025)"
EOX_TILE_URL <- "https://tiles.maps.eox.at/wmts/1.0.0/s2cloudless-2025_3857/default/g/{z}/{y}/{x}.jpg"

#' Interactive Raster Map with Leaflet Canvas and EOxCloudless Basemap
#'
#' Renders a responsive Leaflet canvas with hardware-accelerated raster overlays,
#' EOxCloudless satellite basemap, scrollable legend, reset-zoom button, hover
#' inspection tooltip, and an optional time-stepper/slider when multiple rasters
#' are provided. Supports both categorical and continuous rasters.
#'
#' @param raster_input A `SpatRaster`/`RasterLayer` or a named list of rasters.
#' @param cat_table Optional data.frame with ID and Category columns (plus optional
#'   `color_palette` column) for categorical rasters. If `NULL`, continuous mode is used.
#' @param low_color Low-end hex color for continuous rasters.
#' @param high_color High-end hex color for continuous rasters.
#' @param legend_title Legend title (supports HTML).
#' @param layer_name Optional label shown in continuous hover tooltips.
#' @param height Map height CSS value (default `"700px"`).
#' @param container_width Map container width CSS value (default `"100%"`).
#' @param basemap_url Tile URL template for the basemap.
#' @param basemap_attr Attribution string for the basemap.
#' @param basemap_name Display label for the basemap layer.
#' @param stable_color Hex color forced for `"Stable"` / `"Stabil"` categories (default `"#D3D3D3"`).
#' @return An `htmltools::tagList` widget for R Markdown or Shiny.
#' @export
plot_interactive_raster_leaflet <- function(
    raster_input,
    cat_table = NULL,
    low_color = "#FFCC66",
    high_color = "#FF0000",
    legend_title = "Layer",
    layer_name = NULL,
    height = "700px",
    container_width = "100%",
    basemap_url = EOX_TILE_URL,
    basemap_attr = EOX_ATTRIBUTION,
    basemap_name = "EOxCloudless",
    stable_color = "#D3D3D3"
) {
  for (pkg in c("terra", "leaflet", "htmlwidgets", "htmltools", "jsonlite", "png", "xfun")) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      stop(sprintf("Package '%s' is required but not installed.", pkg))
    }
  }

  is_categorical <- !is.null(cat_table)
  if (is.null(layer_name)) layer_name <- legend_title

  if (!is.list(raster_input)) {
    raster_list <- list("Layer" = raster_input)
  } else {
    raster_list <- raster_input
  }

  years <- names(raster_list)
  if (is.null(years) || length(years) == 0) {
    years <- as.character(seq_along(raster_list))
    names(raster_list) <- years
  }
  is_multitemporal <- length(years) > 1

  # Ensure SpatRaster and reproject to EPSG:4326 if needed
  r_list_4326 <- list()
  for (yr in years) {
    r <- raster_list[[yr]]
    if (inherits(r, "RasterLayer")) {
      r <- terra::rast(r)
    }
    crs_str <- terra::crs(r, proj = TRUE)
    if (!grepl("longlat|4326", crs_str, ignore.case = TRUE)) {
      if (terra::ncol(r) > 1500 || terra::nrow(r) > 1500) {
        fact <- max(2, ceiling(max(terra::ncol(r), terra::nrow(r)) / 1000))
        r <- terra::aggregate(r, fact = fact, fun = if (is_categorical) "modal" else "mean")
      }
      r_list_4326[[yr]] <- terra::project(r, "EPSG:4326", method = if (is_categorical) "near" else "bilinear")
    } else {
      r_list_4326[[yr]] <- r
    }
  }

  raster_uris <- list()
  id_uris <- list()
  json_lookup <- "[]"
  json_palette <- "[]"
  min_val <- 0
  max_val <- 0

  if (is_categorical) {
    names(cat_table)[1] <- "ID"
    names(cat_table)[2] <- "Category"
    cat_table$ID <- as.numeric(cat_table$ID)

    all_unique <- unique(unlist(lapply(r_list_4326, function(r) unique(terra::values(r, na.rm = TRUE)))))
    cat_tbl_filtered <- cat_table[cat_table$ID %in% all_unique, ]
    cat_tbl_filtered <- cat_tbl_filtered[order(cat_tbl_filtered$ID), ]

    reclass_from <- cat_tbl_filtered$ID
    reclass_to <- seq_along(cat_tbl_filtered$ID)
    reclass_matrix <- cbind(reclass_from, reclass_to)

    levels_df <- data.frame(
      ID = reclass_to,
      Category = factor(cat_tbl_filtered$Category, levels = cat_tbl_filtered$Category)
    )

    predefined_colors <- c(
      "#3cb44b", "#ffe119", "#4363d8", "#f58231", "#911eb4", "#46f0f0", "#f032e6", "#e6194B",
      "#bcf60c", "#fabebe", "#008080", "#e6beff", "#9A6324", "#fffac8", "#800000", "#aaffc3",
      "#808000", "#ffd8b1", "#000075", "#808080", "#1F77B4", "#FF7F0E", "#40E0D0", "#6B8E23",
      "#2CA02C", "#D62728", "#9467BD", "#8C564B", "#E377C2", "#7F7F7F", "#CD5C5C", "#7B68EE",
      "#17BECF", "#BCBD22", "#FF9896", "#C5B0D5", "#C49C94", "#9C9EDE", "#AEC7E8", "#FFBB78",
      "#98DF8A", "#FF7F50", "#FFD700", "#8B0000", "#20B2AA", "#DA70D6", "#B22222", "#5F9EA0",
      "#ffffff", "#000000"
    )

    map_colors <- if ("color_palette" %in% names(cat_tbl_filtered)) {
      cat_tbl_filtered$color_palette
    } else if (nrow(cat_tbl_filtered) <= length(predefined_colors)) {
      predefined_colors[seq_len(nrow(cat_tbl_filtered))]
    } else {
      grDevices::colorRampPalette(predefined_colors)(nrow(cat_tbl_filtered))
    }

    # Always render 'Stable' or 'Stabil' in light grey
    stable_idx <- tolower(trimws(as.character(cat_tbl_filtered$Category))) %in% c("stable", "stabil")
    map_colors[stable_idx] <- stable_color

    pal_raster <- leaflet::colorFactor(palette = map_colors, domain = reclass_to, na.color = "#00000000", alpha = TRUE)
    pal_legend <- leaflet::colorFactor(palette = map_colors, domain = levels_df$Category)

    for (yr in years) {
      r_rec <- terra::classify(r_list_4326[[yr]], reclass_matrix, others = NA)
      vals <- as.numeric(terra::values(r_rec))
      nc <- terra::ncol(r_rec)
      nr <- terra::nrow(r_rec)

      cols <- pal_raster(vals)
      tileData <- as.raw(grDevices::col2rgb(cols, alpha = TRUE))
      dim(tileData) <- c(4, nc, nr)
      raster_uris[[yr]] <- xfun::base64_uri(png::writePNG(tileData), "image/png")

      is_valid <- !is.na(vals) & (vals > 0)
      id_mat <- matrix(as.raw(0), nrow = 4, ncol = length(vals))
      if (any(is_valid)) {
        v_sub <- vals[is_valid]
        id_mat[1, is_valid] <- as.raw(v_sub %% 256)
        id_mat[2, is_valid] <- as.raw((v_sub %/% 256) %% 256)
        id_mat[4, is_valid] <- as.raw(255)
      }
      dim(id_mat) <- c(4, nc, nr)
      id_uris[[yr]] <- xfun::base64_uri(png::writePNG(id_mat), "image/png")
    }

    lookup_list <- lapply(seq_len(nrow(cat_tbl_filtered)), function(i) {
      list(
        reclass_id = i,
        id = cat_tbl_filtered$ID[i],
        name = as.character(cat_tbl_filtered$Category[i]),
        color = map_colors[i]
      )
    })
    json_lookup <- jsonlite::toJSON(lookup_list, auto_unbox = TRUE)
  } else {
    all_vals <- unlist(lapply(r_list_4326, function(r) {
      v <- as.vector(terra::values(r))
      v[!is.na(v)]
    }))
    min_val <- min(all_vals, na.rm = TRUE)
    max_val <- max(all_vals, na.rm = TRUE)

    color_palette <- grDevices::colorRampPalette(c(low_color, high_color))(255)
    pal_raster <- leaflet::colorNumeric(
      palette = color_palette,
      domain = c(min_val, max_val),
      na.color = "#00000000",
      alpha = TRUE
    )
    pal_legend <- leaflet::colorNumeric(
      palette = color_palette,
      domain = c(min_val, max_val),
      na.color = "transparent"
    )
    json_palette <- jsonlite::toJSON(color_palette, auto_unbox = TRUE)

    for (yr in years) {
      r_cur <- r_list_4326[[yr]]
      vals <- as.numeric(terra::values(r_cur))
      nc <- terra::ncol(r_cur)
      nr <- terra::nrow(r_cur)

      cols <- pal_raster(vals)
      tileData <- as.raw(grDevices::col2rgb(cols, alpha = TRUE))
      dim(tileData) <- c(4, nc, nr)
      raster_uris[[yr]] <- xfun::base64_uri(png::writePNG(tileData), "image/png")

      is_valid <- !is.na(vals)
      val_mat <- matrix(as.raw(0), nrow = 4, ncol = length(vals))
      if (any(is_valid)) {
        if (max_val > min_val) {
          q <- pmin(65535L, pmax(0L, as.integer(round(((vals[is_valid] - min_val) / (max_val - min_val)) * 65535))))
        } else {
          q <- rep(0L, sum(is_valid))
        }
        val_mat[1, is_valid] <- as.raw(q %% 256)
        val_mat[2, is_valid] <- as.raw((q %/% 256) %% 256)
        val_mat[4, is_valid] <- as.raw(255)
      }
      dim(val_mat) <- c(4, nc, nr)
      id_uris[[yr]] <- xfun::base64_uri(png::writePNG(val_mat), "image/png")
    }
  }

  json_uris <- jsonlite::toJSON(raster_uris, auto_unbox = TRUE)
  json_id_uris <- jsonlite::toJSON(id_uris, auto_unbox = TRUE)

  bb <- terra::ext(r_list_4326[[1]])
  xmin_val <- unname(as.numeric(bb$xmin))
  ymin_val <- unname(as.numeric(bb$ymin))
  xmax_val <- unname(as.numeric(bb$xmax))
  ymax_val <- unname(as.numeric(bb$ymax))
  r_width <- terra::ncol(r_list_4326[[1]])
  r_height <- terra::nrow(r_list_4326[[1]])
  json_years <- jsonlite::toJSON(as.list(years), auto_unbox = TRUE)

  uid <- paste0("lumens_map_", paste0(sample(c(letters, 0:9), 8), collapse = ""))

  m <- leaflet::leaflet(
    elementId = uid,
    width = "100%",
    height = height,
    options = leaflet::leafletOptions(zoomSnap = 0.25)
  ) %>%
    leaflet::addTiles(
      urlTemplate = basemap_url,
      attribution = basemap_attr,
      group = basemap_name,
      options = leaflet::tileOptions(maxZoom = 18)
    ) %>%
    leaflet::fitBounds(
      lng1 = xmin_val, lat1 = ymin_val,
      lng2 = xmax_val, lat2 = ymax_val
    ) %>%
    leaflet::addLayersControl(
      baseGroups = basemap_name,
      options = leaflet::layersControlOptions(collapsed = FALSE)
    )

  if (is_categorical) {
    m <- m %>%
      leaflet::addLegend(
        position = "topright",
        pal = pal_legend,
        values = levels_df$Category,
        title = legend_title,
        opacity = 1
      )
  } else {
    m <- m %>%
      leaflet::addLegend(
        position = "bottomright",
        pal = pal_legend,
        values = c(min_val, max_val),
        title = legend_title,
        labFormat = leaflet::labelFormat(),
        opacity = 1
      )
  }

  m <- m %>%
    leaflet::addEasyButton(
      leaflet::easyButton(
        icon = "fa-globe",
        title = "Kembalikan ke Batas Awal (Reset Zoom)",
        onClick = leaflet::JS(sprintf(
          "function(btn, map){ map.fitBounds([[%f, %f], [%f, %f]]); }",
          ymin_val, xmin_val, ymax_val, xmax_val
        ))
      )
    )

  js_controller <- paste0("
  function(el, x) {
    var map = this;
    var uid = '", uid, "';
    var years = ", json_years, ";
    var isCategorical = ", ifelse(is_categorical, "true", "false"), ";
    var isMultitemporal = ", ifelse(is_multitemporal, "true", "false"), ";
    var lookupData = ", json_lookup, ";
    var contPalette = ", json_palette, ";
    var minVal = ", min_val, ";
    var maxVal = ", max_val, ";
    var rasterUris = ", json_uris, ";
    var idUris = ", json_id_uris, ";
    var bounds = { xmin: ", xmin_val, ", ymin: ", ymin_val, ", xmax: ", xmax_val, ", ymax: ", ymax_val, " };
    var dims = { width: ", r_width, ", height: ", r_height, " };

    window['lumensMap_' + uid] = map;
    window['lumensYears_' + uid] = years;
    window['currentYearIndex_' + uid] = 0;
    window['isPlaying_' + uid] = false;
    window['playTimer_' + uid] = null;
    window['lumensOverlays_' + uid] = {};
    window['lastHoverEvent_' + uid] = null;

    var lookupById = {};
    if (isCategorical && Array.isArray(lookupData)) {
      lookupData.forEach(function(item) {
        lookupById[item.reclass_id] = item;
      });
    }

    var yearIdPixelData = {};
    years.forEach(function(yr) {
      if (idUris[yr]) {
        var img = new Image();
        img.src = idUris[yr];
        img.onload = function() {
          var cvs = document.createElement('canvas');
          cvs.width = img.width;
          cvs.height = img.height;
          var ctx = cvs.getContext('2d', { willReadFrequently: true });
          ctx.imageSmoothingEnabled = false;
          ctx.drawImage(img, 0, 0);
          yearIdPixelData[yr] = ctx.getImageData(0, 0, img.width, img.height).data;
        };
      }
    });

    var boundsLatLng = [[bounds.ymin, bounds.xmin], [bounds.ymax, bounds.xmax]];
    years.forEach(function(yr, i) {
      var uri = rasterUris[yr];
      if (uri) {
        var overlay = L.imageOverlay(uri, boundsLatLng, {
          opacity: (i === 0 ? 0.90 : 0),
          interactive: false,
          crossOrigin: true,
          className: 'lumens-raster-overlay'
        }).addTo(map);

        window['lumensOverlays_' + uid][yr] = overlay;

        var imgEl = overlay.getElement();
        if (imgEl && i !== 0) {
          imgEl.style.opacity = '0';
          imgEl.style.visibility = 'hidden';
        }
      }
    });

    function setYearIndex(idx) {
      if (idx < 0) idx = 0;
      if (idx >= years.length) idx = years.length - 1;
      window['currentYearIndex_' + uid] = idx;
      var targetYear = years[idx];

      years.forEach(function(yr, i) {
        var ov = window['lumensOverlays_' + uid][yr];
        if (!ov) return;
        var el = ov.getElement();
        if (i === idx) {
          ov.setOpacity(0.90);
          if (el) {
            el.style.opacity = '0.90';
            el.style.visibility = 'visible';
          }
        } else {
          ov.setOpacity(0);
          if (el) {
            el.style.opacity = '0';
            el.style.visibility = 'hidden';
          }
        }
      });

      var vaYear = document.getElementById('va-year-' + uid);
      var vaSlider = document.getElementById('va-slider-' + uid);
      if (vaYear) vaYear.innerText = targetYear;
      if (vaSlider) vaSlider.value = idx;

      var tooltip = document.getElementById('lulc-hover-tooltip-' + uid);
      if (window['lastHoverEvent_' + uid] && tooltip && tooltip.style.display !== 'none') {
        updateHoverTooltip(window['lastHoverEvent_' + uid]);
      }
    }
    window['setYearIndex_' + uid] = setYearIndex;

    function togglePlay() {
      if (!isMultitemporal) return;
      var isPlaying = !window['isPlaying_' + uid];
      window['isPlaying_' + uid] = isPlaying;
      var playBtn = document.getElementById('va-play-' + uid);
      if (playBtn) {
        playBtn.innerHTML = isPlaying ? '<i class=\"fa fa-pause\"></i>' : '<i class=\"fa fa-play\"></i>';
        if (isPlaying) {
          playBtn.classList.remove('btn-play');
          playBtn.classList.add('btn-pause-active');
        } else {
          playBtn.classList.remove('btn-pause-active');
          playBtn.classList.add('btn-play');
        }
      }
      if (isPlaying) {
        if (window['playTimer_' + uid]) clearInterval(window['playTimer_' + uid]);
        window['playTimer_' + uid] = setInterval(function() {
          var curr = window['currentYearIndex_' + uid] || 0;
          setYearIndex((curr + 1) % years.length);
        }, 1500);
      } else if (window['playTimer_' + uid]) {
        clearInterval(window['playTimer_' + uid]);
        window['playTimer_' + uid] = null;
      }
    }
    window['togglePlay_' + uid] = togglePlay;

    var tooltip = document.getElementById('lulc-hover-tooltip-' + uid);
    var swatch = document.getElementById('tooltip-swatch-' + uid);
    var idBadge = document.getElementById('tooltip-id-' + uid);
    var nameBadge = document.getElementById('tooltip-name-' + uid);
    var hoverRaf = null;

    function updateHoverTooltip(e) {
      var activeYear = years[window['currentYearIndex_' + uid] || 0];
      var data = yearIdPixelData[activeYear];
      if (!data || !tooltip) return;

      var lng = e.latlng.lng;
      var lat = e.latlng.lat;

      if (lng < bounds.xmin || lng > bounds.xmax || lat < bounds.ymin || lat > bounds.ymax) {
        tooltip.style.display = 'none';
        return;
      }

      var col = Math.floor((lng - bounds.xmin) / (bounds.xmax - bounds.xmin) * dims.width);
      var row = Math.floor((bounds.ymax - lat) / (bounds.ymax - bounds.ymin) * dims.height);

      if (col < 0 || col >= dims.width || row < 0 || row >= dims.height) {
        tooltip.style.display = 'none';
        return;
      }

      var idx = (row * dims.width + col) * 4;
      if (data[idx + 3] === 0) {
        tooltip.style.display = 'none';
        return;
      }

      var code = data[idx] + (data[idx + 1] * 256);

      if (isCategorical) {
        var match = lookupById[code];
        if (!match) {
          tooltip.style.display = 'none';
          return;
        }
        swatch.style.backgroundColor = match.color;
        idBadge.style.display = 'inline-block';
        idBadge.innerText = 'ID ' + match.id;
        nameBadge.innerText = match.name;
      } else {
        var t = (maxVal > minVal) ? (code / 65535) : 0;
        var val = minVal + t * (maxVal - minVal);
        var palIdx = Math.min(contPalette.length - 1, Math.max(0, Math.round(t * (contPalette.length - 1))));
        swatch.style.backgroundColor = contPalette[palIdx] || '#ffffff';
        idBadge.style.display = 'none';
        nameBadge.innerText = val.toLocaleString(undefined, { minimumFractionDigits: 2, maximumFractionDigits: 2 });
      }

      var pt = e.containerPoint;
      tooltip.style.left = (pt.x + 16) + 'px';
      tooltip.style.top = (pt.y - 12) + 'px';
      tooltip.style.display = 'flex';
    }

    map.on('mousemove', function(e) {
      window['lastHoverEvent_' + uid] = e;
      if (e.originalEvent && (e.originalEvent.buttons > 0 || (map.dragging && map.dragging.moving()))) {
        if (tooltip) tooltip.style.display = 'none';
        return;
      }
      if (hoverRaf) cancelAnimationFrame(hoverRaf);
      hoverRaf = requestAnimationFrame(function() {
        updateHoverTooltip(e);
      });
    });

    map.on('movestart zoomstart dragstart', function() {
      if (tooltip) tooltip.style.display = 'none';
    });

    map.on('mouseout', function() {
      window['lastHoverEvent_' + uid] = null;
      if (tooltip) tooltip.style.display = 'none';
    });

    var hasFittedVisible = false;
    function refreshMapLayout() {
      var box = document.getElementById('lumens-box-' + uid);
      if (!box || box.offsetParent === null) return;
      map.invalidateSize({ animate: false });
      if (!hasFittedVisible) {
        hasFittedVisible = true;
        map.fitBounds(boundsLatLng);
      }
    }

    if (typeof ResizeObserver !== 'undefined') {
      var ro = new ResizeObserver(function() {
        refreshMapLayout();
      });
      var boxEl = document.getElementById('lumens-box-' + uid);
      if (boxEl) ro.observe(boxEl);
    }

    if (window.jQuery) {
      window.jQuery(document).on('shown.bs.tab', function() {
        setTimeout(refreshMapLayout, 50);
      });
    }
    window.addEventListener('resize', refreshMapLayout);

    setTimeout(function() {
      refreshMapLayout();
      setYearIndex(0);
    }, 120);
  }
  ")

  m <- htmlwidgets::onRender(m, js_controller)

  slider_ui <- if (is_multitemporal) {
    htmltools::tags$div(
      id = paste0("container-variant-a-", uid),
      class = "variant-a-ctrl",
      htmltools::tags$button(
        id = paste0("va-prev-", uid),
        title = "Tahun Sebelumnya (Left Arrow)",
        onclick = paste0("if(window['setYearIndex_", uid, "']) window['setYearIndex_", uid, "'](window['currentYearIndex_", uid, "'] - 1);"),
        htmltools::HTML("<i class='fa fa-chevron-left'></i>")
      ),
      htmltools::tags$span(id = paste0("va-year-", uid), class = "year-badge", years[1]),
      htmltools::tags$input(
        id = paste0("va-slider-", uid),
        type = "range",
        min = "0",
        max = as.character(length(years) - 1),
        value = "0",
        step = "1",
        oninput = paste0("if(window['setYearIndex_", uid, "']) window['setYearIndex_", uid, "'](parseInt(this.value, 10));")
      ),
      htmltools::tags$button(
        id = paste0("va-next-", uid),
        title = "Tahun Berikutnya (Right Arrow)",
        onclick = paste0("if(window['setYearIndex_", uid, "']) window['setYearIndex_", uid, "'](window['currentYearIndex_", uid, "'] + 1);"),
        htmltools::HTML("<i class='fa fa-chevron-right'></i>")
      ),
      htmltools::tags$button(
        id = paste0("va-play-", uid),
        class = "btn-play",
        title = "Putar Animasi (Spasi)",
        onclick = paste0("if(window['togglePlay_", uid, "']) window['togglePlay_", uid, "']();"),
        htmltools::HTML("<i class='fa fa-play'></i>")
      )
    )
  } else {
    NULL
  }

  widget_ui <- htmltools::tagList(
    htmltools::tags$style(htmltools::HTML("
      body {
        overflow-x: hidden;
      }
      .lumens-breakout-right-box {
        position: relative;
        width: 100%;
        max-width: 100%;
        margin: 20px 0;
      }
      .lumens-map-wrapper {
        position: relative;
        width: 100%;
        border-radius: 10px;
        overflow: hidden;
        border: 1px solid #cbd5e1;
        margin: 0;
      }
      .lumens-raster-overlay {
        image-rendering: -webkit-optimize-contrast !important;
        image-rendering: crisp-edges !important;
        image-rendering: pixelated !important;
        transition: none !important;
        animation: none !important;
      }
      .lulc-hover-tooltip {
        position: absolute;
        z-index: 2000;
        pointer-events: none;
        background: rgba(15, 23, 42, 0.94);
        backdrop-filter: blur(6px);
        color: #f8fafc;
        padding: 6px 12px;
        border-radius: 8px;
        font-size: 12px;
        box-shadow: 0 4px 20px rgba(0, 0, 0, 0.3);
        display: none;
        align-items: center;
        gap: 8px;
        border: 1px solid rgba(255, 255, 255, 0.2);
        white-space: nowrap;
      }
      .lulc-hover-tooltip .color-swatch {
        width: 13px;
        height: 13px;
        border-radius: 3px;
        border: 1px solid rgba(255,255,255,0.5);
        display: inline-block;
      }
      .lulc-hover-tooltip .id-badge {
        background: rgba(255, 255, 255, 0.22);
        padding: 1px 6px;
        border-radius: 4px;
        font-size: 11px;
        font-weight: 700;
        color: #e2e8f0;
      }
      .lulc-hover-tooltip .class-name {
        font-weight: 500;
        color: #ffffff;
      }
      .variant-a-ctrl {
        position: absolute;
        bottom: 25px;
        left: 20px;
        z-index: 1000;
        background: rgba(255, 255, 255, 0.96);
        backdrop-filter: blur(8px);
        color: #0f172a;
        padding: 7px 14px;
        border-radius: 35px;
        box-shadow: 0 8px 30px rgba(0, 0, 0, 0.2);
        display: flex;
        align-items: center;
        gap: 12px;
        border: 1px solid rgba(0, 0, 0, 0.12);
      }
      .variant-a-ctrl button {
        background: #f8fafc;
        border: 1px solid #cbd5e1;
        color: #334155;
        width: 32px;
        height: 32px;
        border-radius: 50%;
        display: flex;
        align-items: center;
        justify-content: center;
        transition: all 0.2s;
        cursor: pointer;
        font-size: 0.8rem;
      }
      .variant-a-ctrl button:hover {
        background: #2563eb;
        color: white;
        border-color: #2563eb;
        transform: scale(1.08);
      }
      .variant-a-ctrl button.btn-play {
        background: #2563eb;
        color: white;
        border-color: #2563eb;
      }
      .variant-a-ctrl button.btn-play:hover {
        background: #1d4ed8;
      }
      .variant-a-ctrl button.btn-pause-active {
        background: #ef4444 !important;
        color: white !important;
        border-color: #ef4444 !important;
      }
      .variant-a-ctrl button.btn-pause-active:hover {
        background: #dc2626 !important;
      }
      .variant-a-ctrl .year-badge {
        font-weight: 500;
        font-size: 1.15rem;
        color: #1e293b;
        letter-spacing: 0.5px;
        min-width: 55px;
        text-align: center;
      }
      .variant-a-ctrl input[type='range'] {
        width: 140px;
        accent-color: #2563eb;
        cursor: pointer;
      }
      .leaflet-control.legend, .info.legend {
        max-height: 630px !important;
        overflow-y: auto !important;
        overflow-x: hidden !important;
        background: rgba(255, 255, 255, 0.95) !important;
        backdrop-filter: blur(8px);
        padding: 12px 16px !important;
        border-radius: 10px !important;
        box-shadow: 0 6px 20px rgba(0,0,0,0.18) !important;
        border: 1px solid rgba(0,0,0,0.12) !important;
        font-size: 11.5px !important;
        line-height: 19px !important;
      }
      .info.legend::-webkit-scrollbar { width: 6px; }
      .info.legend::-webkit-scrollbar-track { background: #f1f5f9; border-radius: 4px; }
      .info.legend::-webkit-scrollbar-thumb { background: #94a3b8; border-radius: 4px; }
      .info.legend::-webkit-scrollbar-thumb:hover { background: #64748b; }
    ")),

    htmltools::tags$div(
      id = paste0("lumens-box-", uid),
      class = "lumens-breakout-right-box",
      htmltools::tags$div(
        class = "lumens-map-wrapper",
        style = paste0("width: ", container_width, "; height: ", height, ";"),
        htmltools::tags$div(
          id = paste0("lulc-hover-tooltip-", uid),
          class = "lulc-hover-tooltip",
          htmltools::tags$span(id = paste0("tooltip-swatch-", uid), class = "color-swatch"),
          htmltools::tags$span(id = paste0("tooltip-id-", uid), class = "id-badge", "ID 1"),
          htmltools::tags$span(id = paste0("tooltip-name-", uid), class = "class-name", "Class")
        ),
        slider_ui,
        m
      )
    )
  )

  return(widget_ui)
}

#' Plot Static Categorical Raster Map
#'
#' Generates a ggplot2/tidyterra static categorical raster map with a right-side
#' multi-column legend, wrapped labels, and dynamic figure sizing. When rendered
#' to HTML via knitr, returns a base64 PNG image with a Download PNG button.
#'
#' @param raster_object A categorical `SpatRaster` object.
#' @param filename Download filename for the PNG button in HTML output.
#' @param dpi Resolution in DPI (default 300).
#' @return A `ggplot` object (non-HTML) or `htmltools::tagList` (HTML).
#' @export
plot_categorical_raster <- function(raster_object, filename = "raster_plot.png",
                                    dpi = 300) {
  default_palette <- c(
    "#4E79A7", "#F28E2B", "#E15759", "#76B7B2", "#59A14F",
    "#EDC948", "#B07AA1", "#FF9DA7", "#9C755F", "#BAB0AC",
    "#86BCB6", "#FFB84D", "#A5C1DC", "#D37295", "#C4AD66",
    "#7B8D8E", "#B17B62", "#8CD17D", "#DE9D9C", "#5A5A5A",
    "#A0A0A0", "#D7B5A6", "#6D9EEB", "#E69F00", "#56B4E9",
    "#009E73", "#F0E442", "#0072B2", "#D55E00", "#CC79A7",
    "#999999", "#E51E10", "#FF7F00", "#FFFF33", "#A65628",
    "#F781BF", "#999933", "#8DD3C7", "#FFFFB3", "#BEBADA",
    "#FB8072", "#80B1D3", "#FDB462", "#B3DE69", "#FCCDE5",
    "#D9D9D9", "#BC80BD", "#CCEBC5", "#FFED6F", "#E41A1C"
  )

  cat_df <- if (length(terra::cats(raster_object)) > 0 && !is.null(terra::cats(raster_object)[[1]])) {
    terra::cats(raster_object)[[1]]
  } else {
    NULL
  }
  n_cats <- if (!is.null(cat_df)) nrow(cat_df) else 10

  has_custom_colors <- !is.null(cat_df) &&
    "color_palette" %in% names(cat_df) &&
    all(grepl("^#[0-9A-Fa-f]{6}$", cat_df$color_palette))

  palette_vals <- if (has_custom_colors) {
    cat_df$color_palette
  } else if (n_cats > length(default_palette)) {
    grDevices::colorRampPalette(default_palette)(n_cats)
  } else {
    default_palette
  }

  fill_scale <- ggplot2::scale_fill_manual(
    values = palette_vals,
    na.value = "transparent",
    na.translate = FALSE,
    labels = scales::label_wrap(30)
  )

  t_val <- terra::time(raster_object)
  plot_title <- if (!is.null(t_val) && !all(is.na(t_val))) t_val else names(raster_object)

  legend_ncol <- if (n_cats > 54) 4 else if (n_cats > 36) 3 else if (n_cats > 18) 2 else 1

  plot_lc <- ggplot2::ggplot() +
    tidyterra::geom_spatraster(data = raster_object) +
    fill_scale +
    ggplot2::coord_sf(expand = FALSE) +
    ggplot2::theme_bw() +
    ggplot2::labs(title = plot_title, fill = NULL) +
    ggplot2::guides(
      fill = ggplot2::guide_legend(
        title.position = "top",
        ncol = legend_ncol,
        keywidth = grid::unit(0.4, "cm"),
        keyheight = grid::unit(0.35, "cm")
      )
    ) +
    ggplot2::theme(
      axis.title.x = ggplot2::element_blank(),
      axis.title.y = ggplot2::element_blank(),
      axis.text.x = ggplot2::element_text(size = 8),
      axis.text.y = ggplot2::element_text(size = 8),
      panel.grid.major = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank(),
      plot.title = ggplot2::element_text(size = 14, face = "bold", hjust = 0),
      plot.margin = ggplot2::margin(t = 5, r = 5, b = 5, l = 5),
      legend.title = ggplot2::element_text(size = 11),
      legend.text = ggplot2::element_text(size = 8.5),
      legend.position = "right",
      legend.justification = c(0, 0.5),
      legend.box.spacing = grid::unit(0.4, "cm"),
      legend.margin = ggplot2::margin(0, 0, 0, 0)
    )

  if (!knitr::is_html_output()) return(plot_lc)

  tf <- tempfile(fileext = ".png")
  plot_width <- if (legend_ncol > 1) 10.5 else 9.0
  plot_height <- max(5.5, min(9.0, 4.0 + (n_cats / legend_ncol) * 0.18))
  ggplot2::ggsave(tf, plot_lc, width = plot_width, height = plot_height, dpi = dpi)
  img_data <- base64enc::dataURI(file = tf, mime = "image/png")

  htmltools::tagList(
    htmltools::tags$div(
      style = "margin-bottom:10px;",
      htmltools::tags$img(
        src = img_data,
        style = "max-width:100%; height:auto; display:block; margin-bottom:5px;"
      ),
      htmltools::tags$button(
        "Download PNG",
        onclick = sprintf(
          "var link = document.createElement('a'); link.download = '%s'; link.href = this.previousElementSibling.src; link.click();",
          filename
        ),
        style = "padding:4px 8px; font-size:0.9em;
                 background:#d3d3d3; border-radius:4px;
                 color:#333333; text-decoration:none;
                 border: none; outline: none;"
      )
    )
  )
}
