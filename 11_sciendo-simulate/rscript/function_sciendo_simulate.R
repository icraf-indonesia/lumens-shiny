# ---------------------------------------------------------------- session ---

#' Format Session Info as a Tibble
#'
#' Summarises the current R session: R version, platform/OS, library paths,
#' and locale.
#'
#' @return A tibble with columns `Category` and `Details`.
#' @importFrom tibble tibble
#' @export
format_session_info_table <- function() {
  si <- sessionInfo()
  
  r_version <- si$R.version[c("major", "minor", "year", "month", "day", "nickname")]
  r_version <- paste0(
    "R ", r_version$major, ".", r_version$minor,
    " (", r_version$year, "-", r_version$month, "-", r_version$day, ")",
    " '", r_version$nickname, "'"
  )
  
  platform_os  <- paste(si$platform, "|", si$running)
  locale_info  <- paste(strsplit(si[[3]], ";")[[1]], collapse = "<br>")
  lib_paths    <- .libPaths() |> paste(collapse = "<br>")
  
  tibble::tibble(
    Category = c("R Version", "Platform | OS", ".libPaths", "Locale"),
    Details  = c(r_version, platform_os, lib_paths, locale_info)
  )
}

#' Read Table Flexibly from CSV or Excel (.xlsx/.xls)
#'
#' Reads a data frame from a file path (.csv, .xlsx, .xls) or returns the data frame as is.
#' Handles various delimiters for CSV (comma, semicolon, tab) automatically.
#'
#' @param path_or_df Character file path or data.frame
#' @return A data.frame or NULL
#' @export
read_table_flexible <- function(path_or_df) {
  if (is.null(path_or_df)) return(NULL)
  if (is.data.frame(path_or_df)) return(as.data.frame(path_or_df, stringsAsFactors = FALSE))
  if (!is.character(path_or_df) || length(path_or_df) == 0 || !nzchar(trimws(path_or_df[1]))) return(NULL)
  
  fpath <- path_or_df[1]
  if (!file.exists(fpath)) return(NULL)
  
  ext <- tolower(tools::file_ext(fpath))
  
  # 1. Excel format (.xlsx, .xls)
  if (ext %in% c("xlsx", "xls")) {
    df_xl <- tryCatch({
      if (requireNamespace("readxl", quietly = TRUE)) {
        as.data.frame(readxl::read_excel(fpath), stringsAsFactors = FALSE)
      } else if (requireNamespace("openxlsx2", quietly = TRUE)) {
        as.data.frame(openxlsx2::read_xlsx(fpath), stringsAsFactors = FALSE)
      } else if (requireNamespace("openxlsx", quietly = TRUE)) {
        as.data.frame(openxlsx::read.xlsx(fpath), stringsAsFactors = FALSE)
      } else {
        NULL
      }
    }, error = function(e) NULL)
    if (!is.null(df_xl)) return(df_xl)
  }
  
  # 2. Delimited text / CSV format
  # Try comma-delimited first
  df <- tryCatch({
    read.csv(fpath, stringsAsFactors = FALSE, check.names = FALSE)
  }, error = function(e) NULL)
  
  # If 1 column or failed, try semicolon (European/Indonesian CSV)
  if (is.null(df) || ncol(df) < 2) {
    df_semi <- tryCatch({
      read.csv2(fpath, stringsAsFactors = FALSE, check.names = FALSE)
    }, error = function(e) NULL)
    if (!is.null(df_semi) && ncol(df_semi) >= 2) {
      df <- df_semi
    }
  }
  
  # If still 1 column or failed, try tab delimiter
  if (is.null(df) || ncol(df) < 2) {
    df_tab <- tryCatch({
      read.delim(fpath, stringsAsFactors = FALSE, check.names = FALSE)
    }, error = function(e) NULL)
    if (!is.null(df_tab) && ncol(df_tab) >= 2) {
      df <- df_tab
    }
  }
  
  # Fallback: if extension was wrong or missing, try Excel
  if (is.null(df) || ncol(df) < 2) {
    df_xl_fallback <- tryCatch({
      if (requireNamespace("readxl", quietly = TRUE)) {
        as.data.frame(readxl::read_excel(fpath), stringsAsFactors = FALSE)
      } else if (requireNamespace("openxlsx2", quietly = TRUE)) {
        as.data.frame(openxlsx2::read_xlsx(fpath), stringsAsFactors = FALSE)
      } else if (requireNamespace("openxlsx", quietly = TRUE)) {
        as.data.frame(openxlsx::read.xlsx(fpath), stringsAsFactors = FALSE)
      } else {
        NULL
      }
    }, error = function(e) NULL)
    if (!is.null(df_xl_fallback) && ncol(df_xl_fallback) >= 2) {
      df <- df_xl_fallback
    }
  }
  
  if (is.null(df)) return(NULL)
  return(as.data.frame(df, stringsAsFactors = FALSE))
}

# ------------------------------------------------------------- utilities ---

#' Install and Load Packages
#'
#' Installs any missing packages and loads all of them.
#'
#' @param package1 Character vector (or single name) of package names.
#' @param ... Additional package names.
#' @return Invisibly `NULL`; called for its side effects.
#' @export
install_load <- function(package1, ...) {
  packages <- c(package1, ...)
  for (package in packages) {
    if (!package %in% rownames(installed.packages())) {
      install.packages(package)
    }
    do.call("library", list(package))
  }
}

# --------------------------------------------------------- spatial helpers ---

#' Spatially Sync Rasters
#'
#' Aligns ("syncs") a raster to a reference raster by matching projection,
#' resolution, and extent.
#'
#' @param unsynced A `Raster` object to be aligned.
#' @param reference A `Raster` object used as the alignment reference.
#' @param method Resampling method, `"ngb"` or `"bilinear"`.
#' @param size_only Logical. If `TRUE`, resize only, using `raster_size`.
#' @param raster_size Numeric vector `c(ncol, nrow)`. Required when
#'   `size_only = TRUE`.
#' @param verbose Logical. If `TRUE`, emit progress messages.
#' @param ... Passed to `writeRaster`.
#'
#' @return A `RasterLayer`, `RasterBrick`, or `RasterStack` synced to
#'   `reference`.
#' @importFrom raster projection res bbox rotate projectExtent setExtent
#'   resample extend extent crop
#' @export
spatial_sync_raster <- function(unsynced, reference, method = "ngb",
                                size_only = FALSE, raster_size,
                                verbose = FALSE, ...) {
  if (!size_only) {
    new_projection <- projection(reference)
    old_projection <- projection(unsynced)
    new_res        <- res(reference)
    old_res        <- res(unsynced)
    new_extent     <- bbox(reference)
    old_extent     <- bbox(unsynced)
    
    if ((new_extent[1, 1] < 0 && old_extent[1, 1] >= 0) ||
        (new_extent[1, 1] >= 0 && old_extent[1, 1] < 0)) {
      if (verbose) message("Rotating...")
      unsynced_rotated <- rotate(unsynced)
    } else {
      unsynced_rotated <- unsynced
    }
    
    if (new_projection != old_projection ||
        new_res[1] != old_res[1] || new_res[2] != old_res[2]) {
      pr_extent <- projectExtent(unsynced_rotated, new_projection)
      pr_extent <- setExtent(pr_extent, extent(reference))
      res(pr_extent) <- res(reference)
      
      if (new_projection != old_projection) {
        if (verbose) message("Projecting and resampling...")
        pr <- projectRaster(unsynced_rotated, pr_extent, method = method)
      } else {
        if (verbose) message("Same projection, resampling only...")
        pr <- raster::resample(unsynced_rotated, pr_extent, method = method)
      }
    } else {
      if (verbose) message("Same projection and pixel size...")
      pr <- unsynced_rotated
    }
    
    if (verbose) message("Expanding...")
    expanded_raster <- extend(pr, reference)
    if (verbose) message("Cropping...")
    synced_raster <- crop(expanded_raster, reference)
    if (verbose) message("Fixing extents...")
    extent(synced_raster) <- extent(reference)
  } else {
    unsynced_ncol <- ncol(unsynced)
    unsynced_nrow <- nrow(unsynced)
    
    unsynced_ulx <- (raster_size[[1]] - unsynced_ncol) / 2
    unsynced_uly <- (raster_size[[2]] - unsynced_nrow) / 2
    
    extent(unsynced) <- extent(
      unsynced_ulx, unsynced_ulx + unsynced_ncol,
      unsynced_uly, unsynced_uly + unsynced_nrow
    )
    full_extent <- extent(0, raster_size[[1]], 0, raster_size[[2]])
    
    synced_raster <- extend(unsynced, full_extent)
    extent(synced_raster) <- full_extent
    res(synced_raster)    <- c(1, 1)
  }
  
  synced_raster
}

# ------------------------------------------------------- cross-tabulation ---

#' Generate a Dummy Cross-tabulation
#'
#' Cross-tabulates two data frames to build a contingency table of land
#' cover / planning unit combinations.
#'
#' @param landcover Data frame. Land cover lookup table.
#' @param zone Data frame. Zone (planning unit) lookup table.
#' @return A data frame with columns `ID_PU`, `ID_LC1`, `ID_LC2`.
#' @importFrom splitstackshape expandRows
#' @export
generate_dummy_crosstab <- function(landcover, zone) {
  if (!is.data.frame(landcover)) stop("Land cover is not a data frame")
  if (!is.data.frame(zone))      stop("Zone is not a data frame")
  
  n_lc <- nrow(landcover)
  n_pu <- nrow(zone)
  
  dummy1 <- data.frame(nPU = zone[, 1], divider = n_lc * n_lc)
  dummy1 <- expandRows(dummy1, "divider")
  
  dummy2 <- data.frame(nT1 = landcover[, 1], divider = n_lc)
  dummy2 <- expandRows(dummy2, "divider")
  dummy2 <- data.frame(nT1 = rep(dummy2$nT1, n_pu))
  
  dummy3 <- data.frame(nT2 = rep(rep(landcover[, 1], n_lc), n_pu))
  
  lucDummy <- cbind(dummy1, dummy2, dummy3)
  colnames(lucDummy) <- c("ID_PU", "ID_LC1", "ID_LC2")
  lucDummy
}

# --------------------------------------------------------- plotting utils ---

#' Plot a Categorical Raster with an Optional Download Button
#'
#' Renders a categorical map with **ggplot2** / **tidyterra**. In HTML output
#' an inline PNG plus a **Download PNG** button is returned; otherwise a
#' plain `ggplot` object is returned.
#'
#' If the raster's category table includes a `color_palette` column of hex
#' codes, those colors are used; otherwise a default 50-color palette is
#' applied.
#'
#' @param raster_object A `SpatRaster` with categorical data.
#' @param filename Default filename for the downloaded PNG (HTML only).
#' @param dpi Resolution for the saved PNG (HTML only).
#' @return `htmltools::tagList` in HTML output, otherwise a `ggplot`.
#' @importFrom tidyterra geom_spatraster
#' @importFrom ggplot2 ggplot theme_bw labs theme scale_fill_manual
#'   element_text unit element_blank guides guide_legend ggsave
#' @importFrom htmltools tagList tags
#' @importFrom knitr is_html_output
#' @importFrom base64enc dataURI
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
  
  n_cats <- if (length(cats(raster_object)) > 0 && !is.null(cats(raster_object)[[1]])) {
    nrow(cats(raster_object)[[1]])
  } else {
    10
  }

  has_custom_colors <- length(cats(raster_object)) > 0 &&
    !is.null(cats(raster_object)[[1]]) &&
    "color_palette" %in% names(cats(raster_object)[[1]]) &&
    all(grepl("^#[0-9A-Fa-f]{6}$", cats(raster_object)[[1]]$color_palette))
  
  if (has_custom_colors) {
    fill_scale <- scale_fill_manual(
      values = cats(raster_object)[[1]]$color_palette,
      na.value = "transparent",
      labels = scales::label_wrap(30)
    )
  } else {
    palette_vals <- if (n_cats > length(default_palette)) {
      grDevices::colorRampPalette(default_palette)(n_cats)
    } else {
      default_palette
    }
    fill_scale <- scale_fill_manual(
      values = palette_vals,
      na.value = "transparent",
      labels = scales::label_wrap(30)
    )
  }
  
  if (!is.na(time(raster_object))) {
    plot_title <- time(raster_object)
  } else {
    plot_title <- names(raster_object)
  }
  
  legend_ncol <- if (n_cats > 54) 4 else if (n_cats > 36) 3 else if (n_cats > 18) 2 else 1
  
  plot_lc <- ggplot() +
    tidyterra::geom_spatraster(data = raster_object) +
    fill_scale +
    coord_sf(expand = FALSE) +
    theme_bw() +
    labs(title = plot_title, fill = NULL) +
    guides(
      fill = guide_legend(
        title.position = "top",
        ncol = legend_ncol,
        keywidth = grid::unit(0.4, "cm"),
        keyheight = grid::unit(0.35, "cm")
      )
    ) +
    theme(
      axis.title.x = element_blank(),
      axis.title.y = element_blank(),
      axis.text.x = element_text(size = 8),
      axis.text.y = element_text(size = 8),
      panel.grid.major = element_blank(),
      panel.grid.minor = element_blank(),
      plot.title = element_text(size = 14, face = "bold", hjust = 0),
      plot.margin = ggplot2::margin(t = 5, r = 5, b = 5, l = 5),
      legend.title = element_text(size = 11),
      legend.text = element_text(size = 8.5),
      legend.position = "right",
      legend.justification = c(0, 0.5),
      legend.box.spacing = grid::unit(0.4, "cm"),
      legend.margin = ggplot2::margin(0, 0, 0, 0)
    )
  
  if (!knitr::is_html_output()) return(plot_lc)
  
  tf <- tempfile(fileext = ".png")
  plot_width <- if (legend_ncol > 1) 10.5 else 9.0
  plot_height <- max(5.5, min(9.0, 4.0 + (n_cats / legend_ncol) * 0.18))
  ggsave(tf, plot_lc, width = plot_width, height = plot_height, dpi = dpi)
  img_data <- base64enc::dataURI(file = tf, mime = "image/png")
  
  htmltools::tagList(
    tags$div(
      style = "margin-bottom:10px;",
      tags$img(
        src   = img_data,
        style = "max-width:100%; height:auto; display:block; margin-bottom:5px;"
      ),
      tags$button(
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

# ------------------------------------------------------- DINAMICA helpers ---

#' Execute a DINAMICA EGO Model
#'
#' Launches the DINAMICA EGO console with the given `.egoml` model file.
#'
#' @param params List with elements `dinamica_path` and `egoml`.
#' @param memory_allocation Memory-allocation policy string passed to the
#' Detect Writable Non-C: Fixed Drives on Windows
#'
#' Queries fixed local drives on Windows, excludes `C:`, and verifies that a
#' `TEMP_SCIENDO` subfolder can be created and written to.
#'
#' @return Character vector of writable `TEMP_SCIENDO` paths (e.g., `"D:/TEMP_SCIENDO"`).
#' @export
detect_writable_non_c_drives <- function() {
  if (.Platform$OS.type != "windows") {
    return(character(0))
  }
  drives <- tryCatch(
    system2(
      "powershell",
      args = c(
        "-NoProfile", "-Command",
        "[System.IO.DriveInfo]::GetDrives() | Where-Object { $_.DriveType -eq 'Fixed' -and $_.IsReady } | ForEach-Object { $_.Name }"
      ),
      stdout = TRUE,
      stderr = FALSE
    ),
    error = function(e) character(0)
  )
  drives <- trimws(drives)
  drives <- drives[nzchar(drives)]
  drives <- drives[!grepl("^C:", drives, ignore.case = TRUE)]
  if (length(drives) == 0) {
    return(character(0))
  }
  writable <- character(0)
  for (drv in drives) {
    drv_clean <- sub("[/\\\\]+$", "", drv)
    candidate <- paste0(drv_clean, "/TEMP_SCIENDO")
    existed <- dir.exists(candidate)
    ok <- tryCatch({
      if (!existed) {
        dir.create(candidate, recursive = TRUE, showWarnings = FALSE)
      }
      if (!dir.exists(candidate)) {
        FALSE
      } else {
        probe <- file.path(candidate, paste0(".write_test_", Sys.getpid()))
        writeLines("ok", probe)
        res <- file.exists(probe)
        unlink(probe)
        if (!existed && length(list.files(candidate, all.files = TRUE, no.. = TRUE)) == 0) {
          unlink(candidate, recursive = TRUE)
        }
        res
      }
    }, error = function(e) FALSE)
    if (isTRUE(ok)) {
      writable <- c(writable, candidate)
    }
  }
  writable
}

#' Resolve DINAMICA EGO Temporary Folder Option
#'
#' Maps the UI temporary folder selection to a concrete `TEMP_SCIENDO` path,
#' or `NULL` when Dinamica's default behavior should be preserved.
#'
#' @param temp_option Selection value: `"default"`, `"output_dir"`, or a drive path.
#' @param output_dir Optional simulation output directory.
#' @return Character path or `NULL`.
#' @export
resolve_dinamica_temp_dir <- function(temp_option, output_dir = NULL) {
  if (is.null(temp_option) || !nzchar(temp_option) || identical(temp_option, "default")) {
    return(NULL)
  }
  if (identical(temp_option, "output_dir")) {
    if (is.null(output_dir) || !nzchar(output_dir)) {
      return(NULL)
    }
    return(gsub("\\\\", "/", file.path(output_dir, "TEMP_SCIENDO")))
  }
  gsub("\\\\", "/", temp_option)
}

#' Extract DINAMICA EGO Major Version
#'
#' @param dinamica_path Path to the DINAMICA EGO installation directory.
#' @param dinamica_exe Optional path to the `DinamicaConsole` executable.
#' @return Major version string (e.g., `"7"` or `"6"`), or `NULL`.
detect_dinamica_version <- function(dinamica_path = NULL, dinamica_exe = NULL) {
  candidates <- c(
    if (!is.null(dinamica_exe)) basename(dinamica_exe) else character(0),
    if (!is.null(dinamica_path)) basename(dinamica_path) else character(0)
  )
  for (cand in candidates) {
    m <- regmatches(cand, regexec("([0-9]+)", cand))[[1]]
    if (length(m) >= 2 && nzchar(m[2])) {
      return(m[2])
    }
  }
  NULL
}

#' Read a Windows Registry String Value Safely
#'
#' @param reg_key Registry key path (e.g., `"HKCU\\Software\\CSR\\Dinamica EGO 7"`).
#' @param value_name Registry value name.
#' @return List with `exists` (logical) and `value` (character or `NULL`).
read_windows_reg_value <- function(reg_key, value_name) {
  out <- tryCatch(
    suppressWarnings(system2("reg", c("query", shQuote(reg_key), "/v", shQuote(value_name)), stdout = TRUE, stderr = TRUE)),
    error = function(e) NULL
  )
  status <- attr(out, "status")
  if (is.null(out) || (!is.null(status) && status != 0)) {
    return(list(exists = FALSE, value = NULL))
  }
  line <- grep(paste0("\\b", value_name, "\\b"), out, value = TRUE)
  if (length(line) == 0) {
    return(list(exists = FALSE, value = NULL))
  }
  val <- sub(paste0("^\\s*", value_name, "\\s+REG_[A-Z_]+\\s*"), "", line[1])
  list(exists = TRUE, value = trimws(val))
}

#' Run Expression with Temporary DINAMICA EGO Temp Folder
#'
#' Creates a dedicated run subfolder under `temp_base_dir`, sets `TEMP`/`TMP`
#' and (on Windows) `HKCU\Software\CSR\Dinamica EGO <ver>\TempDir`, and
#' restores all original state and deletes the temporary subfolder on exit.
#'
#' @param temp_base_dir Base `TEMP_SCIENDO` directory, or `NULL` for default.
#' @param dinamica_path Path to the DINAMICA EGO installation directory.
#' @param dinamica_exe Path to the `DinamicaConsole` executable.
#' @param expr Expression to evaluate.
#' @return Result of evaluating `expr`.
with_dinamica_temp_dir <- function(temp_base_dir, dinamica_path, dinamica_exe, expr) {
  if (is.null(temp_base_dir) || !nzchar(temp_base_dir)) {
    return(force(expr))
  }
  base_existed <- dir.exists(temp_base_dir)
  run_id <- paste0("run_", Sys.getpid(), "_", format(Sys.time(), "%Y%m%d%H%M%S"))
  run_temp_dir <- file.path(temp_base_dir, run_id)
  dir.create(run_temp_dir, recursive = TRUE, showWarnings = FALSE)
  if (!dir.exists(run_temp_dir)) {
    warning("Could not create temporary folder '", run_temp_dir, "'. Using DINAMICA EGO default.")
    return(force(expr))
  }
  run_temp_win <- normalizePath(run_temp_dir, winslash = "\\", mustWork = FALSE)
  message(paste("Using DINAMICA EGO temporary folder:", run_temp_win))

  old_temp <- Sys.getenv("TEMP", unset = NA)
  old_tmp  <- Sys.getenv("TMP", unset = NA)
  Sys.setenv(TEMP = run_temp_win, TMP = run_temp_win)

  reg_key <- NULL
  prev_reg <- list(exists = FALSE, value = NULL)
  reg_modified <- FALSE
  if (.Platform$OS.type == "windows") {
    ver <- detect_dinamica_version(dinamica_path, dinamica_exe)
    if (!is.null(ver)) {
      reg_key <- paste0("HKCU\\Software\\CSR\\Dinamica EGO ", ver)
      prev_reg <- read_windows_reg_value(reg_key, "TempDir")
      set_status <- tryCatch(
        suppressWarnings(system2(
          "reg",
          c("add", shQuote(reg_key), "/v", "TempDir", "/t", "REG_SZ", "/d", shQuote(run_temp_win), "/f"),
          stdout = FALSE, stderr = FALSE
        )),
        error = function(e) 1L
      )
      if (identical(set_status, 0L)) {
        reg_modified <- TRUE
      } else {
        warning("Could not update DINAMICA EGO registry TempDir; falling back to TEMP/TMP environment variables.")
      }
    }
  }

  on.exit({
    if (is.na(old_temp)) Sys.unsetenv("TEMP") else Sys.setenv(TEMP = old_temp)
    if (is.na(old_tmp))  Sys.unsetenv("TMP")  else Sys.setenv(TMP = old_tmp)

    if (reg_modified && !is.null(reg_key)) {
      tryCatch({
        if (isTRUE(prev_reg$exists)) {
          suppressWarnings(system2(
            "reg",
            c("add", shQuote(reg_key), "/v", "TempDir", "/t", "REG_SZ", "/d", shQuote(prev_reg$value), "/f"),
            stdout = FALSE, stderr = FALSE
          ))
        } else {
          suppressWarnings(system2(
            "reg",
            c("delete", shQuote(reg_key), "/v", "TempDir", "/f"),
            stdout = FALSE, stderr = FALSE
          ))
        }
      }, error = function(e) {
        warning("Failed to restore DINAMICA EGO registry TempDir: ", e$message)
      })
    }

    unlink(run_temp_dir, recursive = TRUE, force = TRUE)
    if (!base_existed && dir.exists(temp_base_dir) &&
        length(list.files(temp_base_dir, all.files = TRUE, no.. = TRUE)) == 0) {
      unlink(temp_base_dir, recursive = TRUE, force = TRUE)
    }
  }, add = TRUE)

  force(expr)
}

#' Check DINAMICA Output for Temporary ERMapper Read-Lock Error
#'
#' @param log_lines Character vector of DINAMICA EGO stdout/stderr output.
#' @return Logical `TRUE` if the `EGOTmp_*.ers` read-mode error is detected.
is_ego_temp_read_error <- function(log_lines) {
  if (is.null(log_lines) || length(log_lines) == 0) {
    return(FALSE)
  }
  txt <- paste(log_lines, collapse = "\n")
  grepl("can not be open in read mode", txt, ignore.case = TRUE) &&
    grepl("EGOTmp_|ERMapper map", txt, ignore.case = TRUE)
}

#' Execute DINAMICA EGO Console Model
#'
#' @param params List containing `dinamica_path` and `egoml`.
#' @param memory_allocation Memory-allocation policy code.
#' @param temp_dir Optional base temporary folder path (or `NULL` for default).
#' @return Invisibly `NULL`; called for its side effects.
#' @importFrom magrittr %>%
#' @importFrom purrr nth
#' @export
executeDINAMICA <- function(params, memory_allocation, temp_dir = NULL) {
  dinamica_path <- params$dinamica_path
  message(paste("Using DINAMICA EGO installation:", dinamica_path))
  
  if (!dir.exists(dinamica_path)) {
    stop("Specified DINAMICA EGO directory does not exist.")
  }
  
  dinamica_exe <- dinamica_path %>%
    list.files(pattern = "^DinamicaConsole", full.names = TRUE) %>%
    nth(2)
  
  if (!file.exists(params$egoml)) {
    stop("Specified egoml does not exist.")
  }
  
  args <- c(
    "-processors", "0",
    "-log-level", "4",
    "-memory-allocation-policy", as.character(memory_allocation),
    shQuote(params$egoml)
  )
  
  out <- with_dinamica_temp_dir(temp_dir, dinamica_path, dinamica_exe, {
    suppressWarnings(system2(dinamica_exe, args = args, stdout = TRUE, stderr = TRUE))
  })
  
  if (length(out) > 0) {
    cat(paste(out, collapse = "\n"), "\n")
  }
  
  status <- attr(out, "status")
  if (!is.null(status) && status != 0) {
    if (is_ego_temp_read_error(out)) {
      stop(errorCondition(
        paste0(
          "DINAMICA EGO crashed because a temporary file (EGOTmp_*.ers) could not be opened in read mode. ",
          "To fix this: (1) Under Advanced Settings -> Choose Temporary Folder (Optional), select a non-C: local drive (e.g., D:/TEMP_SCIENDO) or a non-OneDrive Output Folder; ",
          "or (2) change Choose Memory Allocation to Prefer Memory or Aggressive."
        ),
        class = "ego_temp_read_error"
      ))
    }
    stop("DINAMICA EGO execution failed. Check DINAMICA EGO installation and parameters.")
  }
  message("DINAMICA EGO execution completed successfully.")
}

#' Generate a SCIENDO Simulation `.egoml`
#'
#' Writes a DINAMICA EGO `.egoml` model file that loads the initial
#' landscape, static variables, and planning units; iterates a per-region
#' allocation using the transition matrix and Weights of Evidence; and saves
#' the resulting landscape (and optionally probability) rasters.
#'
#' @param lc1_path Path to the initial land cover raster.
#' @param lusim_lc Data frame of land cover IDs and names.
#' @param zone_path Path to the planning unit raster.
#' @param ers_path Path to the static variables raster.
#' @param n_rep Number of simulation repetitions.
#' @param tm_path Directory with transition matrix files.
#' @param dcf_path Directory with WoE `.dcf` files.
#' @param output_dir Directory for outputs.
#' @param probability Logical. Save probability maps.
#' @param egoml Base name for the `.egoml` file.
#' @param memory_allocation Memory-allocation policy string.
#' @param allocate_transitions_temp Reserved.
#' @param percent,exp_mean,exp_var,exp_iso,gen_mean,gen_var,gen_iso Uniform
#'   `AllocateTransitions` parameters.
#' @param override_df Optional per-transition override data frame.
#' @return A list describing the generated model and its inputs.
#' @importFrom XML xmlOutputDOM saveXML
#' @export
generate_egoml_simulate <- function(lc1_path, lusim_lc,
                                    zone_path, ers_path, n_rep,
                                    tm_path, dcf_path,
                                    output_dir, probability = FALSE,
                                    egoml, memory_allocation = NULL,
                                    allocate_transitions_temp = NULL,
                                    percent  = NULL, exp_mean = NULL,
                                    exp_var  = NULL, exp_iso  = NULL,
                                    gen_mean = NULL, gen_var  = NULL,
                                    gen_iso  = NULL,
                                    override_df = NULL) {
  prob_path      <- paste0(output_dir, "/probabilities.tif")
  landscape_path <- paste0(output_dir, "/landscape.tif")
  
  allocate_transitions <- build_allocate_transitions(
    lusim_lc    = lusim_lc,
    percent     = percent,
    exp_mean    = exp_mean,
    exp_var     = exp_var,
    exp_iso     = exp_iso,
    gen_mean    = gen_mean,
    gen_var     = gen_var,
    gen_iso     = gen_iso,
    override_df = override_df
  )
  
  skeleton <- expand.grid(nT1 = lusim_lc[, 1], nT2 = lusim_lc[, 1])
  skeleton <- skeleton[skeleton$nT1 != skeleton$nT2, ]
  skeleton <- na.omit(skeleton)
  rownames(skeleton) <- NULL
  skeleton$char <- paste(skeleton$nT1, skeleton$nT2, sep = "->")
  
  con <- xmlOutputDOM(tag = "script")
  con$addTag("property", attrs = c(key = "dff.date",    value = "2016-Nov-09 17:01:03"))
  con$addTag("property", attrs = c(key = "dff.version", value = "3.0.17.20160922"))
  
  # Static variables
  con$addTag("functor", attrs = c(name = "LoadMap"), close = FALSE)
  con$addTag("property",  attrs = c(key = "dff.functor.alias",   value = "Static Variables"))
  con$addTag("property",  attrs = c(key = "dff.functor.comment", value = "Static variable maps."))
  con$addTag("inputport", attrs = c(name = "filename"),      paste0('"', ers_path, '"'))
  con$addTag("inputport", attrs = c(name = "nullValue"),     ".none")
  con$addTag("inputport", attrs = c(name = "loadAsSparse"),  ".no")
  con$addTag("inputport", attrs = c(name = "suffixDigits"),  0)
  con$addTag("inputport", attrs = c(name = "step"),          "0")
  con$addTag("inputport", attrs = c(name = "workdir"),       ".none")
  con$addTag("outputport", attrs = c(name = "map", id = "v1"))
  con$closeTag("functor")
  
  # Initial landscape
  con$addTag("functor", attrs = c(name = "LoadCategoricalMap"), close = FALSE)
  con$addTag("property",  attrs = c(key = "dff.functor.alias",   value = "Initial Landscape"))
  con$addTag("property",  attrs = c(key = "dff.functor.comment", value = "Initial landscape maps."))
  con$addTag("inputport", attrs = c(name = "filename"),      paste0('"', lc1_path, '"'))
  con$addTag("inputport", attrs = c(name = "nullValue"),     ".none")
  con$addTag("inputport", attrs = c(name = "loadAsSparse"),  ".no")
  con$addTag("inputport", attrs = c(name = "suffixDigits"),  0)
  con$addTag("inputport", attrs = c(name = "step"),          "0")
  con$addTag("inputport", attrs = c(name = "workdir"),       ".none")
  con$addTag("outputport", attrs = c(name = "map", id = "v2"))
  con$closeTag("functor")
  
  # Planning unit
  con$addTag("functor", attrs = c(name = "LoadCategoricalMap"), close = FALSE)
  con$addTag("property",  attrs = c(key = "dff.functor.alias",   value = "Planning Unit"))
  con$addTag("property",  attrs = c(key = "dff.functor.comment", value = "Municipalities"))
  con$addTag("inputport", attrs = c(name = "filename"),      paste0('"', zone_path, '"'))
  con$addTag("inputport", attrs = c(name = "nullValue"),     ".none")
  con$addTag("inputport", attrs = c(name = "loadAsSparse"),  ".no")
  con$addTag("inputport", attrs = c(name = "suffixDigits"),  0)
  con$addTag("inputport", attrs = c(name = "step"),          "0")
  con$addTag("inputport", attrs = c(name = "workdir"),       ".none")
  con$addTag("outputport", attrs = c(name = "map", id = "v3"))
  con$closeTag("functor")
  
  # Region loop
  con$addTag("containerfunctor", attrs = c(name = "RegionManager"), close = FALSE)
  con$addTag("property",           attrs = c(key = "dff.container.collapsed", value = "no"))
  con$addTag("property",           attrs = c(key = "dff.functor.alias",       value = "regionManager3260"))
  con$addTag("inputport",          attrs = c(name = "regions",      peerid = "v3"))
  con$addTag("inputport",          attrs = c(name = "borderCells"), 0)
  con$addTag("internaloutputport", attrs = c(name = "regionManager", id = "v4"))
  
  # Repetition loop
  con$addTag("containerfunctor", attrs = c(name = "Repeat"), close = FALSE)
  con$addTag("property",           attrs = c(key = "dff.container.collapsed", value = "no"))
  con$addTag("property",           attrs = c(key = "dff.functor.alias",       value = "repeat279"))
  con$addTag("property",           attrs = c(key = "dff.functor.comment",     value = "Simulation model."))
  con$addTag("inputport",          attrs = c(name = "iterations"), n_rep)
  con$addTag("internaloutputport", attrs = c(name = "step", id = "v5"))
  
  # Landscape mux
  con$addTag("functor", attrs = c(name = "MuxCategoricalMap"), close = FALSE)
  con$addTag("property",  attrs = c(key = "dff.functor.alias", value = "Landscape"))
  con$addTag("inputport", attrs = c(name = "initial",  peerid = "v2"))
  con$addTag("inputport", attrs = c(name = "feedback", peerid = "v15"))
  con$addTag("outputport", attrs = c(name = "map", id = "v6"))
  con$closeTag("functor")
  
  # Save landscape
  con$addTag("functor", attrs = c(name = "SaveMap"), close = FALSE)
  con$addTag("property",  attrs = c(key = "dff.functor.alias", value = "saveMap282"))
  con$addTag("inputport", attrs = c(name = "map",            peerid = "v15"))
  con$addTag("inputport", attrs = c(name = "filename"),      paste0('"', landscape_path, '"'))
  con$addTag("inputport", attrs = c(name = "suffixDigits"),  2)
  con$addTag("inputport", attrs = c(name = "step",           peerid = "v5"))
  con$addTag("inputport", attrs = c(name = "useCompression"), ".yes")
  con$addTag("inputport", attrs = c(name = "workdir"),        ".none")
  con$closeTag("functor")
  
  # Save probabilities (optional)
  if (probability) {
    con$addTag("functor", attrs = c(name = "SaveMap"), close = FALSE)
    con$addTag("property",  attrs = c(key = "dff.functor.alias", value = "saveMap3414"))
    con$addTag("inputport", attrs = c(name = "map",            peerid = "v16"))
    con$addTag("inputport", attrs = c(name = "filename"),      paste0('"', prob_path, '"'))
    con$addTag("inputport", attrs = c(name = "suffixDigits"),  4)
    con$addTag("inputport", attrs = c(name = "step",           peerid = "v5"))
    con$addTag("inputport", attrs = c(name = "useCompression"), ".yes")
    con$addTag("inputport", attrs = c(name = "workdir"),        ".none")
    con$closeTag("functor")
  }
  
  # Category loop
  con$addTag("containerfunctor", attrs = c(name = "ForEachCategory"), close = FALSE)
  con$addTag("property",           attrs = c(key = "dff.container.collapsed", value = "no"))
  con$addTag("property",           attrs = c(key = "dff.functor.alias",       value = "forEachCategory283"))
  con$addTag("inputport",          attrs = c(name = "categorization", peerid = "v3"))
  con$addTag("internaloutputport", attrs = c(name = "step", id = "v7"))
  
  con$addTag("functor", attrs = c(name = "IntegerValue"), close = FALSE)
  con$addTag("property",  attrs = c(key = "dff.functor.alias", value = "int290"))
  con$addTag("property",  attrs = c(key = "dff.functor.comment",
                                    value = "This operator is used here to force a dependence between two groups."))
  con$addTag("inputport",  attrs = c(name = "constant"), 0)
  con$addTag("outputport", attrs = c(name = "object", id = "v8"))
  con$closeTag("functor")
  
  con$addTag("functor", attrs = c(name = "LoadTable"), close = FALSE)
  con$addTag("property",  attrs = c(key = "dff.functor.alias",   value = "Transition Matrix"))
  con$addTag("property",  attrs = c(key = "dff.functor.comment", value = "Load transition matrix."))
  con$addTag("inputport", attrs = c(name = "filename"),      paste0('"', tm_path, '/single_step.csv"'))
  con$addTag("inputport", attrs = c(name = "suffixDigits"),  6)
  con$addTag("inputport", attrs = c(name = "step",           peerid = "v7"))
  con$addTag("inputport", attrs = c(name = "workdir"),        ".none")
  con$addTag("outputport", attrs = c(name = "table", id = "v9"))
  con$closeTag("functor")
  
  con$addTag("functor", attrs = c(name = "LoadWeights"), close = FALSE)
  con$addTag("property",  attrs = c(key = "dff.functor.alias",   value = "Weights of Evidence Coefficients"))
  con$addTag("property",  attrs = c(key = "dff.functor.comment", value = "Load Weights of Evidence coefficients."))
  con$addTag("inputport", attrs = c(name = "filename"),      paste0('"', dcf_path, '/woe.dcf"'))
  con$addTag("inputport", attrs = c(name = "suffixDigits"),  6)
  con$addTag("inputport", attrs = c(name = "step",           peerid = "v7"))
  con$addTag("inputport", attrs = c(name = "workdir"),        ".none")
  con$addTag("outputport", attrs = c(name = "weights", id = "v10"))
  con$closeTag("functor")
  
  con$addTag("functor", attrs = c(name = "RegionalCategoricalMap"), close = FALSE)
  con$addTag("property",  attrs = c(key = "dff.functor.alias",   value = "regionalCategoricalMap289"))
  con$addTag("property",  attrs = c(key = "dff.functor.comment",
                                    value = "Assign a map to the region using the given identifier."))
  con$addTag("inputport", attrs = c(name = "globalMapName"), paste0('"landscape"'))
  con$addTag("inputport", attrs = c(name = "regionalMap",    peerid = "v11"))
  con$addTag("inputport", attrs = c(name = "regionId",       peerid = "v7"))
  con$addTag("inputport", attrs = c(name = "regionManager",  peerid = "v4"))
  con$closeTag("functor")
  
  con$addTag("functor", attrs = c(name = "AllocateTransitions"), close = FALSE)
  con$addTag("property",  attrs = c(key = "dff.functor.alias", value = "Updated Landscape (Region)"))
  con$addTag("inputport", attrs = c(name = "lanscape",         peerid = "v13"))
  con$addTag("inputport", attrs = c(name = "probabilities",    peerid = "v14"))
  con$addTag("inputport", attrs = c(name = "transitionMatrix", peerid = "v9"))
  con$addTag("inputport", attrs = c(name = "percentOfTransitionsByExpansion"),
             allocate_transitions$percentOfTransitionsByExpansion)
  con$addTag("inputport", attrs = c(name = "patchExpansionParameters"),
             allocate_transitions$patchExpansionParameters)
  con$addTag("inputport", attrs = c(name = "patchGenerationParameters"),
             allocate_transitions$patchGenerationParameters)
  con$addTag("inputport", attrs = c(name = "printTransitionInfo"), ".no")
  con$addTag("outputport", attrs = c(name = "resultingLanscape", id = "v11"))
  con$closeTag("functor")
  
  con$addTag("functor", attrs = c(name = "RegionalizeMap"), close = FALSE)
  con$addTag("property",  attrs = c(key = "dff.functor.alias", value = "Static Variables (Region)"))
  con$addTag("inputport", attrs = c(name = "globalMap",          peerid = "v1"))
  con$addTag("inputport", attrs = c(name = "regionId",           peerid = "v7"))
  con$addTag("inputport", attrs = c(name = "keepNonRegionCells"), ".no")
  con$addTag("inputport", attrs = c(name = "regionManager",      peerid = "v4"))
  con$addTag("outputport", attrs = c(name = "regionalMap", id = "v12"))
  con$closeTag("functor")
  
  con$addTag("functor", attrs = c(name = "RegionalizeCategoricalMap"), close = FALSE)
  con$addTag("property",  attrs = c(key = "dff.functor.alias", value = "Landscape (Region)"))
  con$addTag("inputport", attrs = c(name = "globalMap",          peerid = "v6"))
  con$addTag("inputport", attrs = c(name = "regionId",           peerid = "v7"))
  con$addTag("inputport", attrs = c(name = "keepNonRegionCells"), ".no")
  con$addTag("inputport", attrs = c(name = "regionManager",      peerid = "v4"))
  con$addTag("outputport", attrs = c(name = "regionalMap", id = "v13"))
  con$closeTag("functor")
  
  con$addTag("functor", attrs = c(name = "RegionalMap"), close = FALSE)
  con$addTag("property",  attrs = c(key = "dff.functor.alias",   value = "regionalMap3412"))
  con$addTag("property",  attrs = c(key = "dff.functor.comment",
                                    value = "Assign a map to the region using the given identifier."))
  con$addTag("inputport", attrs = c(name = "globalMapName"), paste0('"probabilities"'))
  con$addTag("inputport", attrs = c(name = "regionalMap",    peerid = "v14"))
  con$addTag("inputport", attrs = c(name = "regionId",       peerid = "v7"))
  con$addTag("inputport", attrs = c(name = "regionManager",  peerid = "v4"))
  con$closeTag("functor")
  
  con$addTag("containerfunctor", attrs = c(name = "CalcWOfEProbabilityMap"), close = FALSE)
  con$addTag("property",  attrs = c(key = "dff.container.collapsed", value = "no"))
  con$addTag("property",  attrs = c(key = "dff.functor.alias",       value = "Probabilities (Region)"))
  con$addTag("property",  attrs = c(key = "dff.functor.extendedcomment",
                                    value = "Calculate probability map."))
  con$addTag("inputport", attrs = c(name = "landscape",   peerid = "v13"))
  con$addTag("inputport", attrs = c(name = "weights",     peerid = "v10"))
  con$addTag("inputport", attrs = c(name = "transitions"),
             paste0('[ ', paste(skeleton$char, collapse = ", "), ']'))
  con$addTag("inputport", attrs = c(name = "cellType"),   ".uint8")
  con$addTag("inputport", attrs = c(name = "nullValue"),  ".default")
  con$addTag("outputport", attrs = c(name = "probabilities", id = "v14"))
  
  con$addTag("functor", attrs = c(name = "NameMap"), close = FALSE)
  con$addTag("property",  attrs = c(key = "dff.functor.alias", value = "nameMap298"))
  con$addTag("inputport", attrs = c(name = "map",     peerid = "v12"))
  con$addTag("inputport", attrs = c(name = "mapName"), paste0('"static_var"'))
  con$closeTag("functor")
  
  con$closeTag("containerfunctor")  # CalcWOfEProbabilityMap
  con$closeTag("containerfunctor")  # ForEachCategory
  
  con$addTag("containerfunctor", attrs = c(name = "Group"), close = FALSE)
  con$addTag("property", attrs = c(key = "dff.container.collapsed", value = "no"))
  con$addTag("property", attrs = c(key = "dff.functor.alias",       value = "group300"))
  
  con$addTag("functor", attrs = c(name = "IntegerValue"), close = FALSE)
  con$addTag("property",  attrs = c(key = "dff.functor.alias", value = "int302"))
  con$addTag("property",  attrs = c(key = "dff.functor.comment",
                                    value = "This operator is used here to force a dependence between two groups."))
  con$addTag("inputport", attrs = c(name = "constant", peerid = "v8"))
  con$closeTag("functor")
  
  con$addTag("functor", attrs = c(name = "MergeRegionalCategoricalMaps"), close = FALSE)
  con$addTag("property",  attrs = c(key = "dff.functor.alias",   value = "Updated Landscape"))
  con$addTag("property",  attrs = c(key = "dff.functor.comment",
                                    value = "Merge all maps assigned to the regions using the given identifier."))
  con$addTag("inputport", attrs = c(name = "globalMapName"),       paste0('"landscape"'))
  con$addTag("inputport", attrs = c(name = "mergeNonRegionCells"), ".no")
  con$addTag("inputport", attrs = c(name = "regionManager",        peerid = "v4"))
  con$addTag("outputport", attrs = c(name = "globalMap", id = "v15"))
  con$closeTag("functor")
  
  if (probability) {
    con$addTag("functor", attrs = c(name = "MergeRegionalMaps"), close = FALSE)
    con$addTag("property",  attrs = c(key = "dff.functor.alias", value = "mergeRegionalMaps3413"))
    con$addTag("property",  attrs = c(key = "dff.functor.comment",
                                      value = "Merge all maps assigned to the regions using the given identifier."))
    con$addTag("inputport", attrs = c(name = "globalMapName"),       paste0('"probabilities"'))
    con$addTag("inputport", attrs = c(name = "mergeNonRegionCells"), ".no")
    con$addTag("inputport", attrs = c(name = "regionManager",        peerid = "v4"))
    con$addTag("outputport", attrs = c(name = "globalMap", id = "v16"))
    con$closeTag("functor")
  }
  
  con$closeTag("containerfunctor")  # Group
  con$closeTag("containerfunctor")  # Repeat
  con$closeTag("containerfunctor")  # RegionManager
  
  egoml_sim_file <- paste0(output_dir, "/", egoml, ".egoml")
  saveXML(con$value(), file = egoml_sim_file)
  
  egoml_text     <- readLines(egoml_sim_file)
  egoml_text_new <- gsub(pattern = "amp;", replace = "", x = egoml_text)
  writeLines(egoml_text_new, con = egoml_sim_file)
  
  list(
    egoml_sim_file  = egoml_sim_file,
    rep             = n_rep,
    lc1             = lc1_path,
    zone            = zone_path,
    transition_mtx  = tm_path,
    dcf             = dcf_path,
    ers             = ers_path
  )
}

#' Run a DINAMICA EGO Simulation
#'
#' Wrapper around [executeDINAMICA()] that also checks that the expected
#' landscape output was produced.
#'
#' @param dinamica_path Path to the DINAMICA EGO installation.
#' @param output_dir Directory where outputs are written.
#' @param egoml Path to the `.egoml` model file.
#' @param memory_allocation Memory-allocation policy string.
#' @param temp_dir Optional base temporary folder path (or `NULL` for default).
#' @return Invisibly `NULL`; called for its side effects.
#' @export
run_dinamica_simulation <- function(dinamica_path = NULL, output_dir, egoml,
                                    memory_allocation, temp_dir = NULL) {
  params <- list(
    dinamica_path = dinamica_path,
    output_dir    = output_dir,
    egoml         = egoml
  )
  
  executeDINAMICA(params, memory_allocation, temp_dir = temp_dir)
  
  new_lc_file <- paste0(output_dir, "/landscape01.tif")
  if (!file.exists(new_lc_file)) {
    stop("Land use change simulation failed! Check DINAMICA EGO log.")
  }
}

#' Run the Full SCIENDO Simulation Pipeline
#'
#' Orchestrates a SCIENDO simulation: converts scenario matrices if needed,
#' builds the `.egoml` model, runs DINAMICA EGO, renames the output
#' landscapes, and generates the HTML report.
#'
#' @param lc_t1_path Path to the initial land cover raster.
#' @param initial_year Base year of the simulation.
#' @param period_value Number of years per simulation step.
#' @param lc_lookup_table_path Path to the land cover lookup table.
#' @param lc_lookup_table Data frame with land cover IDs and names.
#' @param zone_lookup_table Planning unit lookup table.
#' @param zone_path Path to the planning unit raster.
#' @param ers_path Path to the static variables raster.
#' @param n_rep Number of simulation repetitions.
#' @param tm_path Folder with transition matrix files.
#' @param dcf_path Folder with WoE `.dcf` files.
#' @param dinamica_path Path to the DINAMICA EGO installation.
#' @param output_dir Output directory.
#' @param memory_allocation Memory-allocation policy string.
#' @param alloc_params Optional list of `AllocateTransitions` parameters.
#' @param alloc_override_df Optional per-transition override data frame.
#' @param progress_callback Optional `function(progress, message)`.
#' @param temp_option Temporary folder option (`"default"`, `"output_dir"`, or drive path).
#' @return A list summarising the run (start/end time, inputs, session log).
#' @export
run_sciendo_simulate_process <- function(lc_t1_path, initial_year, period_value,
                                         lc_lookup_table_path, lc_lookup_table,
                                         zone_lookup_table, zone_path, ers_path,
                                         n_rep, tm_path, dcf_path,
                                         dinamica_path = NULL, output_dir,
                                         memory_allocation,
                                         alloc_params = NULL,
                                         alloc_override_df = NULL,
                                         progress_callback = NULL,
                                         temp_option = "default",
                                         scenario_label = NULL,
                                         lang = "id") {
  start_time <- Sys.time()
  cat("Started at:", format(start_time, "%Y-%m-%d %H:%M:%S"), "\n")
  
  if (file.exists(tm_path) && !dir.exists(tm_path)) {
    if (grepl("\\.xlsm$", tm_path, ignore.case = TRUE) && !grepl("^~\\$", basename(tm_path))) {
      xlsm_files <- tm_path
    } else {
      xlsm_files <- character(0)
    }
  } else {
    files      <- list.files(path = tm_path, full.names = TRUE, ignore.case = TRUE)
    xlsm_files <- files[grep("\\.xlsm$", files, ignore.case = TRUE)]
    xlsm_files <- xlsm_files[!grepl("^~\\$", basename(xlsm_files))]
  }
  
  if (length(xlsm_files) > 0) {
    matrix_to_tpm(tm_path, lc_lookup_table, output_dir)
    tm_path <- file.path(output_dir, "scenario_tpm")
  } else {
    message("No .xlsm files found. Using non-macro TPM")
  }
  
  if (!is.null(progress_callback)) {
    progress_callback(0.3, "generate egoml: initialize simulation per region parameters")
  }
  
  out_sim <- generate_egoml_simulate(
    lc1_path          = lc_t1_path,
    lusim_lc          = lc_lookup_table,
    zone_path         = zone_path,
    ers_path          = ers_path,
    n_rep             = n_rep,
    tm_path           = tm_path,
    dcf_path          = dcf_path,
    output_dir        = output_dir,
    probability       = FALSE,
    egoml             = "03_sciendo_simulation",
    memory_allocation = memory_allocation,
    percent           = if (!is.null(alloc_params)) alloc_params$percent  else NULL,
    exp_mean          = if (!is.null(alloc_params)) alloc_params$exp_mean else NULL,
    exp_var           = if (!is.null(alloc_params)) alloc_params$exp_var  else NULL,
    exp_iso           = if (!is.null(alloc_params)) alloc_params$exp_iso  else NULL,
    gen_mean          = if (!is.null(alloc_params)) alloc_params$gen_mean else NULL,
    gen_var           = if (!is.null(alloc_params)) alloc_params$gen_var  else NULL,
    gen_iso           = if (!is.null(alloc_params)) alloc_params$gen_iso  else NULL,
    override_df       = alloc_override_df
  )
  
  if (!is.null(progress_callback)) progress_callback(0.7, "run dinamica simulation per region")
  temp_dir <- resolve_dinamica_temp_dir(temp_option, output_dir = output_dir)
  run_dinamica_simulation(dinamica_path, output_dir, out_sim$egoml_sim_file, memory_allocation, temp_dir = temp_dir)
  
  rename_landscape(output_dir, initial_year, period_value)
  
  end_time <- Sys.time()
  cat("Ended at:", format(end_time, "%Y-%m-%d %H:%M:%S"), "\n")
  
  session_log <- format_session_info_table()
  
  resolved_label <- if (is.null(scenario_label) || !nzchar(trimws(as.character(scenario_label)))) {
    basename(normalizePath(output_dir, mustWork = FALSE))
  } else {
    trimws(as.character(scenario_label))
  }

  out <- list(
    start_time = as.character(format(start_time, "%Y-%m-%d %H:%M:%S")),
    end_time   = as.character(format(end_time,   "%Y-%m-%d %H:%M:%S")),
    inputs     = list(
      scenario_label       = resolved_label,
      lc_t1_path           = lc_t1_path,
      initial_year         = initial_year,
      lc_lookup_table_path = lc_lookup_table_path,
      zone_path            = zone_path,
      zone_lookup_table    = zone_lookup_table,
      ers_path             = ers_path,
      tm_path              = tm_path,
      dcf_path             = dcf_path,
      rep                  = n_rep,
      output_dir           = output_dir
    ),
    session_log = session_log
  )
  
  if (!is.null(progress_callback)) progress_callback(0.9, "outputs generated and saved")
  projected_years <- as.integer(initial_year) + seq_len(as.integer(n_rep)) * as.integer(period_value)
  duration_secs <- as.numeric(difftime(end_time, start_time, units = "secs"))
  write_sciendo_metadata(
    output_dir        = output_dir,
    scenario_label    = scenario_label,
    initial_year      = initial_year,
    projected_years   = projected_years,
    lc_lookup_table   = lc_lookup_table,
    lc_t1_path        = lc_t1_path,
    zone_path         = zone_path,
    zone_lookup_table = zone_lookup_table,
    start_time        = format(start_time, "%Y-%m-%d %H:%M:%S"),
    end_time          = format(end_time, "%Y-%m-%d %H:%M:%S"),
    duration_seconds  = round(duration_secs, 2)
  )

  if (!is.null(progress_callback)) progress_callback(1, "generate report")
  
  report_path <- generate_sciendo_simulate_report(output = out, dir = output_dir, lang = lang)
  out$report_file <- report_path
  out
}

#' Write Scenario Metadata JSON
#'
#' Saves lightweight scenario metadata in `output_dir` so completed runs can
#' be loaded cleanly into Compare Scenarios without altering existing outputs.
#'
#' @param output_dir Directory where simulation outputs are saved.
#' @param scenario_label Optional scenario label; defaults to folder basename.
#' @param initial_year Initial simulation year.
#' @param projected_years Integer vector of projected years.
#' @param lc_lookup_table Data frame of land cover classes and optional colors.
#' @param lc_t1_path Optional path to the initial land cover raster.
#' @param zone_path Optional path to the planning unit raster.
#' @param zone_lookup_table Optional planning unit lookup data frame.
#' @return Path to the written `sciendo_metadata.json` file.
#' @export
write_sciendo_metadata <- function(output_dir,
                                   scenario_label = NULL,
                                   initial_year,
                                   projected_years,
                                   lc_lookup_table,
                                   lc_t1_path = NULL,
                                   zone_path = NULL,
                                   zone_lookup_table = NULL,
                                   start_time = NULL,
                                   end_time = NULL,
                                   duration_seconds = NULL) {
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  }
  lbl <- if (is.null(scenario_label) || !nzchar(trimws(as.character(scenario_label)))) {
    basename(normalizePath(output_dir, mustWork = FALSE))
  } else {
    trimws(as.character(scenario_label))
  }

  format_duration <- function(secs) {
    if (is.null(secs) || is.na(secs) || !is.numeric(secs)) return(NULL)
    s <- round(secs)
    hrs <- s %/% 3600
    mins <- (s %% 3600) %/% 60
    rem <- s %% 60
    if (hrs > 0) sprintf("%dh %dm %ds", hrs, mins, rem)
    else if (mins > 0) sprintf("%dm %ds", mins, rem)
    else sprintf("%ds", rem)
  }

  meta <- list(
    scenario_label    = lbl,
    initial_year      = as.integer(initial_year),
    projected_years   = as.integer(projected_years),
    lc_lookup_table   = as.data.frame(lc_lookup_table, stringsAsFactors = FALSE),
    lc_t1_path        = if (!is.null(lc_t1_path)) as.character(lc_t1_path) else "",
    zone_path         = if (!is.null(zone_path)) as.character(zone_path) else "",
    zone_lookup_table = if (!is.null(zone_lookup_table)) as.data.frame(zone_lookup_table, stringsAsFactors = FALSE) else NULL,
    start_time        = if (!is.null(start_time)) as.character(start_time) else NULL,
    end_time          = if (!is.null(end_time)) as.character(end_time) else NULL,
    duration_seconds  = if (!is.null(duration_seconds)) as.numeric(duration_seconds) else NULL,
    duration          = format_duration(duration_seconds),
    created_at        = format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  )

  meta_path <- file.path(output_dir, "sciendo_metadata.json")
  jsonlite::write_json(meta, meta_path, auto_unbox = TRUE, pretty = TRUE)
  meta_path
}

# ------------------------------------------------------- report generation ---

#' Render the SCIENDO Simulation Report
#'
#' Renders the SCIENDO simulation R Markdown template to HTML.
#'
#' @param output List produced by `run_sciendo_simulate_process`.
#' @param dir Output directory for the rendered HTML.
#' @return Invisibly `NULL`; called for its side effects.
#' @importFrom rmarkdown render
#' @export
resolve_sciendo_report_template <- function(tmpl_name) {
  template_candidates <- c(
    file.path("..", "report_template", tmpl_name),
    file.path("..", "..", "11_sciendo-simulate", "report_template", tmpl_name),
    file.path("11_sciendo-simulate", "report_template", tmpl_name),
    file.path(getwd(), "11_sciendo-simulate", "report_template", tmpl_name),
    system.file("report_template", tmpl_name, package = "LUMENSR")
  )
  for (cand in template_candidates) {
    if (nzchar(cand) && file.exists(cand)) return(cand)
  }
  NULL
}

generate_sciendo_simulate_report <- function(output, dir, lang = "id") {
  report_params <- list(
    start_time  = output$start_time,
    end_time    = output$end_time,
    inputs      = output$inputs,
    session_log = output$session_log
  )
  tmpl_name <- if (identical(tolower(lang), "en")) {
    "sciendo_simulate_report_template.Rmd"
  } else {
    "sciendo_simulate_report_template_INA.Rmd"
  }
  template_path <- resolve_sciendo_report_template(tmpl_name)
  if (is.null(template_path)) {
    template_path <- file.path("..", "report_template", tmpl_name)
  }

  output_file <- paste0("sciendo_simulate_report_", Sys.Date(), ".html")

  rmarkdown::render(
    template_path,
    output_file = output_file,
    output_dir  = dir,
    params      = report_params
  )
}

# ------------------------------------------------------------ report utils ---

#' Interactive Stacked Area Chart of Land Use Change
#'
#' Builds a Plotly stacked area chart from wide-format land use data.
#'
#' @param luc_data_wide Data frame in wide format.
#' @param class_col Land cover class column name (defaults to column 2).
#' @param id_col Row identifier column name (defaults to column 1).
#' @param chart_title Chart title.
#' @param x_axis_label X-axis label.
#' @param y_axis_label Y-axis label.
#' @return A `plotly` object.
#' @importFrom dplyr mutate across all_of
#' @importFrom tidyr pivot_longer
#' @importFrom rlang sym :=
#' @importFrom readr parse_number
#' @importFrom ggthemes tableau_color_pal
#' @importFrom plotly plot_ly layout
#' @export
plot_interactive_stacked_area <- function(luc_data_wide,
                                          class_col = if ("Landcover" %in% names(luc_data_wide)) "Landcover" else if ("LC" %in% names(luc_data_wide)) "LC" else "LC",
                                          id_col    = if ("ID" %in% names(luc_data_wide)) "ID" else "ID",
                                          cat_table = NULL,
                                          chart_title  = "Land Use Change",
                                          x_axis_label = "Year / Time Step",
                                          y_axis_label = "Proportion (%)") {
  required_cols <- c(class_col, id_col)
  if (!all(required_cols %in% names(luc_data_wide))) {
    stop(paste("The provided data frame must contain the columns:",
               paste(required_cols, collapse = ", ")))
  }
  
  clean_data_wide <- luc_data_wide %>%
    dplyr::mutate(
      dplyr::across(
        .cols = -dplyr::all_of(required_cols),
        .fns  = ~ if (is.numeric(.x)) .x else readr::parse_number(as.character(.x))
      )
    )
  
  clean_data_wide[[class_col]] <- factor(
    clean_data_wide[[class_col]],
    levels = unique(clean_data_wide[[class_col]])
  )
  
  luc_data_long <- clean_data_wide %>%
    tidyr::pivot_longer(
      cols      = -dplyr::all_of(required_cols),
      names_to  = "Year",
      values_to = "Area"
    ) %>%
    dplyr::mutate(
      Year_Clean = sub("^X(?=[0-9])", "", Year, perl = TRUE),
      Year = factor(Year_Clean, levels = unique(Year_Clean))
    ) %>%
    dplyr::group_by(Year) %>%
    dplyr::mutate(
      Total_Area = sum(Area, na.rm = TRUE),
      Percentage = ifelse(Total_Area > 0, (Area / Total_Area) * 100, 0)
    ) %>%
    dplyr::ungroup()
  
  unique_classes <- levels(clean_data_wide[[class_col]])
  n_colors       <- length(unique_classes)
  
  predefined_50_colors <- c(
    "#4E79A7", "#A0CBE8", "#F28E2B", "#FFBE7D", "#59A14F", "#8CD17D", "#B6992D", "#F1CE63",
    "#499894", "#86BCB6", "#E15759", "#FF9D9A", "#79706E", "#BAB0AC", "#D37295", "#FABFD2",
    "#B07AA1", "#D4A6C8", "#9D7660", "#D7B5A6", "#E6194B", "#3CB44B", "#FFE119", "#4363D8",
    "#F58231", "#911EB4", "#46F0F0", "#F032E6", "#BCF60C", "#FABEBE", "#008080", "#E6BEFF",
    "#9A6324", "#FFFAC8", "#800000", "#AAFFC3", "#808000", "#FFD8B1", "#000075", "#A9A9A9",
    "#231F20", "#1170AA", "#A2C8EC", "#FFBC79", "#C85200", "#FF9DA7", "#D55E00", "#59A14F",
    "#EDC948", "#66A61E"
  )
  
  if (!is.null(cat_table) && "color_palette" %in% names(cat_table) && ncol(cat_table) >= 2) {
    category_col_name <- names(cat_table)[2]
    matched_colors <- cat_table$color_palette[match(unique_classes, cat_table[[category_col_name]])]
    missing_idx <- which(is.na(matched_colors) | matched_colors == "")
    if (length(missing_idx) > 0) {
      fallback_cols <- if (length(missing_idx) <= length(predefined_50_colors)) {
        predefined_50_colors[seq_along(missing_idx)]
      } else {
        grDevices::colorRampPalette(predefined_50_colors)(length(missing_idx))
      }
      matched_colors[missing_idx] <- fallback_cols
    }
    selected_palette <- matched_colors
  } else {
    selected_palette <- if (n_colors <= length(predefined_50_colors)) {
      predefined_50_colors[1:n_colors]
    } else {
      grDevices::colorRampPalette(predefined_50_colors)(n_colors)
    }
  }
  
  color_formula <- as.formula(paste0("~`", class_col, "`"))
  text_formula  <- as.formula(
    paste0(
      "~paste0('<b>', `", class_col, "`, '</b><br>', ",
      "'Tahun / Step: ', Year, '<br>', ",
      "'Proporsi: ', sprintf('%.2f', Percentage), '%<br>', ",
      "'Luas: ', scales::comma(round(Area, 2)), ' ha')"
    )
  )
  
  plotly::plot_ly(
    data       = luc_data_long,
    x          = ~Year,
    y          = ~Percentage,
    color      = color_formula,
    colors     = selected_palette,
    type       = "scatter",
    mode       = "lines",
    stackgroup = "one",
    line       = list(width = 0),
    hoverinfo  = "text",
    text       = text_formula
  ) %>%
    plotly::layout(
      title = chart_title,
      xaxis = list(
        title = x_axis_label,
        type = "category",
        categoryorder = "array",
        categoryarray = levels(luc_data_long$Year),
        tickmode = "array",
        tickvals = levels(luc_data_long$Year)
      ),
      yaxis = list(title = y_axis_label, range = c(0, 100)),
      legend = list(orientation = "h", x = 0.5, y = -0.2, xanchor = "center")
    )
}

#' Resolve Wide LULC Data and Colors for Default Charts
#'
#' Converts wide-format land use area data to long format with percentages and
#' resolved hex colors from `cat_table$color_palette` or a contrasting palette.
#'
#' @param luc_data_wide Data frame in wide format (ID, class name, year columns).
#' @param cat_table Optional lookup table with `color_palette`.
#' @param class_col Land cover class column name.
#' @param id_col ID column name.
#' @return A list with `long_df`, `classes`, `years`, and `color_map`.
resolve_lulc_colors <- function(n, existing = NULL) {
  predefined_colors <- c(
    "#006400", "#32CD32", "#66CDAA", "#D2691E", "#E6AB02", "#E6194B",
    "#4E79A7", "#F28E2B", "#E15759", "#76B7B2", "#59A14F", "#EDC948",
    "#B07AA1", "#FF9DA7", "#9C755F", "#4363D8", "#911EB4", "#008080",
    "#F58231", "#46F0F0", "#F032E6", "#BCF60C", "#808000", "#A0522D"
  )
  fallback_cols <- if (n <= length(predefined_colors)) {
    predefined_colors[seq_len(n)]
  } else {
    grDevices::colorRampPalette(predefined_colors)(n)
  }
  if (is.null(existing) || length(existing) == 0L) {
    return(fallback_cols)
  }
  out <- as.character(existing)
  if (length(out) < n) out <- c(out, rep(NA_character_, n - length(out)))
  out <- out[seq_len(n)]
  valid_hex <- !is.na(out) & grepl("^#[0-9A-Fa-f]{6}$", trimws(out))
  out[!valid_hex] <- fallback_cols[!valid_hex]
  trimws(out)
}

prepare_luc_long_with_colors <- function(luc_data_wide,
                                         cat_table = NULL,
                                         class_col = names(luc_data_wide)[2],
                                         id_col = names(luc_data_wide)[1]) {
  required_cols <- c(id_col, class_col)
  clean_data_wide <- luc_data_wide %>%
    dplyr::mutate(
      dplyr::across(
        -dplyr::all_of(required_cols),
        ~ as.numeric(gsub(",", "", as.character(.x)))
      )
    )

  classes <- unique(as.character(clean_data_wide[[class_col]]))
  long_df <- clean_data_wide %>%
    tidyr::pivot_longer(
      cols      = -dplyr::all_of(required_cols),
      names_to  = "Year",
      values_to = "Area"
    ) %>%
    dplyr::mutate(
      Class      = as.character(.data[[class_col]]),
      ID_val     = .data[[id_col]],
      Year_Clean = sub("^X(?=[0-9])", "", Year, perl = TRUE)
    ) %>%
    dplyr::group_by(Year_Clean) %>%
    dplyr::mutate(
      Total_Area = sum(Area, na.rm = TRUE),
      Percentage = ifelse(Total_Area > 0, (Area / Total_Area) * 100, 0)
    ) %>%
    dplyr::ungroup()

  color_map <- stats::setNames(resolve_lulc_colors(length(classes)), classes)

  if (!is.null(cat_table) && "color_palette" %in% names(cat_table)) {
    cat_id_col <- names(cat_table)[1]
    cat_nm_col <- names(cat_table)[2]
    for (cls in classes) {
      idx_m <- which(as.character(cat_table[[cat_nm_col]]) == cls)
      if (length(idx_m) == 0) {
        cls_id <- unique(long_df$ID_val[long_df$Class == cls])
        idx_m <- which(as.character(cat_table[[cat_id_col]]) %in% as.character(cls_id))
      }
      if (length(idx_m) > 0) {
        col_val <- as.character(cat_table$color_palette[idx_m[1]])
        if (!is.na(col_val) && grepl("^#[0-9A-Fa-f]{6}$", trimws(col_val))) {
          color_map[cls] <- trimws(col_val)
        }
      }
    }
  }

  list(
    long_df   = long_df,
    classes   = classes,
    years     = unique(long_df$Year_Clean),
    color_map = color_map
  )
}

#' Multi-Line LULC Area Trajectory Chart (Default Report)
#'
#' Displays all LULC class area (ha) trajectories by default with lookup colors,
#' an "All Classes" + per-class dropdown, and clickable legend toggling.
#'
#' @export
build_sciendo_multiselect <- function(id, label, items, placeholder = "Pilih...", selected = character(0)) {
  opts <- lapply(seq_along(items), function(i) {
    val <- items[i]
    chk <- if (val %in% selected) "checked" else NULL
    htmltools::tags$label(
      class = "sc-ms-item",
      htmltools::tags$input(type = "checkbox", value = val, checked = chk),
      htmltools::tags$span(val)
    )
  })
  htmltools::tags$div(
    class = "sc-ms-wrap",
    id = id,
    `data-placeholder` = placeholder,
    htmltools::tags$span(class = "sc-ms-label", label),
    htmltools::tags$div(
      class = "sc-ms-box",
      htmltools::tags$button(
        type = "button",
        class = "sc-ms-toggle",
        htmltools::tags$span(class = "sc-ms-display", placeholder),
        htmltools::tags$span(class = "sc-ms-caret", HTML("&#9662;"))
      ),
      htmltools::tags$div(class = "sc-ms-menu", opts)
    )
  )
}

sciendo_multiselect_assets <- function() {
  htmltools::tags$div(
    htmltools::tags$style(HTML("
      .sc-ctrl-bar { display:flex; flex-wrap:nowrap; align-items:center; gap:10px; margin-bottom:10px; width:100%; }
      .sc-ctrl-select { width:175px; flex:0 0 auto; height:34px; padding:4px 8px; font-size:13px; line-height:1.4; }
      .sc-ms-wrap { display:inline-flex; align-items:center; gap:6px; position:relative; font-size:13px; flex:1 1 0; min-width:0; }
      .sc-ms-label { font-weight:600; white-space:nowrap; margin:0; font-size:13px; }
      .sc-ms-box { position:relative; flex:1 1 auto; min-width:120px; }
      .sc-ms-toggle {
        width:100%; height:34px; min-height:34px; padding:4px 8px; background:#fff; border:1px solid #ced4da;
        border-radius:4px; display:flex; align-items:center; justify-content:space-between; gap:6px;
        cursor:pointer; text-align:left; font-size:13px; color:#333;
      }
      .sc-ms-display { display:flex; flex-wrap:nowrap; gap:4px; align-items:center; overflow:hidden; flex:1; }
      .sc-ms-chip {
        background:#e9f2ff; color:#0b5ed7; border:1px solid #b6d4fe; border-radius:3px;
        padding:1px 6px; font-size:12px; white-space:nowrap; max-width:140px; overflow:hidden; text-overflow:ellipsis;
      }
      .sc-ms-caret { color:#6c757d; flex-shrink:0; font-size:11px; }
      .sc-ms-menu {
        display:none; position:absolute; top:100%; left:0; right:0; z-index:9999; margin-top:2px;
        background:#fff; border:1px solid #ced4da; border-radius:4px; box-shadow:0 4px 12px rgba(0,0,0,0.12);
        max-height:240px; overflow-y:auto; padding:4px 0;
      }
      .sc-ms-box.open .sc-ms-menu { display:block; }
      .sc-ms-item {
        display:flex; align-items:center; gap:8px; padding:5px 10px; margin:0; cursor:pointer;
        font-weight:400; font-size:13px; user-select:none;
      }
      .sc-ms-item:hover { background:#f1f3f5; }
      .sc-ms-item input[type=checkbox] { margin:0; cursor:pointer; flex-shrink:0; }
      .sc-ms-item.disabled { opacity:0.45; pointer-events:none; }
      .sc-mrg-wrap { position:relative; display:inline-flex; align-items:center; flex:0 0 auto; }
      .sc-mrg-btn {
        height:34px; padding:4px 10px; font-size:13px; background:#fff; border:1px solid #ced4da;
        border-radius:4px; cursor:pointer; color:#096456; font-weight:600; white-space:nowrap;
        display:inline-flex; align-items:center; gap:5px;
      }
      .sc-mrg-btn:hover { background:#f1f5f9; border-color:#096456; }
      .sc-mrg-pop {
        display:none; position:absolute; top:100%; right:0; z-index:9999; margin-top:4px; width:290px;
        background:#fff; border:1px solid #ced4da; border-radius:6px; box-shadow:0 6px 18px rgba(0,0,0,0.15);
        padding:10px; font-size:13px;
      }
      .sc-mrg-wrap.open .sc-mrg-pop { display:block; }
      .sc-mrg-pop-list { max-height:190px; overflow-y:auto; border:1px solid #e9ecef; border-radius:4px; margin:8px 0; }
      .sc-mrg-chips { display:flex; flex-wrap:wrap; gap:6px; margin-bottom:8px; }
      .sc-mrg-chip {
        display:inline-flex; align-items:center; gap:6px; padding:2px 8px; border-radius:12px;
        font-size:12px; font-weight:500; color:#fff;
      }
      .sc-mrg-chip button {
        background:none; border:none; color:#fff; cursor:pointer; padding:0; font-size:13px; line-height:1; opacity:0.85;
      }
      .sc-mrg-chip button:hover { opacity:1; }
    ")),
    htmltools::tags$script(HTML("
      (function(){
        if (window.__scMsBound) return;
        window.__scMsBound = true;
        window.__scMsGetSelected = function(wrap) {
          if (!wrap) return [];
          var res = [];
          wrap.querySelectorAll('.sc-ms-menu input[type=checkbox]:checked').forEach(function(cb){ res.push(cb.value); });
          return res;
        };
        window.__scMsRenderDisplay = function(wrap) {
          if (!wrap) return;
          var disp = wrap.querySelector('.sc-ms-display');
          var ph = wrap.getAttribute('data-placeholder') || 'Pilih...';
          var sel = window.__scMsGetSelected(wrap);
          disp.innerHTML = '';
          if (sel.length === 0) {
            var sp = document.createElement('span');
            sp.style.color = '#6c757d';
            sp.textContent = ph;
            disp.appendChild(sp);
          } else {
            sel.slice(0, 3).forEach(function(v){
              var chip = document.createElement('span');
              chip.className = 'sc-ms-chip';
              chip.textContent = v;
              chip.title = v;
              disp.appendChild(chip);
            });
            if (sel.length > 3) {
              var more = document.createElement('span');
              more.className = 'sc-ms-chip';
              more.textContent = '+' + (sel.length - 3);
              disp.appendChild(more);
            }
          }
        };
        document.addEventListener('click', function(e) {
          var toggle = e.target.closest('.sc-ms-toggle');
          if (toggle) {
            var box = toggle.closest('.sc-ms-box');
            var wasOpen = box.classList.contains('open');
            document.querySelectorAll('.sc-ms-box.open').forEach(function(b){ b.classList.remove('open'); });
            if (!wasOpen) box.classList.add('open');
            e.stopPropagation();
            return;
          }
          if (!e.target.closest('.sc-ms-menu')) {
            document.querySelectorAll('.sc-ms-box.open').forEach(function(b){ b.classList.remove('open'); });
          }
        });
        document.addEventListener('change', function(e) {
          if (e.target.matches('.sc-ms-menu input[type=checkbox]')) {
            var wrap = e.target.closest('.sc-ms-wrap');
            window.__scMsRenderDisplay(wrap);
            wrap.dispatchEvent(new CustomEvent('sc:change', { bubbles: true, detail: { selected: window.__scMsGetSelected(wrap) } }));
          }
        });
        document.addEventListener('DOMContentLoaded', function() {
          document.querySelectorAll('.sc-ms-wrap').forEach(window.__scMsRenderDisplay);
        });
      })();
    "))
  )
}

plot_default_trajectory_lines <- function(luc_data_wide,
                                          cat_table = NULL,
                                          chart_title = "Projected LULC Area Trajectory",
                                          all_label = "All Classes",
                                          x_axis_label = "Year",
                                          y_axis_label = "Area (ha)",
                                          exclude_label = "Kecualikan kelas:",
                                          merge_label = "Gabungkan kelas:",
                                          merge_prefix = "Gabungan") {
  prep <- prepare_luc_long_with_colors(luc_data_wide, cat_table = cat_table)
  long_df <- prep$long_df
  classes <- prep$classes
  color_map <- prep$color_map

  plot_id <- paste0("def-traj-", paste0(sample(c(letters, 0:9), 6), collapse = ""))
  p <- plotly::plot_ly()
  p$elementId <- plot_id
  for (cls in classes) {
    sub_df <- long_df[long_df$Class == cls, , drop = FALSE]
    p <- p %>% plotly::add_trace(
      x = sub_df$Year_Clean,
      y = sub_df$Area,
      type = "scatter",
      mode = "lines+markers",
      name = cls,
      line = list(color = unname(color_map[cls]), width = 2.5),
      marker = list(color = unname(color_map[cls]), size = 7),
      customdata = sub_df$Percentage,
      hovertemplate = paste0(
        "<b>", cls, "</b><br>", x_axis_label, ": %{x}<br>",
        y_axis_label, ": %{y:,.0f} (%{customdata:.1f}%)<extra></extra>"
      )
    )
  }

  p <- p %>% plotly::layout(
    title = list(text = paste0(chart_title, " (", all_label, ")"), x = 0.02),
    margin = list(t = 45, r = 20, b = 50),
    xaxis = list(title = x_axis_label, type = "category"),
    yaxis = list(title = y_axis_label, tickformat = ",", autorange = TRUE),
    legend = list(orientation = "v", x = 1.02, y = 1)
  )

  sel_id <- paste0(plot_id, "-sel")
  exc_id <- paste0(plot_id, "-exc")
  mrg_id <- paste0(plot_id, "-mrg")

  mrg_btn_id <- paste0(plot_id, "-mrg-btn")
  mrg_pop_id <- paste0(plot_id, "-mrg-pop")
  mrg_name_id <- paste0(plot_id, "-mrg-name")
  mrg_add_id <- paste0(plot_id, "-mrg-add")
  mrg_chips_id <- paste0(plot_id, "-mrg-chips")

  is_en_lbl <- identical(all_label, "All Classes")
  mrg_btn_txt <- if (is_en_lbl) "+ Merge classes" else "+ Gabungan kelas"
  mrg_name_ph <- if (is_en_lbl) "Group name (e.g. Natural Forest)" else "Nama grup (mis. Hutan Alam)"
  mrg_add_txt <- if (is_en_lbl) "Add Group" else "Tambah Grup"

  opts <- c(
    list(htmltools::tags$option(value = "ALL", all_label)),
    lapply(seq_along(classes), function(i) htmltools::tags$option(value = i - 1L, classes[i]))
  )

  mrg_pop_items <- lapply(classes, function(cls) {
    htmltools::tags$label(
      class = "sc-ms-item",
      htmltools::tags$input(type = "checkbox", value = cls),
      htmltools::tags$span(cls)
    )
  })

  ctrl_bar <- htmltools::tags$div(
    class = "sc-ctrl-bar",
    htmltools::tags$select(
      id = sel_id,
      class = "form-control input-sm sc-ctrl-select",
      opts
    ),
    build_sciendo_multiselect(exc_id, exclude_label, classes, placeholder = all_label),
    htmltools::tags$div(
      class = "sc-mrg-wrap",
      id = mrg_id,
      htmltools::tags$button(type = "button", id = mrg_btn_id, class = "sc-mrg-btn", mrg_btn_txt),
      htmltools::tags$div(
        id = mrg_pop_id,
        class = "sc-mrg-pop",
        htmltools::tags$input(
          type = "text", id = mrg_name_id, class = "form-control input-sm",
          style = "width:100%; height:32px; font-size:13px;",
          placeholder = mrg_name_ph
        ),
        htmltools::tags$div(class = "sc-mrg-pop-list", mrg_pop_items),
        htmltools::tags$button(
          type = "button", id = mrg_add_id,
          class = "btn btn-primary btn-sm",
          style = "width:100%; background:#096456; border-color:#096456; font-size:13px;",
          mrg_add_txt
        )
      )
    )
  )
  chips_bar <- htmltools::tags$div(id = mrg_chips_id, class = "sc-mrg-chips", style = "display:none;")

  js_cfg <- paste0(
    "var plotId = ", jsonlite::toJSON(plot_id, auto_unbox = TRUE), ";\n",
    "var selId = ", jsonlite::toJSON(sel_id, auto_unbox = TRUE), ";\n",
    "var excId = ", jsonlite::toJSON(exc_id, auto_unbox = TRUE), ";\n",
    "var mrgId = ", jsonlite::toJSON(mrg_id, auto_unbox = TRUE), ";\n",
    "var mrgBtnId = ", jsonlite::toJSON(mrg_btn_id, auto_unbox = TRUE), ";\n",
    "var mrgNameId = ", jsonlite::toJSON(mrg_name_id, auto_unbox = TRUE), ";\n",
    "var mrgAddId = ", jsonlite::toJSON(mrg_add_id, auto_unbox = TRUE), ";\n",
    "var mrgChipsId = ", jsonlite::toJSON(mrg_chips_id, auto_unbox = TRUE), ";\n",
    "var classes = ", jsonlite::toJSON(classes, auto_unbox = FALSE), ";\n",
    "var chartTitle = ", jsonlite::toJSON(chart_title, auto_unbox = TRUE), ";\n",
    "var allLabel = ", jsonlite::toJSON(all_label, auto_unbox = TRUE), ";\n",
    "var mergePrefix = ", jsonlite::toJSON(merge_prefix, auto_unbox = TRUE), ";\n",
    "var xLabel = ", jsonlite::toJSON(x_axis_label, auto_unbox = TRUE), ";\n",
    "var yLabel = ", jsonlite::toJSON(y_axis_label, auto_unbox = TRUE), ";\n"
  )

  js_hook <- htmltools::tags$script(HTML(paste0(
    "(function(){\n",
    js_cfg,
    "      var palette = ['#096456', '#D97706', '#2563EB', '#9333EA', '#DC2626', '#0D9488', '#4F46E5'];
      var groups = [];

      function usedInGroups() {
        var used = {};
        groups.forEach(function(g){ g.classes.forEach(function(c){ used[c] = true; }); });
        return used;
      }

      function refreshBuilderOptions() {
        var mrgWrap = document.getElementById(mrgId);
        if (!mrgWrap) return;
        var used = usedInGroups();
        mrgWrap.querySelectorAll('.sc-mrg-pop-list .sc-ms-item').forEach(function(lbl){
          var cb = lbl.querySelector('input[type=checkbox]');
          if (used[cb.value]) {
            cb.checked = false;
            cb.disabled = true;
            lbl.classList.add('disabled');
          } else {
            cb.disabled = false;
            lbl.classList.remove('disabled');
          }
        });
      }

      function renderGroupChips() {
        var box = document.getElementById(mrgChipsId);
        if (!box) return;
        box.innerHTML = '';
        if (groups.length === 0) { box.style.display = 'none'; return; }
        box.style.display = 'flex';
        groups.forEach(function(g, idx){
          var chip = document.createElement('span');
          chip.className = 'sc-mrg-chip';
          chip.style.background = g.color;
          chip.title = g.classes.join(', ');
          var txt = document.createElement('span');
          txt.textContent = g.name + ' (' + g.classes.length + ')';
          var btn = document.createElement('button');
          btn.type = 'button';
          btn.innerHTML = '&times;';
          btn.onclick = function() {
            groups.splice(idx, 1);
            refreshBuilderOptions();
            renderGroupChips();
            applyTrajFilters();
          };
          chip.appendChild(txt);
          chip.appendChild(btn);
          box.appendChild(chip);
        });
      }

      function applyTrajFilters() {
        var el = document.getElementById(plotId);
        var sel = document.getElementById(selId);
        var excWrap = document.getElementById(excId);
        if (!el || !window.Plotly || !el.data) return;

        var selVal = sel ? sel.value : 'ALL';
        var excluded = window.__scMsGetSelected(excWrap);
        var groupedSet = usedInGroups();

        if (el.data.length > classes.length) {
          var delIdx = [];
          for (var d = classes.length; d < el.data.length; d++) delIdx.push(d);
          Plotly.deleteTraces(el, delIdx);
        }

        var vis = [];
        for (var i = 0; i < classes.length; i++) {
          var cls = classes[i];
          var isExc = excluded.indexOf(cls) !== -1;
          var isGrp = (selVal === 'ALL') && !!groupedSet[cls];
          var isSel = (selVal === 'ALL') || (i === parseInt(selVal, 10));
          vis.push(!isExc && !isGrp && isSel);
        }
        Plotly.restyle(el, {visible: vis});

        if (selVal === 'ALL' && groups.length > 0 && el.data[0]) {
          var xVals = el.data[0].x;
          var tracesToAdd = [];
          groups.forEach(function(g){
            var activeCls = g.classes.filter(function(c){ return excluded.indexOf(c) === -1; });
            if (activeCls.length === 0) return;
            var ySum = xVals.map(function(){ return 0; });
            var pctSum = xVals.map(function(){ return 0; });
            activeCls.forEach(function(mc){
              var idx = classes.indexOf(mc);
              if (idx !== -1 && el.data[idx]) {
                for (var k = 0; k < xVals.length; k++) {
                  ySum[k] += Number(el.data[idx].y[k] || 0);
                  if (el.data[idx].customdata) pctSum[k] += Number(el.data[idx].customdata[k] || 0);
                }
              }
            });
            tracesToAdd.push({
              x: xVals,
              y: ySum,
              type: 'scatter',
              mode: 'lines+markers',
              name: g.name,
              line: { color: g.color, width: 3 },
              marker: { color: g.color, size: 8 },
              customdata: pctSum,
              hovertemplate: '<b>' + g.name + '</b><br>' + xLabel + ': %{x}<br>' + yLabel + ': %{y:,.0f} (%{customdata:.1f}%)<extra></extra>'
            });
          });
          if (tracesToAdd.length > 0) Plotly.addTraces(el, tracesToAdd);
        }

        var selText = sel ? sel.options[sel.selectedIndex].text : allLabel;
        Plotly.relayout(el, {
          'title.text': chartTitle + ': ' + selText,
          'yaxis.autorange': true
        });

        document.dispatchEvent(new CustomEvent('sciendo:excludeSync', { detail: { excluded: excluded } }));
      }

      document.addEventListener('DOMContentLoaded', function() {
        var sel = document.getElementById(selId);
        var excWrap = document.getElementById(excId);
        var mrgWrap = document.getElementById(mrgId);
        var mrgBtn = document.getElementById(mrgBtnId);
        var mrgAdd = document.getElementById(mrgAddId);
        var mrgName = document.getElementById(mrgNameId);

        if (sel) sel.addEventListener('change', applyTrajFilters);
        if (excWrap) excWrap.addEventListener('sc:change', applyTrajFilters);

        if (mrgBtn && mrgWrap) {
          mrgBtn.addEventListener('click', function(e) {
            e.stopPropagation();
            mrgWrap.classList.toggle('open');
          });
          document.addEventListener('click', function(e) {
            if (!e.target.closest('#' + mrgId)) mrgWrap.classList.remove('open');
          });
        }

        if (mrgAdd && mrgWrap) {
          mrgAdd.addEventListener('click', function() {
            var checked = [];
            mrgWrap.querySelectorAll('.sc-mrg-pop-list input[type=checkbox]:checked').forEach(function(cb){
              checked.push(cb.value);
            });
            if (checked.length === 0) return;
            var rawName = mrgName ? mrgName.value.trim() : '';
            var grpName = rawName || (mergePrefix + ' ' + (groups.length + 1));
            var color = palette[groups.length % palette.length];
            groups.push({ name: grpName, classes: checked, color: color });
            if (mrgName) mrgName.value = '';
            mrgWrap.classList.remove('open');
            refreshBuilderOptions();
            renderGroupChips();
            applyTrajFilters();
          });
        }
      });
    })();
  ")))

  htmlwidgets::prependContent(p, htmltools::tagList(sciendo_multiselect_assets(), ctrl_bar, chips_bar, js_hook))
}

#' Horizontal Stacked Bar Landscape Composition Chart (Default Report)
#'
#' Displays all simulation years on the Y-axis as horizontal stacked bars in
#' hectares, with percentage included in hover tooltips.
#'
#' @export
plot_default_horizontal_composition <- function(luc_data_wide,
                                                cat_table = NULL,
                                                chart_title = "Landscape Composition Overview",
                                                x_axis_label = "Area (ha)",
                                                y_axis_label = "Year") {
  prep <- prepare_luc_long_with_colors(luc_data_wide, cat_table = cat_table)
  long_df <- prep$long_df
  long_df$Year_Factor <- factor(long_df$Year_Clean, levels = rev(prep$years))
  long_df$Class_Factor <- factor(long_df$Class, levels = prep$classes)

  comp_id <- paste0("def-comp-", paste0(sample(c(letters, 0:9), 6), collapse = ""))
  p <- plotly::plot_ly(
    data = long_df,
    x = ~Area,
    y = ~Year_Factor,
    color = ~Class_Factor,
    colors = unname(prep$color_map[prep$classes]),
    type = "bar",
    orientation = "h",
    customdata = ~Percentage,
    hovertemplate = paste0("%{y}<br>%{fullData.name}: %{x:,.0f} ha (%{customdata:.1f}%)<extra></extra>")
  ) %>%
    plotly::layout(
      barmode = "stack",
      title = list(text = chart_title, x = 0.02),
      margin = list(t = 45, r = 20, b = 50),
      xaxis = list(title = x_axis_label, tickformat = ",", autorange = TRUE),
      yaxis = list(title = y_axis_label),
      legend = list(orientation = "v", x = 1.02, y = 1)
    )
  p$elementId <- comp_id

  sync_js <- htmltools::tags$script(HTML(sprintf("
    document.addEventListener('sciendo:excludeSync', function(e) {
      var el = document.getElementById(%s);
      if (!el || !window.Plotly || !el.data) return;
      var excluded = (e.detail && e.detail.excluded) ? e.detail.excluded : [];
      var vis = el.data.map(function(tr) {
        return excluded.indexOf(tr.name) === -1;
      });
      Plotly.restyle(el, {visible: vis});
      Plotly.relayout(el, {'xaxis.autorange': true});
    });
  ", jsonlite::toJSON(comp_id, auto_unbox = TRUE))))

  htmlwidgets::prependContent(p, sync_js)
}

plot_default_landscape_tabs <- function(luc_data_wide,
                                        cat_table = NULL,
                                        traj_title = "Tren Luas Tutupan/Penggunaan Lahan Terproyeksi",
                                        comp_title = "Gambaran Komposisi Lanskap",
                                        tab_traj_label = "Grafik Tren Luas Tutupan/Penggunaan Lahan Terproyeksi",
                                        tab_comp_label = "Gambaran Komposisi Lanskap",
                                        all_label = "Semua Kelas",
                                        x_year_label = "Tahun",
                                        y_area_label = "Luas (ha)",
                                        exclude_label = "Kecualikan kelas:",
                                        merge_label = "Gabungkan kelas:",
                                        merge_prefix = "Gabungan",
                                        narration_text = NULL) {
  prep <- prepare_luc_long_with_colors(luc_data_wide, cat_table = cat_table)
  long_df <- prep$long_df
  classes <- prep$classes
  color_map <- prep$color_map

  uid <- paste0(sample(c(letters, 0:9), 6), collapse = "")
  plot_id <- paste0("sc-traj-", uid)
  comp_id <- paste0("sc-comp-", uid)
  sel_id  <- paste0("sc-sel-", uid)
  exc_id  <- paste0("sc-exc-", uid)
  mrg_id  <- paste0("sc-mrg-", uid)
  mrg_btn_id   <- paste0("sc-mrg-btn-", uid)
  mrg_name_id  <- paste0("sc-mrg-name-", uid)
  mrg_add_id   <- paste0("sc-mrg-add-", uid)
  mrg_chips_id <- paste0("sc-mrg-chips-", uid)
  tab1_id <- paste0("sc-tab1-", uid)
  tab2_id <- paste0("sc-tab2-", uid)

  # 1. Trajectory Line Chart
  p_traj <- plotly::plot_ly()
  p_traj$elementId <- plot_id
  for (cls in classes) {
    sub_df <- long_df[long_df$Class == cls, , drop = FALSE]
    p_traj <- p_traj %>% plotly::add_trace(
      x = sub_df$Year_Clean,
      y = sub_df$Area,
      type = "scatter",
      mode = "lines+markers",
      name = cls,
      line = list(color = unname(color_map[cls]), width = 2.5),
      marker = list(color = unname(color_map[cls]), size = 7),
      customdata = sub_df$Percentage,
      hovertemplate = paste0(
        "<b>", cls, "</b><br>", x_year_label, ": %{x}<br>",
        y_area_label, ": %{y:,.0f} (%{customdata:.1f}%)<extra></extra>"
      )
    )
  }
  p_traj <- p_traj %>% plotly::layout(
    title = list(text = paste0(traj_title, " (", all_label, ")"), x = 0.02),
    margin = list(t = 45, r = 20, b = 50),
    xaxis = list(title = x_year_label, type = "category"),
    yaxis = list(title = y_area_label, tickformat = ",", autorange = TRUE),
    legend = list(orientation = "v", x = 1.02, y = 1)
  )

  # 2. Composition Stacked Bar Chart
  long_comp <- long_df
  long_comp$Year_Factor <- factor(long_comp$Year_Clean, levels = rev(prep$years))
  p_comp <- plotly::plot_ly()
  p_comp$elementId <- comp_id
  for (cls in classes) {
    sub_df <- long_comp[long_comp$Class == cls, , drop = FALSE]
    p_comp <- p_comp %>% plotly::add_trace(
      x = sub_df$Area,
      y = sub_df$Year_Factor,
      type = "bar",
      orientation = "h",
      name = cls,
      marker = list(color = unname(color_map[cls])),
      customdata = sub_df$Percentage,
      hovertemplate = paste0("%{y}<br>", cls, ": %{x:,.0f} ha (%{customdata:.1f}%)<extra></extra>")
    )
  }
  p_comp <- p_comp %>% plotly::layout(
    barmode = "stack",
    title = list(text = comp_title, x = 0.02),
    margin = list(t = 45, r = 20, b = 50),
    xaxis = list(title = y_area_label, tickformat = ",", autorange = TRUE),
    yaxis = list(title = x_year_label),
    legend = list(orientation = "v", x = 1.02, y = 1)
  )

  is_en_lbl <- identical(all_label, "All Classes")
  mrg_btn_txt <- if (is_en_lbl) "+ Merge classes" else "+ Gabungan kelas"
  mrg_name_ph <- if (is_en_lbl) "Group name (e.g. Natural Forest)" else "Nama grup (mis. Hutan Alam)"
  mrg_add_txt <- if (is_en_lbl) "Add Group" else "Tambah Grup"

  opts <- c(
    list(htmltools::tags$option(value = "ALL", all_label)),
    lapply(seq_along(classes), function(i) htmltools::tags$option(value = i - 1L, classes[i]))
  )
  mrg_pop_items <- lapply(classes, function(cls) {
    htmltools::tags$label(
      class = "sc-ms-item",
      htmltools::tags$input(type = "checkbox", value = cls),
      htmltools::tags$span(cls)
    )
  })

  ctrl_bar <- htmltools::tags$div(
    class = "sc-ctrl-bar",
    htmltools::tags$select(id = sel_id, class = "form-control input-sm sc-ctrl-select", opts),
    build_sciendo_multiselect(exc_id, exclude_label, classes, placeholder = all_label),
    htmltools::tags$div(
      class = "sc-mrg-wrap", id = mrg_id,
      htmltools::tags$button(type = "button", id = mrg_btn_id, class = "sc-mrg-btn", mrg_btn_txt),
      htmltools::tags$div(
        class = "sc-mrg-pop",
        htmltools::tags$input(
          type = "text", id = mrg_name_id, class = "form-control input-sm",
          style = "width:100%; height:32px; font-size:13px;", placeholder = mrg_name_ph
        ),
        htmltools::tags$div(class = "sc-mrg-pop-list", mrg_pop_items),
        htmltools::tags$button(
          type = "button", id = mrg_add_id, class = "btn btn-primary btn-sm",
          style = "width:100%; background:#096456; border-color:#096456; font-size:13px;", mrg_add_txt
        )
      )
    )
  )
  chips_bar <- htmltools::tags$div(id = mrg_chips_id, class = "sc-mrg-chips", style = "display:none;")

  tabs_ui <- htmltools::tags$div(
    class = "tabbable",
    htmltools::tags$ul(
      class = "nav nav-tabs", role = "tablist",
      htmltools::tags$li(
        class = "active",
        htmltools::tags$a(href = paste0("#", tab1_id), `data-toggle` = "tab", `data-bs-toggle` = "tab", `data-sc-plot` = plot_id, tab_traj_label)
      ),
      htmltools::tags$li(
        htmltools::tags$a(href = paste0("#", tab2_id), `data-toggle` = "tab", `data-bs-toggle` = "tab", `data-sc-plot` = comp_id, tab_comp_label)
      )
    ),
    htmltools::tags$div(
      class = "tab-content", style = "padding-top:12px;",
      htmltools::tags$div(id = tab1_id, class = "tab-pane active", p_traj),
      htmltools::tags$div(id = tab2_id, class = "tab-pane", p_comp)
    )
  )

  js_cfg <- paste0(
    "var plotId = ", jsonlite::toJSON(plot_id, auto_unbox = TRUE), ",\n",
    "    compId = ", jsonlite::toJSON(comp_id, auto_unbox = TRUE), ",\n",
    "    selId = ", jsonlite::toJSON(sel_id, auto_unbox = TRUE), ",\n",
    "    excId = ", jsonlite::toJSON(exc_id, auto_unbox = TRUE), ",\n",
    "    mrgId = ", jsonlite::toJSON(mrg_id, auto_unbox = TRUE), ",\n",
    "    mrgBtnId = ", jsonlite::toJSON(mrg_btn_id, auto_unbox = TRUE), ",\n",
    "    mrgNameId = ", jsonlite::toJSON(mrg_name_id, auto_unbox = TRUE), ",\n",
    "    mrgAddId = ", jsonlite::toJSON(mrg_add_id, auto_unbox = TRUE), ",\n",
    "    mrgChipsId = ", jsonlite::toJSON(mrg_chips_id, auto_unbox = TRUE), ",\n",
    "    classes = ", jsonlite::toJSON(classes, auto_unbox = FALSE), ",\n",
    "    trajTitle = ", jsonlite::toJSON(traj_title, auto_unbox = TRUE), ",\n",
    "    allLabel = ", jsonlite::toJSON(all_label, auto_unbox = TRUE), ",\n",
    "    mergePrefix = ", jsonlite::toJSON(merge_prefix, auto_unbox = TRUE), ",\n",
    "    xLabel = ", jsonlite::toJSON(x_year_label, auto_unbox = TRUE), ",\n",
    "    yLabel = ", jsonlite::toJSON(y_area_label, auto_unbox = TRUE), ";\n"
  )

  js_hook <- htmltools::tags$script(HTML(paste0(
    "(function(){\n",
    js_cfg,
    "      var palette = ['#096456', '#D97706', '#2563EB', '#9333EA', '#DC2626', '#0D9488', '#4F46E5'];
      var groups = [];

      function usedInGroups() {
        var used = {};
        groups.forEach(function(g){ g.classes.forEach(function(c){ used[c] = true; }); });
        return used;
      }

      function refreshBuilderOptions() {
        var mrgWrap = document.getElementById(mrgId);
        if (!mrgWrap) return;
        var used = usedInGroups();
        mrgWrap.querySelectorAll('.sc-mrg-pop-list .sc-ms-item').forEach(function(lbl){
          var cb = lbl.querySelector('input[type=checkbox]');
          if (used[cb.value]) {
            cb.checked = false; cb.disabled = true; lbl.classList.add('disabled');
          } else {
            cb.disabled = false; lbl.classList.remove('disabled');
          }
        });
      }

      function renderGroupChips() {
        var box = document.getElementById(mrgChipsId);
        if (!box) return;
        box.innerHTML = '';
        if (groups.length === 0) { box.style.display = 'none'; return; }
        box.style.display = 'flex';
        groups.forEach(function(g, idx){
          var chip = document.createElement('span');
          chip.className = 'sc-mrg-chip';
          chip.style.background = g.color;
          chip.title = g.classes.join(', ');
          var txt = document.createElement('span');
          txt.textContent = g.name + ' (' + g.classes.length + ')';
          var btn = document.createElement('button');
          btn.type = 'button';
          btn.innerHTML = '&times;';
          btn.onclick = function() {
            groups.splice(idx, 1);
            refreshBuilderOptions();
            renderGroupChips();
            applySharedFilters();
          };
          chip.appendChild(txt);
          chip.appendChild(btn);
          box.appendChild(chip);
        });
      }

      function applySharedFilters() {
        var elTraj = document.getElementById(plotId);
        var elComp = document.getElementById(compId);
        var sel = document.getElementById(selId);
        var excWrap = document.getElementById(excId);
        var selVal = sel ? sel.value : 'ALL';
        var excluded = window.__scMsGetSelected(excWrap);
        var groupedSet = usedInGroups();

        if (elTraj && window.Plotly && elTraj.data) {
          if (elTraj.data.length > classes.length) {
            var delT = [];
            for (var d = classes.length; d < elTraj.data.length; d++) delT.push(d);
            Plotly.deleteTraces(elTraj, delT);
          }
          var visT = [];
          for (var i = 0; i < classes.length; i++) {
            var cls = classes[i];
            visT.push(excluded.indexOf(cls) === -1 && !(selVal === 'ALL' && groupedSet[cls]) && (selVal === 'ALL' || i === parseInt(selVal, 10)));
          }
          Plotly.restyle(elTraj, {visible: visT});

          if (selVal === 'ALL' && groups.length > 0 && elTraj.data[0]) {
            var xVals = elTraj.data[0].x;
            var addT = [];
            groups.forEach(function(g){
              var activeCls = g.classes.filter(function(c){ return excluded.indexOf(c) === -1; });
              if (activeCls.length === 0) return;
              var ySum = xVals.map(function(){ return 0; });
              var pctSum = xVals.map(function(){ return 0; });
              activeCls.forEach(function(mc){
                var idx = classes.indexOf(mc);
                if (idx !== -1 && elTraj.data[idx]) {
                  for (var k = 0; k < xVals.length; k++) {
                    ySum[k] += Number(elTraj.data[idx].y[k] || 0);
                    if (elTraj.data[idx].customdata) pctSum[k] += Number(elTraj.data[idx].customdata[k] || 0);
                  }
                }
              });
              addT.push({
                x: xVals, y: ySum, type: 'scatter', mode: 'lines+markers', name: g.name,
                line: { color: g.color, width: 3 }, marker: { color: g.color, size: 8 },
                customdata: pctSum,
                hovertemplate: '<b>' + g.name + '</b><br>' + xLabel + ': %{x}<br>' + yLabel + ': %{y:,.0f} (%{customdata:.1f}%)<extra></extra>'
              });
            });
            if (addT.length > 0) Plotly.addTraces(elTraj, addT);
          }
          var selText = sel ? sel.options[sel.selectedIndex].text : allLabel;
          Plotly.relayout(elTraj, { 'title.text': trajTitle + ': ' + selText, 'yaxis.autorange': true });
        }

        if (elComp && window.Plotly && elComp.data) {
          if (elComp.data.length > classes.length) {
            var delC = [];
            for (var d2 = classes.length; d2 < elComp.data.length; d2++) delC.push(d2);
            Plotly.deleteTraces(elComp, delC);
          }
          var visC = [];
          for (var j = 0; j < classes.length; j++) {
            var clsC = classes[j];
            visC.push(excluded.indexOf(clsC) === -1 && !groupedSet[clsC]);
          }
          Plotly.restyle(elComp, {visible: visC});

          if (groups.length > 0 && elComp.data[0]) {
            var yVals = elComp.data[0].y;
            var addC = [];
            groups.forEach(function(g){
              var activeCls = g.classes.filter(function(c){ return excluded.indexOf(c) === -1; });
              if (activeCls.length === 0) return;
              var xSum = yVals.map(function(){ return 0; });
              var pctSum = yVals.map(function(){ return 0; });
              activeCls.forEach(function(mc){
                var idx = classes.indexOf(mc);
                if (idx !== -1 && elComp.data[idx]) {
                  for (var k = 0; k < yVals.length; k++) {
                    xSum[k] += Number(elComp.data[idx].x[k] || 0);
                    if (elComp.data[idx].customdata) pctSum[k] += Number(elComp.data[idx].customdata[k] || 0);
                  }
                }
              });
              addC.push({
                x: xSum, y: yVals, type: 'bar', orientation: 'h', name: g.name,
                marker: { color: g.color }, customdata: pctSum,
                hovertemplate: '%{y}<br>' + g.name + ': %{x:,.0f} ha (%{customdata:.1f}%)<extra></extra>'
              });
            });
            if (addC.length > 0) Plotly.addTraces(elComp, addC);
          }
          Plotly.relayout(elComp, { 'xaxis.autorange': true });
        }
      }

      document.addEventListener('DOMContentLoaded', function() {
        var sel = document.getElementById(selId);
        var excWrap = document.getElementById(excId);
        var mrgWrap = document.getElementById(mrgId);
        var mrgBtn = document.getElementById(mrgBtnId);
        var mrgAdd = document.getElementById(mrgAddId);
        var mrgName = document.getElementById(mrgNameId);

        if (sel) sel.addEventListener('change', applySharedFilters);
        if (excWrap) excWrap.addEventListener('sc:change', applySharedFilters);

        if (mrgBtn && mrgWrap) {
          mrgBtn.addEventListener('click', function(e) { e.stopPropagation(); mrgWrap.classList.toggle('open'); });
          document.addEventListener('click', function(e) { if (!e.target.closest('#' + mrgId)) mrgWrap.classList.remove('open'); });
        }
        if (mrgAdd && mrgWrap) {
          mrgAdd.addEventListener('click', function() {
            var checked = [];
            mrgWrap.querySelectorAll('.sc-mrg-pop-list input[type=checkbox]:checked').forEach(function(cb){ checked.push(cb.value); });
            if (checked.length === 0) return;
            var rawName = mrgName ? mrgName.value.trim() : '';
            var grpName = rawName || (mergePrefix + ' ' + (groups.length + 1));
            var color = palette[groups.length % palette.length];
            groups.push({ name: grpName, classes: checked, color: color });
            if (mrgName) mrgName.value = '';
            mrgWrap.classList.remove('open');
            refreshBuilderOptions();
            renderGroupChips();
            applySharedFilters();
          });
        }

        document.querySelectorAll('a[data-sc-plot]').forEach(function(a){
          a.addEventListener('click', function(){
            var pid = a.getAttribute('data-sc-plot');
            setTimeout(function(){
              var pel = document.getElementById(pid);
              if (pel && window.Plotly) Plotly.Plots.resize(pel);
            }, 60);
          });
        });
      });
    })();
  ")))

  nar_ui <- if (!is.null(narration_text) && nzchar(narration_text)) {
    htmltools::tags$p(class = "text-muted", style = "margin-bottom:10px;", narration_text)
  } else NULL

  htmltools::browsable(htmltools::tagList(sciendo_multiselect_assets(), nar_ui, ctrl_bar, chips_bar, tabs_ui, js_hook))
}

# ------------------------------------------------------------ raster utils ---

#' Calculate Resolution Conversion Factor to Hectares
#'
#' Computes the hectare conversion factor of a raster cell based on its CRS
#' (metre or degree units).
#'
#' @param raster_input A `SpatRaster`.
#' @return Numeric hectare conversion factor.
#' @importFrom terra crs res
#' @export
calc_res_conv_factor_to_ha <- function(raster_input) {
  crs <- terra::crs(raster_input, proj = TRUE)
  
  if (grepl("+units=m", crs)) {
    message("Raster map has a projection in metre unit.")
    conversion_factor <- terra::res(raster_input)[1] * terra::res(raster_input)[2] / 10000
    message(paste("Raster map has ", conversion_factor,
                  " Ha spatial resolution. Pre-QuES will automatically generate data in Ha unit."))
  } else if (grepl("+proj=longlat", crs)) {
    message("Raster map has a projection in degree unit.")
    conversion_factor <- terra::res(raster_input)[1] * terra::res(raster_input)[2] *
      (111319.9 ^ 2) / 10000
    message(paste("Raster map has ", conversion_factor,
                  " Ha spatial resolution. Pre-QuES will automatically generate data in Ha unit."))
  } else {
    stop("Projection of the raster map is unknown")
  }
  
  conversion_factor
}

#' Calculate Land Cover Frequency for Multiple Rasters
#'
#' Returns a frequency table for each raster layer, sorted by the count of
#' the last layer in descending order.
#'
#' @param raster_list A list of `SpatRaster` objects, or a single one.
#' @return A data frame of frequencies, or a message string if time
#'   attributes are missing.
#' @importFrom terra compareGeom freq levels time
#' @importFrom dplyr left_join select arrange desc rename
#' @export
calc_lc_freq <- function(raster_list) {
  if (class(raster_list)[1] == "SpatRaster") {
    raster_list <- list(raster_list)
  } else if (!is.list(raster_list)) {
    stop("Input must be a list of raster layers or a single raster layer")
  }
  
  if (length(raster_list) > 1) {
    for (i in 2:length(raster_list)) {
      if (!terra::compareGeom(raster_list[[1]], raster_list[[i]])) {
        stop("All rasters must have the same extent and projection system")
      }
    }
  }
  
  freq_tables <- list()
  for (i in 1:length(raster_list)) {
    if (is.null(terra::levels(raster_list[[i]]))) {
      warning(paste0("Raster ", i, " has no attributes"))
    }
    freq <- terra::freq(raster_list[[i]])
    names(freq)[names(freq) == "count"] <- paste0(names(raster_list[[i]]), "_count")
    freq_tables[[i]] <- freq
  }
  
  freq_df <- freq_tables[[1]]
  if (length(freq_tables) > 1) {
    for (i in 2:length(freq_tables)) {
      freq_df <- dplyr::left_join(freq_df, freq_tables[[i]], by = c("layer", "value"))
    }
  }
  if ("layer" %in% names(freq_df)) {
    freq_df <- dplyr::select(freq_df, -layer)
  }
  
  freq_df <- dplyr::arrange(freq_df, dplyr::desc(freq_df[[ncol(freq_df)]]))
  freq_df <- dplyr::rename(freq_df, `Land-use/cover types` = value)
  
  all_times_present <- all(sapply(raster_list, function(x) !is.null(time(x))))
  if (all_times_present) {
    for (i in seq_along(raster_list)) {
      time_i <- as.character(time(raster_list[[i]]))
      if (!is.na(time_i) && nzchar(time_i)) {
        names(freq_df)[i + 1] <- time_i
      }
    }
    return(freq_df)
  } else {
    return("Not all SpatRaster objects in the list have a time attribute")
  }
}

#' Add a Legend to a Categorical Raster
#'
#' Attaches a lookup table as the category legend of a `SpatRaster`.
#'
#' @param raster_file A `SpatRaster`.
#' @param lookup_table Data frame whose first column holds numeric class IDs
#'   and second column the descriptions.
#' @param year Optional 4-digit year to set as the raster's time attribute.
#' @return The modified `SpatRaster`.
#' @importFrom terra levels freq time names
#' @importFrom stats setNames
#' @export
add_legend_to_categorical_raster <- function(raster_file, lookup_table, year = NULL) {
  if (!inherits(raster_file, "SpatRaster")) {
    stop("raster_file should be a SpatRaster object")
  }
  if (!is.data.frame(lookup_table)) {
    stop("lookup_table should be a data frame")
  }
  
  first_column <- lookup_table[[1]]
  if (!is.numeric(first_column) && any(is.na(as.numeric(first_column)))) {
    stop("The first column of lookup_table should be numeric or convertible to numeric")
  }
  
  if (!is.null(year) && (!is.numeric(year) || nchar(as.character(year)) != 4)) {
    stop("year should be a numeric value consisting of 4 digits")
  }
  
  if (isTRUE(terra::is.factor(raster_file)[[1]])) {
    cur_levels <- tryCatch(terra::levels(raster_file)[[1]], error = function(e) NULL)
    if (!is.null(cur_levels) && is.data.frame(cur_levels) && nrow(cur_levels) > 0) {
      if (!is.null(year)) {
        terra::time(raster_file, tstep = "years") <- year
      }
      return(raster_file)
    }
  }
  
  raw_vals <- tryCatch({
    unique(as.numeric(values(raster_file, na.rm = TRUE)))
  }, error = function(e) {
    as.numeric(terra::freq(raster_file)[["value"]])
  })
  
  lookup_table <- lookup_table[as.numeric(lookup_table[[1]]) %in% raw_vals, , drop = FALSE]
  lookup_table <- data.frame(lookup_table)
  
  if (nrow(lookup_table) == 0) {
    warning("No matching categories found between raster values and lookup_table.")
    return(raster_file)
  }
  
  if (!is.numeric(lookup_table[[1]])) {
    lookup_table[[1]] <- as.numeric(lookup_table[[1]])
  }
  
  name_rast <- names(raster_file)
  levels(raster_file) <- lookup_table
  raster_file <- setNames(raster_file, name_rast)
  
  if (!is.null(year)) {
    terra::time(raster_file, tstep = "years") <- year
  }
  
  raster_file
}

#' Combine Land Cover Frequencies Across Years and Planning Units
#'
#' Reads all `landscapeYYYY.tif` files in `lc_dir` and returns either a
#' landscape-wide frequency table or a per-planning-unit table.
#'
#' @param lc_dir Directory containing `landscapeYYYY.tif` files.
#' @param df_lc Land cover lookup table.
#' @param PU `"YES"` to compute per-planning-unit frequencies, otherwise
#'   `"NO"`.
#' @param zone `SpatRaster` of planning unit IDs (required when `PU = "YES"`).
#' @param split `"YES"` to return a list split by planning unit.
#' @return A tibble (or list of tibbles when `split = "YES"`).
#' @importFrom terra rast
#' @importFrom dplyr arrange mutate across select everything
#' @importFrom tidyr pivot_longer pivot_wider
#' @importFrom tibble as_tibble
#' @importFrom stringr str_extract
#' @importFrom sf st_crs
#' @export
multiple_lc_freq_combined <- function(lc_dir, df_lc, PU = "NO", zone = NULL,
                                      split = "NO", initial_raster = NULL, initial_year = NULL) {
  class_ids <- suppressWarnings(as.numeric(as.character(df_lc[[1]])))
  class_labels <- as.character(df_lc[[2]])
  if (any(!is.finite(class_ids)) || any(class_ids != trunc(class_ids)) ||
      anyDuplicated(class_ids) || anyNA(class_labels) || any(!nzchar(trimws(class_labels)))) {
    stop("Land-cover lookup must contain unique integer IDs and non-empty class names.")
  }

  list_luc <- lc_dir %>%
    list.files(full.names = TRUE, pattern = "^landscape\\d{4}\\.tif$")
  
  list_luc <- list_luc[order(as.numeric(stringr::str_extract(basename(list_luc), "\\d{4}")))]
  
  if (length(list_luc) == 0) {
    stop("No landscape*.tif files found in ", lc_dir)
  }
  
  ref_raster <- terra::rast(list_luc[1])
  rst_list   <- list()
  years      <- character(0)
  init_yr_str <- NULL
  
  if (!is.null(initial_raster)) {
    r_init <- if (inherits(initial_raster, "SpatRaster")) {
      initial_raster
    } else if (inherits(initial_raster, "RasterLayer")) {
      terra::rast(initial_raster)
    } else if (is.character(initial_raster) && file.exists(initial_raster)) {
      terra::rast(initial_raster)
    } else {
      NULL
    }
    
    if (!is.null(r_init)) {
      geom_matches <- tryCatch({
        terra::compareGeom(r_init, ref_raster, stopOnError = FALSE)
      }, error = function(e) FALSE)
      
      if (!isTRUE(geom_matches)) {
        r_init <- terra::resample(r_init, ref_raster, method = "near")
      }
      
      levels(r_init) <- NULL
      init_yr_str <- if (!is.null(initial_year) && !is.na(initial_year) && nzchar(as.character(initial_year))) {
        as.character(initial_year)
      } else {
        detected_yr <- tryCatch({
          src <- if (inherits(r_init, "SpatRaster")) terra::sources(r_init) else ""
          if (is.character(initial_raster)) src <- initial_raster
          y <- stringr::str_extract(basename(src), "\\d{4}")
          if (!is.na(y)) y else NULL
        }, error = function(e) NULL)
        if (!is.null(detected_yr)) detected_yr else "Initial"
      }
      names(r_init) <- paste0("landscape_", init_yr_str)
      rst_list[[1]] <- r_init
      years <- c(years, init_yr_str)
    }
  }
  
  for (i in seq_along(list_luc)) {
    r <- list_luc[i] %>%
      rast()
    
    geom_matches <- tryCatch({
      terra::compareGeom(r, ref_raster, stopOnError = FALSE)
    }, error = function(e) FALSE)
    
    if (!isTRUE(geom_matches)) {
      r <- terra::resample(r, ref_raster, method = "near")
    }
    
    levels(r) <- NULL
    yr_i <- stringr::str_extract(basename(list_luc[i]), "\\d{4}")
    names(r) <- paste0("landscape_", yr_i)
    rst_list[[length(rst_list) + 1]] <- r
    years <- c(years, yr_i)
  }
  
  # Compute chronological column order: initial year first, followed by projected years
  proj_year_cols <- if (!is.null(init_yr_str)) years[years != init_yr_str] else years
  proj_year_cols <- proj_year_cols[order(as.numeric(proj_year_cols))]
  year_cols_ordered <- if (!is.null(init_yr_str)) c(init_yr_str, proj_year_cols) else proj_year_cols
  
  class_counts <- lapply(rst_list, terra::freq)
  observed_ids <- sort(unique(unlist(lapply(class_counts, function(counts) counts$value))))
  missing_ids <- setdiff(observed_ids, class_ids)
  if (length(missing_ids)) {
    stop("Land-cover IDs missing from lookup: ", paste(missing_ids, collapse = ", "))
  }
  hectares_per_cell <- calc_res_conv_factor_to_ha(rst_list[[1]])

  if (toupper(PU) == "YES") {
    if (is.null(zone)) stop("Zone parameter must be provided when PU = YES")
    
    zone_r <- if (inherits(zone, "SpatRaster")) {
      zone
    } else if (inherits(zone, "RasterLayer")) {
      terra::rast(zone)
    } else if (is.character(zone) && file.exists(zone)) {
      terra::rast(zone)
    } else {
      zone
    }
    
    zone_matches <- tryCatch({
      terra::compareGeom(zone_r, ref_raster, stopOnError = FALSE)
    }, error = function(e) FALSE)
    
    if (!isTRUE(zone_matches)) {
      has_levels <- isTRUE(terra::is.factor(zone_r)[[1]])
      z_levels <- if (has_levels) tryCatch(terra::levels(zone_r)[[1]], error = function(e) NULL) else NULL
      zone_r <- terra::resample(zone_r, ref_raster, method = "near")
      if (!is.null(z_levels) && is.data.frame(z_levels) && nrow(z_levels) > 0) {
        levels(zone_r) <- z_levels
      }
    }
    zone <- zone_r
    
    year_data_list <- list()
    for (i in seq_along(rst_list)) {
      year       <- years[i]
      raster_obj <- rst_list[[i]]
      
      freq_table <- terra::crosstab(c(raster_obj, zone))
      freq_df    <- as.data.frame(freq_table)
      colnames(freq_df) <- c("ID", "PU", "value")
      freq_df$ID <- as.numeric(as.character(freq_df$ID))
      freq_df$year <- year
      
      year_data_list[[as.character(year)]] <- freq_df
    }
    
    combined_data <- do.call(rbind, year_data_list)
    
    final_data <- tidyr::pivot_wider(combined_data,
                                     names_from   = year,
                                     values_from  = value,
                                     values_fill  = 0) %>%
      dplyr::mutate(Landcover = class_labels[match(ID, class_ids)]) %>%
      dplyr::arrange(PU, ID) %>%
      dplyr::select(PU, ID, Landcover, dplyr::all_of(year_cols_ordered)) %>%
      dplyr::mutate(dplyr::across(dplyr::all_of(year_cols_ordered), ~ .x * hectares_per_cell))

    if (toupper(split) == "YES") {
      pu_list <- final_data %>%
        dplyr::group_split(PU) %>%
        purrr::map(~ dplyr::select(., -PU))
      pu_names <- unique(final_data$PU)
      if (length(pu_list) > 0) {
        names(pu_list) <- paste0("PU_", pu_names)
      }
      return(pu_list)
    }
    return(final_data)
  }
  
  freq_tbl <- tibble::tibble(
    ID = observed_ids,
    Landcover = class_labels[match(observed_ids, class_ids)]
  )
  for (year in year_cols_ordered) {
    counts <- class_counts[[match(year, years)]]
    area <- numeric(length(observed_ids))
    positions <- match(counts$value, observed_ids)
    area[positions] <- counts$count * hectares_per_cell
    freq_tbl[[year]] <- area
  }
  freq_tbl
}

# --------------------------------------------------------- string helpers ---

#' Abbreviate Column Values
#'
#' Shortens character column values by replacing spaces with underscores,
#' trimming after the first slash, and (optionally) dropping vowels after
#' the first letter of each word.
#'
#' @param df Data frame.
#' @param col_names Columns to abbreviate; defaults to the first character
#'   column.
#' @param remove_vowels Logical. Drop vowels after the first character.
#' @return The data frame with abbreviated columns.
#' @importFrom textclean replace_non_ascii
#' @export
abbreviate_by_column <- function(df, col_names = NULL, remove_vowels = FALSE) {
  if (!is.data.frame(df)) stop("df must be a data frame")
  if (ncol(df) < 1)       stop("df must have at least one column")
  
  if (is.null(col_names)) {
    col_names <- names(df)[which(sapply(df, is.character))[1]]
  }
  if (!all(col_names %in% names(df))) {
    stop("Some column names provided are not columns in df")
  }
  
  abbreviate_string <- function(input_string, drop_vowels = remove_vowels) {
    string <- textclean::replace_non_ascii(input_string)
    string <- strsplit(string, " / ")[[1]][1]
    
    if (isTRUE(drop_vowels)) {
      string <- gsub(" ", "_", string)
      words  <- strsplit(string, "_")[[1]]
      words  <- sapply(words, function(word) {
        ifelse(grepl("^[aeiouAEIOU]", word),
               paste0(substr(word, 1, 1),
                      gsub("[aeiouAEIOU]", "", substr(word, 2, nchar(word)))),
               gsub("[aeiouAEIOU]", "", word))
      })
      string <- paste(words, collapse = "_")
    }
    string
  }
  
  for (col_name in col_names) {
    df[[col_name]] <- unlist(lapply(df[[col_name]], abbreviate_string))
  }
  df
}

# -------------------------------------------------------- transition matrix ---

#' Convert Macro TPM Files to Long CSV
#'
#' Reads `.xlsm` transition probability matrices, converts land cover names
#' to IDs, and writes each as a long-format CSV under
#' `output_dir/scenario_tpm/`.
#'
#' @param input_folder_path Folder with `.xlsm` files.
#' @param lc_lookup Lookup table with columns `ID` and `LC`.
#' @param output_dir Directory where `scenario_tpm/` is created.
#' @return Invisibly, a character vector of written file paths.
#' @importFrom readxl read_excel
#' @importFrom dplyr mutate rename filter
#' @importFrom tidyr pivot_longer
#' @export
matrix_to_tpm <- function(input_folder_path, lc_lookup, output_dir) {
  tpm_dir <- file.path(output_dir, "scenario_tpm")
  dir.create(tpm_dir, recursive = TRUE, showWarnings = FALSE)
  
  if (file.exists(input_folder_path) && !dir.exists(input_folder_path)) {
    xlsm_files <- input_folder_path
  } else {
    xlsm_files <- list.files(path = input_folder_path, pattern = "\\.xlsm$",
                             full.names = TRUE, ignore.case = TRUE)
  }
  xlsm_files <- xlsm_files[!grepl("^~\\$", basename(xlsm_files))]
  
  if (length(xlsm_files) == 0) {
    message("No .xlsm files found in: ", input_folder_path)
    return(invisible(NULL))
  }
  
  if (is.character(lc_lookup)) {
    lc_lookup <- read_table_flexible(lc_lookup)
  }
  if (!is.null(lc_lookup) && ncol(lc_lookup) >= 2) {
    colnames(lc_lookup)[1:2] <- c("ID", "LC")
    lc_lookup$ID <- suppressWarnings(as.numeric(as.character(lc_lookup$ID)))
    lc_lookup$LC <- as.character(lc_lookup$LC)
  }
  
  clean_text <- function(x) tolower(trimws(gsub("\\s+", " ", as.character(x))))
  lc_lookup_clean <- lc_lookup %>% dplyr::mutate(LC_clean = clean_text(LC))
  
  convert_to_id <- function(data, lc_lookup_clean) {
    row_raw <- data[[1]]
    col_raw <- colnames(data)[-1]
    
    if (all(!is.na(suppressWarnings(as.numeric(row_raw))))) {
      row_ids <- as.numeric(row_raw)
    } else {
      row_clean <- clean_text(row_raw)
      row_ids   <- lc_lookup_clean$ID[match(row_clean, lc_lookup_clean$LC_clean)]
      na_idx    <- which(is.na(row_ids))
      if (length(na_idx) > 0) {
        fallback_ids <- suppressWarnings(as.numeric(gsub(".*?([0-9]+).*", "\\1", row_clean[na_idx])))
        row_ids[na_idx] <- ifelse(!is.na(fallback_ids), fallback_ids, row_ids[na_idx])
      }
    }
    
    if (all(!is.na(suppressWarnings(as.numeric(col_raw))))) {
      col_ids <- as.numeric(col_raw)
    } else {
      col_clean <- clean_text(col_raw)
      col_ids   <- lc_lookup_clean$ID[match(col_clean, lc_lookup_clean$LC_clean)]
      na_idx    <- which(is.na(col_ids))
      if (length(na_idx) > 0) {
        fallback_ids <- suppressWarnings(as.numeric(gsub(".*?([0-9]+).*", "\\1", col_clean[na_idx])))
        col_ids[na_idx] <- ifelse(!is.na(fallback_ids), fallback_ids, col_ids[na_idx])
      }
    }
    
    list(row_ids = row_ids, col_ids = col_ids)
  }
  
  processed_files <- character(0)
  
  for (xlsm_path in xlsm_files) {
    message("\nProcessing: ", basename(xlsm_path))
    
    all_sheets <- readxl::excel_sheets(xlsm_path)
    is_consolidated <- any(grepl("^dashboard$", all_sheets, ignore.case = TRUE)) ||
                       sum(grepl("^PU_", all_sheets, ignore.case = TRUE)) > 1
    
    if (is_consolidated) {
      pu_sheets <- all_sheets[
        !grepl("^dashboard$", all_sheets, ignore.case = TRUE) &
        !grepl("^_", all_sheets) &
        !grepl("_original$", all_sheets, ignore.case = TRUE) &
        !grepl("_backup$", all_sheets, ignore.case = TRUE) &
        !grepl("_baseline$", all_sheets, ignore.case = TRUE)
      ]
      
      message("Found consolidated workbook with ", length(pu_sheets), " Planning Unit sheets.")
      
      for (sh_idx in seq_along(pu_sheets)) {
        sh_name <- pu_sheets[sh_idx]
        tryCatch({
          pu_id_match <- regmatches(sh_name, regexec("^PU_?([0-9]+)", sh_name, ignore.case = TRUE))[[1]]
          if (length(pu_id_match) >= 2) {
            pu_id <- as.numeric(pu_id_match[2])
          } else {
            num_match <- regmatches(sh_name, regexec("([0-9]+)", sh_name))[[1]]
            if (length(num_match) >= 2) {
              pu_id <- as.numeric(num_match[2])
            } else {
              pu_id <- sh_idx
            }
          }
          
          raw_data <- readxl::read_excel(xlsm_path, sheet = sh_name, col_names = FALSE) %>% as.data.frame()
          if (nrow(raw_data) == 0) next
          
          # Prefer exact corner header ("Dari / Ke", "From \ To", "From", "Dari") before substring fallback
          header_row_idx <- which(apply(raw_data, 1, function(r) any(grepl("^From\\s*[\\\\/]|^Dari\\s*/\\s*Ke|^From$|^Dari$", trimws(as.character(r)), ignore.case = TRUE))))
          if (length(header_row_idx) == 0) {
            header_row_idx <- which(apply(raw_data, 1, function(r) any(grepl("From|Dari", r, ignore.case = TRUE))))
          }
          if (length(header_row_idx) == 0) header_row_idx <- 1 else header_row_idx <- header_row_idx[1]
          
          header_row_vals <- as.character(raw_data[header_row_idx, ])
          start_col_idx <- which(grepl("^From\\s*[\\\\/]|^Dari\\s*/\\s*Ke|^From$|^Dari$", trimws(header_row_vals), ignore.case = TRUE))
          if (length(start_col_idx) == 0) {
            start_col_idx <- which(grepl("From|Dari", header_row_vals, ignore.case = TRUE))
          }
          if (length(start_col_idx) == 0) start_col_idx <- 1 else start_col_idx <- start_col_idx[1]
          
          gt_col_idx <- which(grepl("grand total|total baris", header_row_vals, ignore.case = TRUE))
          if (length(gt_col_idx) == 0) {
            non_empty <- which(!is.na(header_row_vals) & header_row_vals != "")
            end_col_idx <- if (length(non_empty) > 0) max(non_empty) else ncol(raw_data)
          } else {
            end_col_idx <- gt_col_idx[1] - 1
          }
          
          if (is.na(end_col_idx) || end_col_idx < (start_col_idx + 1) || start_col_idx >= ncol(raw_data)) {
            stop("Could not locate matrix column bounds (start_col=", start_col_idx, ", end_col=", end_col_idx, ").")
          }
          
          mat_col_indices <- (start_col_idx + 1):min(end_col_idx, ncol(raw_data))
          col_names_vec <- as.character(raw_data[header_row_idx, mat_col_indices])
          
          row_scan <- (header_row_idx + 1):nrow(raw_data)
          valid_rows <- integer(0)
          for (ri in row_scan) {
            val <- raw_data[ri, start_col_idx]
            if (!is.na(val) && as.character(val) != "" && !grepl("grand total|total baris", as.character(val), ignore.case = TRUE)) {
              valid_rows <- c(valid_rows, ri)
            } else {
              break
            }
          }
          
          if (length(valid_rows) == 0) next
          
          row_names_vec <- as.character(raw_data[valid_rows, start_col_idx])
          matrix_vals <- raw_data[valid_rows, mat_col_indices, drop = FALSE]
          
          data <- as.data.frame(matrix_vals)
          colnames(data) <- col_names_vec
          data <- cbind(From = row_names_vec, data)
          
          ids <- convert_to_id(data, lc_lookup_clean)
          if (all(is.na(ids$row_ids)) || all(is.na(ids$col_ids))) {
            stop(
              "None of the matrix classes matched the Land Cover Lookup Table. ",
              "Verify that the Land Cover lookup table (not the Planning Unit table) is selected."
            )
          }
          
          # Drop unmatched columns/rows (e.g. NoData omitted from lookup) before pivot_longer
          # so NA column names never trigger tidyselect 'undefined columns selected'.
          valid_cols <- which(!is.na(ids$col_ids))
          if (length(valid_cols) < length(ids$col_ids)) {
            dropped_cols <- col_names_vec[is.na(ids$col_ids)]
            message("  Note (", sh_name, "): ignoring unmatched class column(s): ", paste(dropped_cols, collapse = ", "))
          }
          data[[1]] <- ids$row_ids
          data <- data[, c(1, valid_cols + 1), drop = FALSE]
          colnames(data)[-1] <- ids$col_ids[valid_cols]
          data <- data[!is.na(data[[1]]), , drop = FALSE]
          if (nrow(data) == 0 || ncol(data) < 2) next
          
          parse_num <- function(x) suppressWarnings(as.numeric(trimws(gsub(",", ".", as.character(x)))))
          
          long_data <- data %>%
            tidyr::pivot_longer(
              cols             = -1,
              names_to         = "To*",
              values_to        = "Rate",
              values_transform = list(Rate = parse_num)
            ) %>%
            dplyr::rename("From*" = 1) %>%
            dplyr::mutate(
              `From*` = as.numeric(`From*`),
              `To*`   = as.numeric(`To*`)
            ) %>%
            dplyr::filter(
              `From*` != `To*`,
              !is.na(Rate),
              Rate != 0,
              !is.na(`From*`),
              !is.na(`To*`)
            )
          
          out_file <- file.path(tpm_dir, sprintf("single_step%06d.csv", pu_id))
          write.csv(long_data, out_file, row.names = FALSE, quote = FALSE)
          processed_files <- c(processed_files, out_file)
          message("  Extracted: ", sh_name, " -> ", basename(out_file))
        }, error = function(e) {
          message("Error processing sheet ", sh_name, " in ", basename(xlsm_path), ": ", e$message)
        })
      }
    } else {
      # Legacy individual .xlsm file processing
      tryCatch({
        data <- readxl::read_excel(xlsm_path, sheet = 1, col_names = TRUE) %>% as.data.frame()
        if (nrow(data) == 0) {
          message("Empty dataset in file: ", basename(xlsm_path))
          next
        }
        
        ids <- convert_to_id(data, lc_lookup_clean)
        data[[1]] <- ids$row_ids
        colnames(data)[-1] <- ids$col_ids
        data <- data[, -ncol(data), drop = FALSE]
        
        long_data <- data %>%
          tidyr::pivot_longer(
            cols             = -1,
            names_to         = "To*",
            values_to        = "Rate",
            values_transform = list(Rate = function(x) suppressWarnings(as.numeric(trimws(gsub(",", ".", as.character(x))))))
          ) %>%
          dplyr::rename("From*" = 1) %>%
          dplyr::mutate(
            `From*` = as.numeric(`From*`),
            `To*`   = as.numeric(`To*`)
          ) %>%
          dplyr::filter(
            `From*` != `To*`,
            !is.na(Rate),
            Rate != 0,
            !is.na(`From*`),
            !is.na(`To*`)
          )
        
        clean_name <- gsub("_macros", "", basename(xlsm_path))
        out_file   <- file.path(tpm_dir, sub("\\.xlsm$", ".csv", clean_name))
        write.csv(long_data, out_file, row.names = FALSE, quote = FALSE)
        processed_files <- c(processed_files, out_file)
      }, error = function(e) {
        message("Error processing ", basename(xlsm_path), ": ", e$message)
      })
    }
  }
  
  invisible(processed_files)
}

# ------------------------------------------------------------- landscape io ---

#' Rename Landscape Rasters to Year Labels
#'
#' Renames `landscapeNN.tif` files to `landscapeYYYY.tif` using
#' `initial_year + file_number * period_value`, updates the layer name, and
#' removes stray `.tif` / `.xml` files that don't match the expected pattern.
#'
#' @param folder_path Directory containing the raster files.
#' @param initial_year Base year.
#' @param period_value Number of years per simulation step.
#' @return Invisibly `NULL`; called for its side effects.
#' @importFrom terra rast writeRaster
#' @importFrom stringr str_extract
#' @export
rename_landscape <- function(folder_path, initial_year, period_value) {
  all_tif_files <- list.files(folder_path, pattern = "\\.tif$", full.names = TRUE)
  
  if (length(all_tif_files) == 0) {
    stop("No .tif files found in the specified directory.")
  }
  
  landscape_files <- all_tif_files[grepl("^landscape\\d{2}\\.tif$", basename(all_tif_files))]
  
  xml_files <- list.files(folder_path, pattern = "\\.xml$", full.names = TRUE)
  if (length(xml_files) > 0) {
    cat("Removing .xml files:\n")
    for (file in xml_files) {
      file.remove(file)
      cat(sprintf("  Removed: %s\n", basename(file)))
    }
    cat(sprintf("Removed %d .xml file(s).\n\n", length(xml_files)))
  } else {
    cat("No .xml files found to remove.\n\n")
  }
  
  non_landscape_files <- all_tif_files[!grepl("^landscape\\d{2}\\.tif$", basename(all_tif_files))]
  if (length(non_landscape_files) > 0) {
    cat("Removing files that don't match landscape pattern:\n")
    for (file in non_landscape_files) {
      file.remove(file)
      cat(sprintf("  Removed: %s\n", basename(file)))
    }
    cat(sprintf("Removed %d non-matching file(s).\n\n", length(non_landscape_files)))
  }
  
  if (length(landscape_files) == 0) {
    stop("No landscape raster files found matching the pattern 'landscapeXX.tif'.")
  }
  
  file_numbers    <- as.numeric(stringr::str_extract(basename(landscape_files), "\\d+"))
  sorted_indices  <- order(file_numbers)
  landscape_files <- landscape_files[sorted_indices]
  file_numbers    <- file_numbers[sorted_indices]
  
  for (i in seq_along(landscape_files)) {
    file_path   <- landscape_files[i]
    file_number <- file_numbers[i]
    
    target_year   <- initial_year + (file_number * period_value)
    new_filename  <- paste0("landscape", target_year, ".tif")
    new_file_path <- file.path(folder_path, new_filename)
    
    raster_obj <- terra::rast(file_path)
    names(raster_obj) <- target_year
    terra::writeRaster(raster_obj, filename = new_file_path, overwrite = TRUE)
    file.remove(file_path)
    
    cat(sprintf("Renamed: %s -> %s (layer name: %s)\n",
                basename(file_path), new_filename, names(raster_obj)))
  }
  
  cat(sprintf("\nSuccessfully renamed %d raster files.\n", length(landscape_files)))
}

# ------------------------------------------------------------ DT rendering ---

#' Render an Enhanced DataTable
#'
#' Wraps `DT::datatable` with sensible defaults: export buttons, responsive
#' layout, formatted numerics, and auto-dismissing copy notifications.
#'
#' @param data Data frame or matrix.
#' @param caption Optional table caption.
#' @param digits Decimal places for percentage columns.
#' @param area_digits Decimal places for non-percentage numeric columns.
#' @param notification_timeout Milliseconds before the copy notification
#'   auto-dismisses.
#' @return An `htmltools::tagList` containing CSS and the DataTable.
#' @importFrom DT datatable
#' @importFrom htmltools tags HTML tagList
#' @export
render_dt_table <- function(data, caption = NULL, digits = 2, area_digits = 0,
                            notification_timeout = 1000) {
  css_fix <- htmltools::tags$style(htmltools::HTML(sprintf("
    div.dt-button-info {
      position: fixed;
      top: 50%%;
      left: 50%%;
      transform: translate(-50%%, -50%%);
      z-index: 10000;
      background: white;
      padding: 20px;
      border: 2px solid #999;
      border-radius: 5px;
      box-shadow: 0 0 10px rgba(0,0,0,0.3);
      animation: fadeOut %dms ease-in %dms forwards;
    }

    @keyframes fadeOut {
      from { opacity: 1; }
      to { opacity: 0; visibility: hidden; }
    }
  ", notification_timeout, notification_timeout)))
  
  formatted_data <- data
  numeric_cols <- which(sapply(data, function(x) {
    is.numeric(x) || (inherits(x, "units") && is.numeric(as.numeric(x)))
  }))
  
  if (length(numeric_cols) > 0) {
    for (col in numeric_cols) {
      col_data <- data[[col]]
      col_name <- names(data)[col]
      is_percentage_col <- grepl("^%|Percent|Percentage|% T1|% T2", col_name,
                                 ignore.case = TRUE)
      
      if (inherits(col_data, "units")) {
        numeric_values <- as.numeric(col_data)
        units_attr     <- attributes(col_data)
        is_integer_col <- all(numeric_values == floor(numeric_values), na.rm = TRUE)
        
        formatted_values <- if (is_integer_col) {
          format(numeric_values, big.mark = ",", scientific = FALSE, trim = TRUE)
        } else {
          format(round(numeric_values, area_digits), big.mark = ",",
                 scientific = FALSE, nsmall = area_digits, trim = TRUE)
        }
        
        formatted_data[[col]] <- if (!is.null(units_attr$units)) {
          paste(formatted_values, units_attr$units)
        } else {
          formatted_values
        }
      } else {
        is_integer_col <- all(col_data == floor(col_data), na.rm = TRUE)
        if (is_percentage_col) {
          formatted_data[[col]] <- format(round(col_data, digits),
                                          nsmall = digits, trim = TRUE)
        } else if (is_integer_col) {
          formatted_data[[col]] <- format(col_data, big.mark = ",",
                                          scientific = FALSE, trim = TRUE)
        } else {
          formatted_data[[col]] <- format(round(col_data, area_digits),
                                          big.mark = ",", scientific = FALSE,
                                          nsmall = area_digits, trim = TRUE)
        }
      }
    }
  }
  
  dt <- DT::datatable(
    formatted_data,
    extensions = c("Buttons", "Responsive"),
    options = list(
      paging        = TRUE,
      searching     = TRUE,
      fixedColumns  = TRUE,
      autoWidth     = TRUE,
      ordering      = TRUE,
      dom           = "Blfrtip",
      buttons = list(
        list(extend = "copy",  className = "btn btn-light btn-sm",
             text = "Copy",  title = caption),
        list(extend = "csv",   className = "btn btn-light btn-sm",
             title = caption),
        list(extend = "excel", className = "btn btn-light btn-sm",
             title = caption)
      )
    ),
    class    = "display stripe hover",
    caption  = caption,
    rownames = FALSE
  )
  
  htmltools::tagList(css_fix, dt)
}

# ---------------------------------------------------- mapview categorical ---

#' Interactive Categorical Raster Map with mapview
#'
#' Builds an interactive mapview / leaflet map for a categorical raster,
#' using custom hex colors from `cat_table$color_palette` when available,
#' with Esri World Topo Map as the default basemap.
#'
#' @param cat_raster A categorical `SpatRaster`.
#' @param cat_table Data frame whose first column holds IDs and second column
#'   the category names. Optional `color_palette` column with hex codes.
#' @param layer_title Legend / layer title.
#' @return A `mapview` object with an added legend.
#' @importFrom terra values classify as.factor levels<- activeCat coltab ncell
#' @importFrom mapview mapview
#' @importFrom leaflet colorFactor addLegend
#' @importFrom dplyr %>%
#' @export
EOX_ATTRIBUTION <- "EOxCloudless - https://cloudless.eox.at by EOX IT Services GmbH (Contains modified Copernicus Sentinel data 2025)"
EOX_TILE_URL <- "https://tiles.maps.eox.at/wmts/1.0.0/s2cloudless-2025_3857/default/g/{z}/{y}/{x}.jpg"

BASEMAP_PROVIDERS <- list(
  eox = list(
    id = "eox",
    name = "Satelit",
    sublabel = "Sentinel-2 Cloudless 2025",
    url = EOX_TILE_URL,
    attribution = EOX_ATTRIBUTION,
    maxZoom = 18
  )
)

plot_categorical_raster_mapview <- function(cat_raster, cat_table,
                                            layer_title = "Layer") {
  names(cat_table)[1] <- "ID"
  names(cat_table)[2] <- "Category"
  cat_table$ID <- as.numeric(cat_table$ID)
  
  unique_values    <- unique(values(cat_raster, na.rm = TRUE))
  cat_tbl_filtered <- cat_table[cat_table$ID %in% unique_values, ]
  
  reclass_from   <- cat_tbl_filtered$ID
  reclass_to     <- seq_along(cat_tbl_filtered$ID)
  reclass_matrix <- cbind(reclass_from, reclass_to)
  
  cat_reclass <- classify(cat_raster, reclass_matrix, others = NA)
  cat_factor  <- as.factor(cat_reclass)
  
  levels_df <- data.frame(
    ID       = reclass_to,
    Category = factor(cat_tbl_filtered$Category,
                      levels = cat_tbl_filtered$Category)
  )
  
  levels(cat_factor) <- levels_df
  activeCat(cat_factor) <- "Category"
  
  predefined_colors <- c(
    "#E6194B", "#3CB44B", "#FFE119", "#4363D8", "#F58231", "#911EB4", "#46F0F0", "#F032E6",
    "#BCF60C", "#FABEBE", "#008080", "#E6BEFF", "#9A6324", "#FFFAC8", "#800000", "#AAFFC3",
    "#808000", "#FFD8B1", "#000075", "#A9A9A9", "#231F20", "#1170AA", "#A2C8EC", "#FFBC79",
    "#C85200", "#FF9DA7", "#D55E00", "#59A14F", "#EDC948", "#B07AA1", "#9C755F", "#BAB0AC",
    "#1B9E77", "#D95F02", "#7570B3", "#E7298A", "#66A61E", "#E6AB02", "#A6761D", "#666666",
    "#A6CEE3", "#1F78B4", "#B2DF8A", "#33A02C", "#FB9A99", "#E31A1C", "#FDBF6F", "#FF7F00",
    "#CAB2D6", "#6A3D9A", "#FFFF99", "#B15928", "#8DD3C7", "#FFFFB3", "#BEBADA", "#FB8072",
    "#80B1D3", "#FDB462", "#B3DE69", "#FCCDE5", "#D9D9D9", "#BC80BD", "#CCEBC5", "#FFED6F",
    "#2F4F4F", "#556B2F", "#A0522D", "#191970", "#006400", "#8B0000", "#4B0082", "#008B8B",
    "#00008B", "#FF4500", "#FF8C00", "#FFD700", "#00FF00", "#00FA9A", "#00FFFF", "#00BFFF",
    "#0000FF", "#FF00FF", "#1E90FF", "#DDA0DD", "#FF1493", "#98FB98", "#708090", "#D2B48C",
    "#00FF7F", "#4682B4", "#D2691E", "#9932CC", "#87CEEB", "#FF69B4", "#CD5C5C", "#E9967A",
    "#8A2BE2", "#2E8B57", "#228B22", "#DC143C"
  )
  
  if ("color_palette" %in% names(cat_tbl_filtered)) {
    map_colors <- cat_tbl_filtered$color_palette
  } else {
    if (nrow(cat_tbl_filtered) > length(predefined_colors)) {
      map_colors <- grDevices::colorRampPalette(predefined_colors)(nrow(cat_tbl_filtered))
    } else {
      map_colors <- predefined_colors[1:nrow(cat_tbl_filtered)]
    }
  }
  
  color_table <- data.frame(value = reclass_to, color = map_colors)
  coltab(cat_factor) <- color_table
  
  # Calculate initial bounds in EPSG:4326 for reset button & fitBounds
  initial_bb <- tryCatch({
    poly_sf <- sf::st_as_sfc(sf::st_bbox(cat_raster))
    poly_4326 <- sf::st_transform(poly_sf, 4326)
    sf::st_bbox(poly_4326)
  }, error = function(e) NULL)
  
  # Initialize base map with EOX Satellite tiles FIRST so raster renders ON TOP
  m_base <- leaflet::leaflet() %>%
    leaflet::addTiles(
      urlTemplate = BASEMAP_PROVIDERS$eox$url,
      attribution = BASEMAP_PROVIDERS$eox$attribution,
      group       = BASEMAP_PROVIDERS$eox$name,
      options     = leaflet::tileOptions(maxZoom = BASEMAP_PROVIDERS$eox$maxZoom)
    )
  
  map_result <- mapview::mapview(
    cat_factor,
    map        = m_base,
    zcol       = "Category",
    maxpixels  = ncell(cat_factor),
    layer.name = layer_title,
    na.color   = "transparent",
    legend     = FALSE
  )
  
  pal <- leaflet::colorFactor(palette = color_table$color, domain = levels_df$Category)
  leaflet_map <- map_result@map
  
  if (!is.null(initial_bb)) {
    leaflet_map <- leaflet_map %>%
      leaflet::fitBounds(
        lng1 = unname(initial_bb$xmin),
        lat1 = unname(initial_bb$ymin),
        lng2 = unname(initial_bb$xmax),
        lat2 = unname(initial_bb$ymax)
      )
  }
  
  leaflet_map <- leaflet_map %>%
    leaflet::addLayersControl(
      baseGroups = BASEMAP_PROVIDERS$eox$name,
      overlayGroups = layer_title,
      options = leaflet::layersControlOptions(collapsed = FALSE)
    ) %>%
    leaflet::addLegend(
      position = "topright",
      pal      = pal,
      values   = levels_df$Category,
      title    = layer_title
    )
  
  # Add return to initial zoom level extent button
  if (!is.null(initial_bb)) {
    leaflet_map <- leaflet_map %>%
      leaflet::addEasyButton(
        leaflet::easyButton(
          icon = "fa-globe",
          title = "Kembalikan ke Batas / Zoom Awal (Reset Zoom)",
          onClick = leaflet::JS(sprintf(
            "function(btn, map){ map.fitBounds([[%f, %f], [%f, %f]]); }",
            initial_bb$ymin, initial_bb$xmin, initial_bb$ymax, initial_bb$xmax
          ))
        )
      )
  }
  
  map_result@map <- leaflet_map
  map_result
}

# ------------------------------------------------- allocate transitions ---

#' Build a Template for Per-Transition Allocation Overrides
#'
#' Produces a data frame (optionally written to CSV) with one row per
#' `from -> to` transition, columns ready to be filled with `percent`,
#' `exp_*`, and `gen_*` values.
#'
#' @param lusim_lc Data frame of land cover IDs and names.
#' @param path Optional CSV path to write the template to.
#' @return The template data frame.
#' @export
make_alloc_trans_template <- function(lusim_lc, path = NULL) {
  classes <- data.frame(
    id   = lusim_lc[[1]],
    name = as.character(lusim_lc[[2]]),
    stringsAsFactors = FALSE
  )
  
  skel <- expand.grid(from_id = classes$id, to_id = classes$id,
                      stringsAsFactors = FALSE)
  skel <- skel[skel$from_id != skel$to_id, , drop = FALSE]
  rownames(skel) <- NULL
  
  tmpl <- skel
  tmpl$from_name <- classes$name[match(tmpl$from_id, classes$id)]
  tmpl$to_name   <- classes$name[match(tmpl$to_id,   classes$id)]
  tmpl$percent  <- NA_real_
  tmpl$exp_mean <- NA_real_; tmpl$exp_var <- NA_real_; tmpl$exp_iso <- NA_real_
  tmpl$gen_mean <- NA_real_; tmpl$gen_var <- NA_real_; tmpl$gen_iso <- NA_real_
  
  tmpl <- tmpl[, c("from_id", "from_name", "to_id", "to_name",
                   "percent",
                   "exp_mean", "exp_var", "exp_iso",
                   "gen_mean", "gen_var", "gen_iso")]
  
  if (!is.null(path)) {
    utils::write.csv(tmpl, path, row.names = FALSE, na = "")
    message("Template ditulis di: ", normalizePath(path))
  }
  tmpl
}

#' Build AllocateTransitions Parameter Strings
#'
#' Prepares the three Dinamica EGO `AllocateTransitions` input-port strings
#' (`percentOfTransitionsByExpansion`, `patchExpansionParameters`,
#' `patchGenerationParameters`).
#'
#' Supports two modes:
#' \enumerate{
#'   \item Uniform mode: pass the same value for every transition via
#'     individual arguments.
#'   \item Override mode: supply `override_df` to specify values for selected
#'     transitions (non-`NA` cells override uniform values).
#' }
#'
#' Value priority (highest to lowest): `override_df` cells > individual
#' arguments > `defaults`.
#'
#' @param lusim_lc Data frame of land cover IDs (column 1) and names (column 2).
#' @param percent,exp_mean,exp_var,exp_iso,gen_mean,gen_var,gen_iso Uniform
#'   parameter values; `NULL`/`NA` falls back to `defaults`.
#' @param override_df Optional per-transition override data frame with columns
#'   `from_id`, `to_id`, `percent`, `exp_mean`, `exp_var`, `exp_iso`,
#'   `gen_mean`, `gen_var`, `gen_iso`.
#' @param defaults Named list of fallback values.
#' @param validate Logical. Validate the resolved parameter table.
#' @return A named list of three character strings (one per input port).
#' @seealso [make_alloc_trans_template()]
#' @export
build_allocate_transitions <- function(
    lusim_lc,
    percent  = NULL, exp_mean = NULL, exp_var = NULL, exp_iso = NULL,
    gen_mean = NULL, gen_var = NULL, gen_iso = NULL,
    override_df = NULL,
    defaults = list(
      percent  = 0.5,
      exp_mean = 2, exp_var = 1, exp_iso = 1,
      gen_mean = 1, gen_var = 1, gen_iso = 1
    ),
    validate = TRUE
) {
  .fmt_num <- function(x)
    ifelse(x == as.integer(x), as.character(as.integer(x)), as.character(x))
  
  .build_port_string <- function(from_id, to_id, values_list) {
    n     <- length(from_id)
    lines <- character(n)
    for (i in seq_len(n)) {
      vals  <- paste(values_list[[i]], collapse = " ")
      comma <- if (i < n) "," else ""
      lines[i] <- sprintf("%d->%d %s%s&#x0A;", from_id[i], to_id[i], vals, comma)
    }
    paste0("[&#x0A;    ", paste(lines, collapse = "    "), "]")
  }
  
  .validate_params <- function(df) {
    errs <- character(0)
    chk <- function(cond, msg) if (any(cond, na.rm = TRUE)) errs <<- c(errs, msg)
    chk(df$percent  < 0 | df$percent  > 1, "percent must be in [0,1]")
    chk(df$exp_mean <= 0,                  "exp_mean must be > 0")
    chk(df$gen_mean <= 0,                  "gen_mean must be > 0")
    chk(df$exp_var  < 0,                   "exp_var must be >= 0")
    chk(df$gen_var  < 0,                   "gen_var must be >= 0")
    chk(df$exp_iso  < 0 | df$exp_iso > 2,  "exp_iso must be in [0,2]")
    chk(df$gen_iso  < 0 | df$gen_iso > 2,  "gen_iso must be in [0,2]")
    if (length(errs) > 0) stop(paste(errs, collapse = "\n"), call. = FALSE)
    invisible(TRUE)
  }
  
  .pick <- function(x, d) if (is.null(x) || (length(x) == 1 && is.na(x))) d else x
  
  uniform <- list(
    percent  = .pick(percent,  defaults$percent),
    exp_mean = .pick(exp_mean, defaults$exp_mean),
    exp_var  = .pick(exp_var,  defaults$exp_var),
    exp_iso  = .pick(exp_iso,  defaults$exp_iso),
    gen_mean = .pick(gen_mean, defaults$gen_mean),
    gen_var  = .pick(gen_var,  defaults$gen_var),
    gen_iso  = .pick(gen_iso,  defaults$gen_iso)
  )
  
  classes <- data.frame(
    id   = lusim_lc[[1]],
    name = as.character(lusim_lc[[2]]),
    stringsAsFactors = FALSE
  )
  
  skel <- expand.grid(from_id = classes$id, to_id = classes$id,
                      stringsAsFactors = FALSE)
  skel <- skel[skel$from_id != skel$to_id, , drop = FALSE]
  rownames(skel) <- NULL
  
  df <- skel
  for (nm in names(uniform)) df[[nm]] <- uniform[[nm]]
  
  if (!is.null(override_df)) {
    if (is.character(override_df)) {
      override_df <- read_table_flexible(override_df)
    }
    if (!is.data.frame(override_df))
      stop("`override_df` must be a data.frame or valid file path.", call. = FALSE)
    
    required <- c("from_id", "to_id",
                  "percent", "exp_mean", "exp_var", "exp_iso",
                  "gen_mean", "gen_var", "gen_iso")
    miss <- setdiff(required, names(override_df))
    if (length(miss) > 0)
      stop("`override_df` is missing columns: ",
           paste(miss, collapse = ", "), call. = FALSE)
    
    key_df <- sprintf("%d->%d", df$from_id,          df$to_id)
    key_ov <- sprintf("%d->%d", override_df$from_id, override_df$to_id)
    
    if (anyDuplicated(key_ov))
      stop("`override_df` contains duplicate transitions", call. = FALSE)
    
    unknown <- setdiff(key_ov, key_df)
    if (length(unknown) > 0)
      warning("`override_df` contains unknown transitions: ",
              paste(unknown, collapse = ", "), call. = FALSE)
    
    cols <- c("percent", "exp_mean", "exp_var", "exp_iso",
              "gen_mean", "gen_var", "gen_iso")
    idx  <- match(key_df, key_ov)
    for (col in cols) {
      v <- override_df[[col]][idx]
      if (is.null(v)) next
      ok <- !is.na(v)
      df[[col]][ok] <- v[ok]
    }
  }
  
  if (isTRUE(validate)) .validate_params(df)
  
  list(
    percentOfTransitionsByExpansion = .build_port_string(
      df$from_id, df$to_id, lapply(df$percent, .fmt_num)
    ),
    patchExpansionParameters = .build_port_string(
      df$from_id, df$to_id,
      lapply(seq_len(nrow(df)), function(i)
        c(.fmt_num(df$exp_mean[i]), .fmt_num(df$exp_var[i]), .fmt_num(df$exp_iso[i])))
    ),
    patchGenerationParameters = .build_port_string(
      df$from_id, df$to_id,
      lapply(seq_len(nrow(df)), function(i)
        c(.fmt_num(df$gen_mean[i]), .fmt_num(df$gen_var[i]), .fmt_num(df$gen_iso[i])))
    )
  )
}

# ---------------------------------------------------------- shiny helpers ---

#' Help Texts for the Allocation UI
#'
#' Named list of tooltips (title + HTML body) used by the allocation
#' parameter UI. Each entry is keyed by the corresponding input ID.
#'
#' @format A named list of lists.
alloc_help_texts <- list(
  map1_file = list(
    title = "Initial Land Cover/Use Map",
    body = "<p>GeoTIFF (.tif) file containing the land cover/land use
            classification for the initial year (T1).</p> <p>Pixel values must correspond to the IDs defined in the
            Land Use/Cover Lookup Table.</p>"
  ),
  init_year = list(
    title = "Initial Year",
    body = "<p>Base year (T1) corresponding to the
            Initial Land Cover/Use Map.</p>"
  ),
  mapz_file = list(
    title = "Planning Unit Map",
    body = "<p>GeoTIFF (.tif) file delineating the planning units
            (e.g., provinces, watersheds, or spatial planning units) used to
            partition the simulation into independent regions.</p> <p>Each pixel value corresponds to a planning unit ID.
            The simulation runs the allocation step region by region,
            so planning units should cover the entire study extent.</p>"
  ),
  lc_file = list(
    title = "Land Use/Cover Lookup Table",
    body = "<p>CSV/XLSX table file with two columns:</p> <ol> <li>Numeric land cover ID (integer)</li> <li>Class name (text)</li> </ol>"
  ),
  rc_file = list(
    title = "Raster Cube Map",
    body = "<p>A pair of files produced by the SCIENDO Train module:</p> <ul> <li><code>sciendo_factors.tif</code> - raster stack of static variables
          (e.g., slope, elevation, distance to roads, and population density)
          used as predictors in the Weights of Evidence calculation.</li> <li><code>sciendo_factors.tif.aux.xml</code> - companion header describing
          the variable stack, the planning unit classes, and the
          simulation period value.</li> </ul> <p>Both files must be uploaded together. The app reads the XML
          file to extract the planning unit classes and the period value.</p>"
  ),
  repetition = list(
    title = "Simulation Periods",
    body = "<p>Number of simulation iterations to run.</p> <p>Each iteration produces its own projected landscape
            (<code>landscape2010.tif</code>, <code>landscape2015.tif</code>, ...).</p>"
  ),
  tm_path = list(
    title = "Transition Probability Matrix Folder",
    body = "<p>Folder from SCIENDO Train (Business As Usual) or SCIENDO Scenario Builder
            (Scenario) output containing the transition probability matrices:</p> <ul> <li>CSV table files containing the single-step transition matrix
            (<code>single_step000000.csv</code>), or</li> <li>XLSM table files containing macro-enabled Excel scenario
            matrices.</li> </ul>"
  ),
  dcf_path = list(
    title = "Weights of Evidence Folder",
    body = "<p>Folder containing the DCF files from the SCIENDO Train output
            (<code>woe000000.dcf</code> and its companion files) that store
            the Weights of Evidence coefficients.</p>"
  ),
  wd = list(
    title = "Output Directory",
    body = "<p>Folder where all simulation outputs will be written</p>"
  ),
  dinamica_path = list(
    title = "DINAMICA EGO Path (Optional)",
    body = "<p>Installation folder of DINAMICA EGO
            (e.g., <code>C:/Program Files/Dinamica EGO 6</code>).</p> <p>If left empty, the app will automatically detect the installation
            under <code>Program Files</code> and use the latest version found.
            Provide it manually only if automatic detection fails or if you
            need to use a specific version.</p>"
  ),
  memory_allocation = list(
    title = "Memory Allocation Policy",
    body = "<p>Controls how DINAMICA EGO manages RAM and disk space when
            running the simulation.</p> <ul> <li>Balanced (default): input maps are kept in memory, while results
            are written to disk if RAM is limited.</li> <li>Prefer Memory: keep both inputs and results in RAM when possible.</li> <li>Prefer Disk: stream everything through disk.</li> <li>Memory Only: abort if there is insufficient RAM.</li> <li>Aggressive: inputs are kept on disk, while results are kept in RAM
            when possible.</li> </ul>"
  ),
  temp_folder = list(
    title = "Temporary Folder (Optional)",
    body = "<p>Selects where DINAMICA EGO stores temporary files during execution.</p><ul><li><b>Default:</b> Uses DINAMICA EGO's built-in temporary folder setting.</li><li><b>Output Folder:</b> Creates a temporary <code>TEMP_SCIENDO</code> subfolder inside your Output Folder.</li><li><b>Local Drive (e.g., D:/TEMP_SCIENDO):</b> Creates a temporary folder on the selected local drive.</li></ul><p>Temporary files created by SCIENDO are automatically removed once finished.</p>"
  ),
  custom = list(
    title = "Parameterize Allocate Transitions",
    body = "<p>Enable this option to customize how DINAMICA EGO allocates transitions.</p> <p>Controls the balance between patch expansion
            (growing existing patches) and patch generation
            (seeding brand-new patches), including their size and shape.</p>"
  ),
  percent = list(
    title = "Percent of Transitions by Expansion",
    body = "<p>Share of each transition handled by the Expander
            (growing existing patches) and the Patcher
            (creating new patches).</p> <ul> <li><code>0</code> = all transitions create new patches</li> <li><code>1</code> = all transitions expand existing patches</li> </ul> <p>Value range: <code>0</code> - <code>1</code>.</p>"
  ),
  exp_mean = list(
    title = "Expansion Mean Patch Size",
    body = "<p>Average size (hectares) of an expanded patch.</p> <p>Must be > 0.</p>"
  ),
  exp_var = list(
    title = "Expansion Patch Size Variance",
    body = "<p>Variance (hectares) of expanded patch sizes.</p> <p>Must be ≥ 0.</p>"
  ),
  exp_iso = list(
    title = "Expansion Patch Isometry",
    body = "<p>Shape of expanded patches.</p> <ul> <li><code>0</code> = linear / elongated</li> <li><code>1</code> = neutral</li> <li><code>2</code> = circular / compact</li> </ul> <p>Value range: <code>0</code> - <code>2</code>.</p>"
  ),
  gen_mean = list(
    title = "Generation Mean Patch Size",
    body = "<p>Average size (hectares) of a newly generated patch.</p> <p>Must be > 0.</p>"
  ),
  gen_var = list(
    title = "Generation Patch Size Variance",
    body = "<p>Variance (hectares) of newly generated patch sizes.</p> <p>Must be ≥ 0.</p>"
  ),
  gen_iso = list(
    title = "Generation Patch Isometry",
    body = "<p>Shape of newly generated patches.</p> <ul> <li><code>0</code> = linear</li> <li><code>1</code> = neutral</li> <li><code>2</code> = circular / compact</li> </ul> <p>Value range: <code>0</code> - <code>2</code>.</p>"
  ),
  override = list(
    title = "Per-Transition Allocation (Optional)",
    body = "<p>Upload an Excel/CSV template to customize allocation
            transition parameters for individual transitions.</p>"
  )
)

#' Clickable Help Icon for the Allocation UI
#'
#' @param id Help topic ID (matches a name in [alloc_help_texts]).
#' @return A `shiny.tag` containing an `actionLink` with a help icon.
alloc_help_icon <- function(id) {
  tags$span(
    class = "alloc-help-icon",
    actionLink(
      inputId = paste0("alloc_help_", id),
      label   = NULL,
      icon    = icon("circle-question")
    )
  )
}

#' Label With a Right-Aligned Help Icon
#'
#' @param text Label text.
#' @param help_id Help topic ID.
#' @return A `shiny.tag` combining the label and a help icon.
label_with_help <- function(text, help_id) {
  tags$div(
    class = "alloc-label",
    tags$span(text),
    alloc_help_icon(help_id)
  )
}

#' Directory-Picker Button With an Inline Help Icon
#'
#' @param id Shiny input ID.
#' @param label Button label.
#' @param title Button title tooltip.
#' @param help_id Help topic ID.
#' @return A `shiny.tag` containing a directory-picker button and help icon.
dir_button_with_help <- function(id, label, title, help_id, label_key = NULL) {
  btn <- shinyDirButton(id, label, title)
  if (!is.null(label_key)) {
    btn[[2]]$children <- list(tags$span(class = "i18n", `data-key` = label_key, label))
  }
  tags$div(
    class = "dir-btn-wrapper",
    btn,
    tags$div(
      class = "dir-help-overlay",
      alloc_help_icon(help_id)
    )
  )
}

#' Extract Calendar Year from Uploaded File Name
#'
#' Auto-detects 4-digit or 2-digit years from a filename string.
#' 4-digit years (1900-2099) take precedence.
#' 2-digit years: 00-70 -> 2000-2070, 71-99 -> 1971-1999.
#'
#' @param filename Character string.
#' @return Integer year or NA_integer_.
#' @export
extract_year_from_filename <- function(filename) {
  if (is.null(filename) || length(filename) == 0 || is.na(filename)) {
    return(NA_integer_)
  }
  name_no_ext <- sub("\\.[^.]+$", "", basename(filename))
  
  # 1. 4-digit year (1900-2099)
  m4 <- gregexpr("(?<![0-9])(?:19|20)[0-9]{2}(?![0-9])", name_no_ext, perl = TRUE)
  matches4 <- regmatches(name_no_ext, m4)[[1]]
  if (length(matches4) > 0) {
    return(as.integer(tail(matches4, 1)))
  }
  
  # Remove resolutions like 250m, 30m and versions like v1, v2
  cleaned <- gsub("(?i)[0-9]+m(?![a-z])", "", name_no_ext, perl = TRUE)
  cleaned <- gsub("(?i)v[0-9]+", "", cleaned, perl = TRUE)
  
  # 2. 2-digit year (00-70 -> 2000-2070, 71-99 -> 1971-1999)
  m2 <- gregexpr("(?<![0-9])[0-9]{2}(?![0-9])", cleaned, perl = TRUE)
  matches2 <- regmatches(cleaned, m2)[[1]]
  if (length(matches2) > 0) {
    val <- as.integer(tail(matches2, 1))
    if (!is.na(val)) {
      if (val >= 0 && val <= 70) {
        return(2000L + val)
      } else if (val >= 71 && val <= 99) {
        return(1900L + val)
      }
    }
  }
  return(NA_integer_)
}


#' Plot Multi-temporal Categorical Rasters with Interactive Time Stepper / Slider
#'
#' Renders a single Leaflet canvas with hardware-accelerated raster overlays
#' toggled via an interactive time stepper/slider pill (at bottom-left),
#' supporting instant transitions, responsive zoom/pan, legend scrolling, and hover popup.
#'
#' @param raster_list A named list of SpatRaster or RasterLayer objects. Names should be year labels (e.g. list("2019" = r1, "2024" = r2)).
#' @param cat_table A data.frame with at least 2 columns: ID and Category (and optional color_palette).
#' @param height Character. Height of the map canvas (default "600px").
#' @param container_width Character. Width of the map container (default "80%").
#' @param legend_title Character. Title for the legend (default "Kategori Tutupan Lahan").
#' @param basemap_url Character. URL template for Leaflet basemap.
#' @return An htmltools tagList / browsable widget that renders in R Markdown or Shiny.
#' @export
plot_multitemporal_raster_leaflet <- function(
    raster_list,
    cat_table,
    height = "700px",
    container_width = "100%",
    legend_title = "Kategori Tutupan Lahan",
    basemap_url = BASEMAP_PROVIDERS$eox$url,
    basemap_attr = BASEMAP_PROVIDERS$eox$attribution,
    basemap_name = BASEMAP_PROVIDERS$eox$name
) {
  requireNamespace("terra", quietly = TRUE)
  requireNamespace("raster", quietly = TRUE)
  requireNamespace("leaflet", quietly = TRUE)
  requireNamespace("htmlwidgets", quietly = TRUE)
  requireNamespace("htmltools", quietly = TRUE)
  requireNamespace("jsonlite", quietly = TRUE)
  requireNamespace("png", quietly = TRUE)
  requireNamespace("xfun", quietly = TRUE)

  names(cat_table)[1] <- "ID"
  names(cat_table)[2] <- "Category"
  cat_table$ID <- as.numeric(cat_table$ID)

  years <- names(raster_list)
  if (is.null(years) || length(years) == 0) {
    years <- as.character(seq_along(raster_list))
    names(raster_list) <- years
  }

  # Ensure all inputs are SpatRaster and reprojected to EPSG:4326 if needed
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
        r <- terra::aggregate(r, fact = fact, fun = "modal")
      }
      r_list_4326[[yr]] <- terra::project(r, "EPSG:4326", method = "near")
    } else {
      r_list_4326[[yr]] <- r
    }
  }

  # Unique categories across all years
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
    "#006400", "#228B22", "#008000", "#66CDAA", "#2E8B57", "#3CB371", "#8B4513", "#D2691E",
    "#6B8E23", "#B8860B", "#7CFC00", "#32CD32", "#808000", "#4682B4", "#FF4500", "#FFA500",
    "#1E90FF", "#A0522D", "#FFFFFF", "#73C8D2", "#0046FF", "#E6194B", "#3CB44B", "#FFE119",
    "#4363D8", "#F58231", "#911EB4", "#46F0F0", "#F032E6", "#BCF60C", "#FABEBE", "#008080"
  )

  map_colors <- if ("color_palette" %in% names(cat_tbl_filtered)) {
    cat_tbl_filtered$color_palette
  } else {
    if (nrow(cat_tbl_filtered) <= length(predefined_colors)) {
      predefined_colors[seq_len(nrow(cat_tbl_filtered))]
    } else {
      grDevices::colorRampPalette(predefined_colors)(nrow(cat_tbl_filtered))
    }
  }

  pal_raster <- leaflet::colorFactor(palette = map_colors, domain = reclass_to, na.color = "#00000000", alpha = TRUE)
  pal_legend <- leaflet::colorFactor(palette = map_colors, domain = levels_df$Category)

  # Convert each raster to:
  # 1. Visual PNG Data URI (palette colors for Leaflet display)
  # 2. ID PNG Data URI (exact integer class index in R/G channels for 100% accurate hover lookup)
  raster_uris <- list()
  id_uris     <- list()
  for (yr in years) {
    r_rec <- terra::classify(r_list_4326[[yr]], reclass_matrix, others = NA)
    r_layer <- raster::raster(r_rec)
    vals <- raster::values(r_layer)
    nc <- ncol(r_layer)
    nr <- nrow(r_layer)

    # 1. Visual tile
    cols <- pal_raster(vals)
    tileData <- as.raw(grDevices::col2rgb(cols, alpha = TRUE))
    dim(tileData) <- c(4, nc, nr)
    pngData <- png::writePNG(tileData)
    raster_uris[[yr]] <- xfun::base64_uri(pngData, "image/png")

    # 2. ID data tile (R = index % 256, G = index / 256, B = 0, A = 255 or 0)
    is_valid <- !is.na(vals) & (vals > 0)
    id_mat <- matrix(as.raw(0), nrow = 4, ncol = length(vals))
    if (any(is_valid)) {
      v_sub <- vals[is_valid]
      id_mat[1, is_valid] <- as.raw(v_sub %% 256)
      id_mat[2, is_valid] <- as.raw((v_sub %/% 256) %% 256)
      id_mat[4, is_valid] <- as.raw(255)
    }
    dim(id_mat) <- c(4, nc, nr)
    idPngData <- png::writePNG(id_mat)
    id_uris[[yr]] <- xfun::base64_uri(idPngData, "image/png")
  }
  json_uris    <- jsonlite::toJSON(raster_uris, auto_unbox = TRUE)
  json_id_uris <- jsonlite::toJSON(id_uris, auto_unbox = TRUE)

  # Bounding box in EPSG:4326
  bb <- terra::ext(r_list_4326[[1]])
  xmin_val <- unname(as.numeric(bb$xmin))
  ymin_val <- unname(as.numeric(bb$ymin))
  xmax_val <- unname(as.numeric(bb$xmax))
  ymax_val <- unname(as.numeric(bb$ymax))
  r_width  <- ncol(r_list_4326[[1]])
  r_height <- nrow(r_list_4326[[1]])

  lookup_list <- lapply(seq_len(nrow(cat_tbl_filtered)), function(i) {
    hex <- map_colors[i]
    list(
      reclass_id = i,
      id = cat_tbl_filtered$ID[i],
      name = cat_tbl_filtered$Category[i],
      color = hex
    )
  })
  json_lookup <- jsonlite::toJSON(lookup_list, auto_unbox = TRUE)
  json_years  <- jsonlite::toJSON(years, auto_unbox = TRUE)

  uid <- paste0("sciendo_map_", paste0(sample(c(letters, 0:9), 8), collapse = ""))

  m <- leaflet::leaflet(
    elementId = uid,
    width = "100%",
    height = height,
    options = leaflet::leafletOptions(zoomSnap = 0.25)
  ) %>%
    leaflet::addTiles(
      urlTemplate = basemap_url,
      attribution = basemap_attr,
      group = basemap_name
    ) %>%
    leaflet::fitBounds(
      lng1 = xmin_val, lat1 = ymin_val,
      lng2 = xmax_val, lat2 = ymax_val
    ) %>%
    leaflet::addLegend(
      position = "topright",
      pal = pal_legend,
      values = levels_df$Category,
      title = legend_title,
      opacity = 1
    ) %>%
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
    var lookupData = ", json_lookup, ";
    var rasterUris = ", json_uris, ";
    var idUris = ", json_id_uris, ";
    var bounds = { xmin: ", xmin_val, ", ymin: ", ymin_val, ", xmax: ", xmax_val, ", ymax: ", ymax_val, " };
    var dims = { width: ", r_width, ", height: ", r_height, " };

    window['sciendoMap_' + uid] = map;
    window['sciendoYears_' + uid] = years;
    window['currentYearIndex_' + uid] = 0;
    window['isPlaying_' + uid] = false;
    window['playTimer_' + uid] = null;
    window['sciendoOverlays_' + uid] = {};
    window['lastHoverEvent_' + uid] = null;

    // Fast lookup dictionary by reclassified class index (1, 2, ..., N)
    var lookupById = {};
    lookupData.forEach(function(item) {
      lookupById[item.reclass_id] = item;
    });

    // In-memory pixel data of the exact integer ID masks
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
          className: 'sciendo-raster-overlay'
        }).addTo(map);

        window['sciendoOverlays_' + uid][yr] = overlay;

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
        var ov = window['sciendoOverlays_' + uid][yr];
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
      var isPlaying = !window['isPlaying_' + uid];
      window['isPlaying_' + uid] = isPlaying;
      var playBtn = document.getElementById('va-play-' + uid);
      if (playBtn) {
        playBtn.innerHTML = isPlaying ? '<i class=\"fa fa-pause\"></i>' : '<i class=\"fa fa-play\"></i>';
        if (isPlaying) {
          playBtn.classList.remove('btn-play');
          playBtn.classList.add('btn-pause-active');
          playBtn.title = 'Jeda Animasi (Spasi)';
        } else {
          playBtn.classList.remove('btn-pause-active');
          playBtn.classList.add('btn-play');
          playBtn.title = 'Putar Animasi (Spasi)';
        }
      }
      if (isPlaying) {
        if (window['playTimer_' + uid]) clearInterval(window['playTimer_' + uid]);
        window['playTimer_' + uid] = setInterval(function() {
          var curr = window['currentYearIndex_' + uid] || 0;
          var nextIdx = (curr + 1) % years.length;
          setYearIndex(nextIdx);
        }, 1500);
      } else {
        if (window['playTimer_' + uid]) {
          clearInterval(window['playTimer_' + uid]);
          window['playTimer_' + uid] = null;
        }
      }
    }
    window['togglePlay_' + uid] = togglePlay;

    var playBtn = document.getElementById('va-play-' + uid);
    if (playBtn) {
      playBtn.onclick = function(e) {
        if (e) { e.preventDefault(); e.stopPropagation(); }
        togglePlay();
      };
    }

    var prevBtn = document.getElementById('va-prev-' + uid);
    if (prevBtn) {
      prevBtn.onclick = function(e) {
        if (e) { e.preventDefault(); e.stopPropagation(); }
        var curr = window['currentYearIndex_' + uid] || 0;
        setYearIndex(curr - 1);
      };
    }

    var nextBtn = document.getElementById('va-next-' + uid);
    if (nextBtn) {
      nextBtn.onclick = function(e) {
        if (e) { e.preventDefault(); e.stopPropagation(); }
        var curr = window['currentYearIndex_' + uid] || 0;
        setYearIndex(curr + 1);
      };
    }

    var sliderEl = document.getElementById('va-slider-' + uid);
    if (sliderEl) {
      sliderEl.oninput = function(e) {
        if (e) e.stopPropagation();
        setYearIndex(parseInt(this.value, 10));
      };
    }

    document.addEventListener('keydown', function(e) {
      if (e.target.tagName === 'INPUT' && e.target.type !== 'range') return;
      if (e.target.tagName === 'SELECT' || e.target.tagName === 'TEXTAREA') return;
      var curr = window['currentYearIndex_' + uid] || 0;
      if (e.key === 'ArrowLeft') {
        setYearIndex(curr - 1);
      } else if (e.key === 'ArrowRight') {
        setYearIndex(curr + 1);
      } else if (e.key === ' ') {
        e.preventDefault();
        togglePlay();
      }
    });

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
      var alpha = data[idx + 3];

      // Alpha === 0 indicates NoData or outside the study area
      if (alpha === 0) {
        tooltip.style.display = 'none';
        return;
      }

      var r = data[idx];
      var g = data[idx + 1];
      var reclassIdx = r + (g * 256);

      var match = lookupById[reclassIdx];

      if (match) {
        swatch.style.backgroundColor = match.color;
        idBadge.innerText = 'ID ' + match.id;
        nameBadge.innerText = match.name;

        var pt = e.containerPoint;
        tooltip.style.left = (pt.x + 16) + 'px';
        tooltip.style.top = (pt.y - 12) + 'px';
        tooltip.style.display = 'flex';
      } else {
        tooltip.style.display = 'none';
      }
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

    function updateBreakoutRight() {
      var box = document.getElementById('sciendo-box-' + uid);
      if (!box) return;
      if (window.innerWidth >= 992) {
        var rect = box.parentElement.getBoundingClientRect();
        var availableWidth = window.innerWidth - rect.left - 40;
        box.style.width = Math.max(availableWidth, rect.width) + 'px';
        box.style.maxWidth = 'none';
      } else {
        box.style.width = '100%';
        box.style.maxWidth = '100%';
      }
      map.invalidateSize();
    }
    updateBreakoutRight();
    window.addEventListener('resize', updateBreakoutRight);

    setTimeout(function() {
      updateBreakoutRight();
      map.invalidateSize();
      setYearIndex(0);
    }, 120);
  }
  ")

  m <- htmlwidgets::onRender(m, js_controller)

  widget_ui <- htmltools::tagList(
    htmltools::tags$style(htmltools::HTML("
      body {
        overflow-x: hidden;
      }
      .sciendo-breakout-right-box {
        position: relative;
        width: 100%;
        max-width: none;
        margin: 20px 0;
      }
      .sciendo-map-wrapper {
        position: relative;
        width: 100%;
        border-radius: 10px;
        overflow: hidden;
        border: 1px solid #cbd5e1;
        margin: 0;
      }
      .sciendo-raster-overlay {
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
      id = paste0("sciendo-box-", uid),
      class = "sciendo-breakout-right-box",
      htmltools::tags$div(
        class = "sciendo-map-wrapper",
        style = paste0("width: 100%; height: ", height, ";"),
        htmltools::tags$div(
          id = paste0("lulc-hover-tooltip-", uid),
          class = "lulc-hover-tooltip",
          htmltools::tags$span(id = paste0("tooltip-swatch-", uid), class = "color-swatch"),
          htmltools::tags$span(id = paste0("tooltip-id-", uid), class = "id-badge", "ID 1"),
          htmltools::tags$span(id = paste0("tooltip-name-", uid), class = "class-name", "Nama Kelas")
        ),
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
        ),
        m
      )
    )
  )

  return(widget_ui)
}

# ------------------------------------------------ scenario comparison utils ---

#' Validate and Load 2-4 Simulation Output Folders (Pre-Flight Check)
#'
#' Checks directory existence, projected landscape GeoTIFFs, spatial geometry
#' compatibility (CRS, extent, resolution, dimensions), and overlapping years.
#' Reads `sciendo_metadata.json` when available, with best-effort fallback to
#' `luc_projection` tables or raster IDs for older folders.
#'
#' @param scenario_specs List of `list(label = ..., dir = ...)` (2 to 4 items).
#' @return A list with `status` (`"ok"`, `"warning"`, or `"error"`), `message`,
#'   `scenarios`, `common_years`, `lc_lookup`, `lc_t1_path`, `zone_path`,
#'   and `zone_lookup_table`.
#' @export
validate_and_load_scenarios <- function(scenario_specs,
                                        override_lc_t1_path = NULL,
                                        override_zone_path = NULL,
                                        override_zone_lookup = NULL,
                                        override_lc_lookup = NULL,
                                        require_t1_pu = FALSE) {
  if (is.null(scenario_specs) || length(scenario_specs) < 2L || length(scenario_specs) > 4L) {
    return(list(status = "error", message = "Please provide between 2 and 4 scenario folders."))
  }

  loaded <- list()
  warnings_vec <- character(0)
  ref_rast <- NULL
  lc_lookup <- NULL
  lc_t1_path <- NULL
  zone_path <- NULL
  zone_lookup_table <- NULL

  for (i in seq_along(scenario_specs)) {
    spec <- scenario_specs[[i]]
    d <- trimws(as.character(spec$dir %||% ""))
    lbl <- trimws(as.character(spec$label %||% ""))

    if (!nzchar(d) || !dir.exists(d)) {
      return(list(status = "error", message = sprintf("Scenario %d folder does not exist: %s", i, d)))
    }

    tifs <- list.files(d, pattern = "^landscape\\d{4}\\.tif$", full.names = TRUE)
    if (length(tifs) == 0L) {
      return(list(status = "error", message = sprintf("Scenario %d (%s) has no landscape{YYYY}.tif files.", i, basename(d))))
    }

    yrs <- as.integer(sub("^landscape(\\d{4})\\.tif$", "\\1", basename(tifs)))
    ord <- order(yrs)
    tifs <- tifs[ord]
    yrs <- yrs[ord]
    names(tifs) <- as.character(yrs)

    meta_file <- file.path(d, "sciendo_metadata.json")
    meta <- NULL
    if (file.exists(meta_file)) {
      meta <- tryCatch(jsonlite::fromJSON(meta_file), error = function(e) NULL)
    }

    if (!nzchar(lbl)) {
      lbl <- if (!is.null(meta$scenario_label) && nzchar(meta$scenario_label)) meta$scenario_label else basename(d)
    }

    r_first <- terra::rast(tifs[[1]])
    if (is.null(ref_rast)) {
      ref_rast <- r_first
    } else {
      geom_ok <- tryCatch(
        terra::compareGeom(ref_rast, r_first, stopOnError = FALSE, messages = FALSE),
        error = function(e) FALSE
      )
      if (!isTRUE(geom_ok)) {
        return(list(
          status = "error",
          message = sprintf("Spatial geometry/CRS mismatch between Scenario 1 and Scenario %d (%s).", i, lbl)
        ))
      }
    }

    if (is.null(lc_lookup) && !is.null(meta$lc_lookup_table)) {
      lc_lookup <- as.data.frame(meta$lc_lookup_table, stringsAsFactors = FALSE)
    }
    if (is.null(lc_t1_path) && !is.null(meta$lc_t1_path) && nzchar(meta$lc_t1_path) && file.exists(meta$lc_t1_path)) {
      lc_t1_path <- meta$lc_t1_path
    }
    if (is.null(zone_path) && !is.null(meta$zone_path) && nzchar(meta$zone_path) && file.exists(meta$zone_path)) {
      zone_path <- meta$zone_path
    }
    if (is.null(zone_lookup_table) && !is.null(meta$zone_lookup_table)) {
      zone_lookup_table <- as.data.frame(meta$zone_lookup_table, stringsAsFactors = FALSE)
    }

    if (is.null(meta)) {
      warnings_vec <- c(warnings_vec, sprintf("Scenario %d (%s) has no sciendo_metadata.json.", i, lbl))
    }

    loaded[[i]] <- list(
      label = lbl,
      dir   = d,
      years = yrs,
      tifs  = tifs,
      meta  = meta
    )
  }

  if (!is.null(override_lc_lookup) && is.data.frame(override_lc_lookup) && nrow(override_lc_lookup) > 0L) {
    lc_lookup <- as.data.frame(override_lc_lookup, stringsAsFactors = FALSE)
  }

  # Best-effort fallback for lc_lookup if no scenario had metadata or override
  if (is.null(lc_lookup)) {
    first_dir <- loaded[[1]]$dir
    xlsx_f <- file.path(first_dir, "luc_projection.xlsx")
    csv_f  <- file.path(first_dir, "luc_projection.csv")
    if (file.exists(xlsx_f) && requireNamespace("openxlsx2", quietly = TRUE)) {
      df_tmp <- tryCatch(openxlsx2::read_xlsx(xlsx_f), error = function(e) NULL)
      if (!is.null(df_tmp) && ncol(df_tmp) >= 2L) {
        lc_lookup <- data.frame(ID_LC = df_tmp[[1]], LC = df_tmp[[2]], stringsAsFactors = FALSE)
      }
    } else if (file.exists(csv_f)) {
      df_tmp <- tryCatch(utils::read.csv(csv_f, stringsAsFactors = FALSE), error = function(e) NULL)
      if (!is.null(df_tmp) && ncol(df_tmp) >= 2L) {
        lc_lookup <- data.frame(ID_LC = df_tmp[[1]], LC = df_tmp[[2]], stringsAsFactors = FALSE)
      }
    }
  }
  if (is.null(lc_lookup)) {
    u_ids <- sort(unique(terra::values(ref_rast, na.rm = TRUE)))
    lc_lookup <- data.frame(ID_LC = u_ids, LC = paste("Class", u_ids), stringsAsFactors = FALSE)
  }

  # Normalize lookup column names & preserve valid user colors (fill only NA/invalid)
  names(lc_lookup)[1:2] <- c("ID", "Category")
  lc_lookup$ID <- as.integer(lc_lookup$ID)
  lc_lookup$Category <- as.character(lc_lookup$Category)
  existing_cols <- if ("color_palette" %in% names(lc_lookup)) lc_lookup$color_palette else NULL
  lc_lookup$color_palette <- resolve_lulc_colors(nrow(lc_lookup), existing = existing_cols)

  # Ensure unique scenario labels to prevent collisions in overlays and pivot_wider
  raw_labels <- vapply(loaded, `[[`, character(1), "label")
  if (anyDuplicated(raw_labels)) {
    uniq_labels <- make.unique(raw_labels, sep = " #")
    for (idx_l in seq_along(loaded)) {
      loaded[[idx_l]]$label <- uniq_labels[idx_l]
    }
    warnings_vec <- c(warnings_vec, "Duplicate scenario labels detected; disambiguated automatically.")
  }

  common_years <- sort(Reduce(base::intersect, lapply(loaded, `[[`, "years")))
  if (length(common_years) == 0L) {
    return(list(status = "error", message = "No overlapping projection years found across the selected scenarios."))
  }

  all_same_years <- all(vapply(loaded, function(x) setequal(x$years, common_years), logical(1)))
  if (!all_same_years) {
    warnings_vec <- c(
      warnings_vec,
      sprintf("Projection horizons differ across scenarios; comparing on common overlapping years: %s.", paste(common_years, collapse = ", "))
    )
  }

  if (!is.null(override_lc_t1_path) && nzchar(override_lc_t1_path) && file.exists(override_lc_t1_path)) {
    lc_t1_path <- override_lc_t1_path
  }
  if (!is.null(override_zone_path) && nzchar(override_zone_path) && file.exists(override_zone_path)) {
    zone_path <- override_zone_path
  }
  if (!is.null(override_zone_lookup)) {
    zone_lookup_table <- override_zone_lookup
  }

  if (isTRUE(require_t1_pu)) {
    missing_lbls <- character(0)
    if (is.null(lc_t1_path) || !nzchar(lc_t1_path) || !file.exists(lc_t1_path)) {
      missing_lbls <- c(missing_lbls, "Initial LULC Map (T1)")
    }
    if (is.null(zone_path) || !nzchar(zone_path) || !file.exists(zone_path)) {
      missing_lbls <- c(missing_lbls, "Planning Unit Map")
    }
    if (length(missing_lbls) > 0L) {
      return(list(
        status = "error",
        message = sprintf("Missing required baseline input(s): %s. Please upload them above or ensure they are in scenario metadata.", paste(missing_lbls, collapse = " & "))
      ))
    }
  }

  if (!is.null(lc_t1_path) && nzchar(lc_t1_path) && file.exists(lc_t1_path)) {
    t1_ok <- tryCatch(
      terra::compareGeom(ref_rast, terra::rast(lc_t1_path), stopOnError = FALSE, messages = FALSE),
      error = function(e) FALSE
    )
    if (!isTRUE(t1_ok)) {
      return(list(status = "error", message = "Initial LULC Map (T1) spatial geometry/CRS does not match the scenario rasters."))
    }
  }

  if (!is.null(zone_path) && nzchar(zone_path) && file.exists(zone_path)) {
    pu_ok <- tryCatch(
      terra::compareGeom(ref_rast, terra::rast(zone_path), stopOnError = FALSE, messages = FALSE),
      error = function(e) FALSE
    )
    if (!isTRUE(pu_ok)) {
      return(list(status = "error", message = "Planning Unit Map spatial geometry/CRS does not match the scenario rasters."))
    }
  }

  status <- if (length(warnings_vec) > 0L) "warning" else "ok"
  msg <- if (status == "ok") {
    sprintf("Success: %d scenarios, %d overlapping years (%s).",
            length(loaded), length(common_years), paste(common_years, collapse = ", "))
  } else {
    paste(unique(warnings_vec), collapse = " ")
  }

  initial_year <- NULL
  for (s_item in loaded) {
    if (!is.null(s_item$meta$initial_year) && !is.na(suppressWarnings(as.integer(s_item$meta$initial_year)))) {
      initial_year <- as.integer(s_item$meta$initial_year)
      break
    }
  }
  if (is.null(initial_year) && !is.null(lc_t1_path) && nzchar(lc_t1_path)) {
    det_yr <- extract_year_from_filename(basename(lc_t1_path))
    if (!is.na(det_yr)) initial_year <- as.integer(det_yr)
  }

  list(
    status            = status,
    message           = msg,
    scenarios         = loaded,
    initial_year      = initial_year,
    common_years      = common_years,
    lc_lookup         = lc_lookup,
    lc_t1_path        = lc_t1_path,
    zone_path         = zone_path,
    zone_lookup_table = zone_lookup_table
  )
}

#' Build Landscape, Planning-Unit, and Raster Payloads for Scenario Comparison
#'
#' @param validated List returned by `validate_and_load_scenarios()`.
#' @return A list containing `landscape_df`, `pu_df`, `scen_uris`, `bounds`,
#'   `years`, `scenarios`, and `lc_lookup`.
#' @export
build_comparison_data <- function(validated) {
  common_years <- as.character(validated$common_years)
  lc_lookup <- validated$lc_lookup
  scenarios <- vapply(validated$scenarios, `[[`, character(1), "label")

  has_t1 <- !is.null(validated$lc_t1_path) && nzchar(validated$lc_t1_path) && file.exists(validated$lc_t1_path)
  init_yr_chr <- if (!is.null(validated$initial_year) && !is.na(validated$initial_year)) {
    as.character(validated$initial_year)
  } else {
    NULL
  }
  include_t1 <- has_t1 && !is.null(init_yr_chr) && !(init_yr_chr %in% common_years)
  all_years <- if (include_t1) c(init_yr_chr, common_years) else common_years

  first_r <- terra::rast(validated$scenarios[[1]]$tifs[[common_years[1]]])
  conv_ha <- calc_res_conv_factor_to_ha(first_r)

  land_rows <- list()
  pu_rows <- list()
  scen_uris <- list()
  id_uris <- list()

  zone_r <- NULL
  if (!is.null(validated$zone_path) && file.exists(validated$zone_path)) {
    zone_r <- tryCatch(terra::rast(validated$zone_path), error = function(e) NULL)
  }

  # Reclassify lookup IDs to sequential 1..K for exact R/G hover ID encoding
  lc_lookup <- lc_lookup[order(lc_lookup$ID), , drop = FALSE]
  reclass_mat <- cbind(lc_lookup$ID, seq_len(nrow(lc_lookup)))
  pal_fn <- leaflet::colorFactor(
    palette = lc_lookup$color_palette,
    domain = lc_lookup$ID,
    na.color = "#00000000",
    alpha = TRUE
  )

  bounds <- NULL
  dims <- NULL

  encode_raster_overlays <- function(r_in) {
    r_4326 <- r_in
    if (!grepl("longlat|4326", terra::crs(r_in, proj = TRUE), ignore.case = TRUE)) {
      if (terra::ncol(r_4326) > 1200 || terra::nrow(r_4326) > 1200) {
        fact <- max(2L, ceiling(max(terra::ncol(r_4326), terra::nrow(r_4326)) / 900))
        r_4326 <- terra::aggregate(r_4326, fact = fact, fun = "modal")
      }
      r_4326 <- terra::project(r_4326, "EPSG:4326", method = "near")
    }
    nc_4326 <- terra::ncol(r_4326)
    nr_4326 <- terra::nrow(r_4326)
    if (is.null(bounds)) {
      ext_v <- unname(as.vector(terra::ext(r_4326)))
      bounds <<- list(c(ext_v[3], ext_v[1]), c(ext_v[4], ext_v[2]))
      dims <<- list(width = nc_4326, height = nr_4326)
    }

    vals <- terra::values(r_4326, mat = FALSE)
    cols <- pal_fn(vals)
    rgba <- as.raw(grDevices::col2rgb(cols, alpha = TRUE))
    dim(rgba) <- c(4, nc_4326, nr_4326)
    vis_uri <- xfun::base64_uri(png::writePNG(rgba), "image/png")

    r_rec <- terra::classify(r_4326, reclass_mat, others = NA)
    rec_vals <- terra::values(r_rec, mat = FALSE)
    is_valid <- !is.na(rec_vals) & (rec_vals > 0)
    id_mat <- matrix(as.raw(0), nrow = 4, ncol = length(rec_vals))
    if (any(is_valid)) {
      v_sub <- as.integer(rec_vals[is_valid])
      id_mat[1, is_valid] <- as.raw(v_sub %% 256L)
      id_mat[2, is_valid] <- as.raw((v_sub %/% 256L) %% 256L)
      id_mat[4, is_valid] <- as.raw(255L)
    }
    dim(id_mat) <- c(4, nc_4326, nr_4326)
    id_uri <- xfun::base64_uri(png::writePNG(id_mat), "image/png")
    list(vis = vis_uri, id = id_uri)
  }

  t1_ov <- NULL
  t1_fq <- NULL
  t1_ct <- NULL
  if (include_t1) {
    r_t1 <- terra::rast(validated$lc_t1_path)
    t1_ov <- encode_raster_overlays(r_t1)
    t1_fq <- terra::freq(r_t1)
    if (!is.null(zone_r)) {
      t1_ct <- tryCatch(terra::crosstab(c(zone_r, r_t1), long = TRUE), error = function(e) NULL)
    }
  }

  for (s_obj in validated$scenarios) {
    s_name <- s_obj$label
    scen_uris[[s_name]] <- list()
    id_uris[[s_name]] <- list()

    if (include_t1) {
      scen_uris[[s_name]][[init_yr_chr]] <- t1_ov$vis
      id_uris[[s_name]][[init_yr_chr]] <- t1_ov$id
      if (!is.null(t1_fq) && nrow(t1_fq) > 0L) {
        land_rows[[length(land_rows) + 1L]] <- data.frame(
          Scenario = s_name,
          Year     = as.integer(init_yr_chr),
          ID       = as.integer(t1_fq$value),
          Area_ha  = as.numeric(t1_fq$count) * conv_ha,
          stringsAsFactors = FALSE
        )
      }
      if (!is.null(t1_ct) && nrow(t1_ct) > 0L) {
        ct <- t1_ct
        names(ct)[1:3] <- c("PU", "ID", "Count")
        ct$PU <- as.integer(ct$PU)
        ct$ID <- as.integer(ct$ID)
        ct$Area_ha <- as.numeric(ct$Count) * conv_ha
        ct$Scenario <- s_name
        ct$Year <- as.integer(init_yr_chr)
        pu_rows[[length(pu_rows) + 1L]] <- ct[, c("PU", "ID", "Area_ha", "Scenario", "Year")]
      }
    }

    for (yr in common_years) {
      r_yr <- terra::rast(s_obj$tifs[[yr]])
      fq <- terra::freq(r_yr)
      if (!is.null(fq) && nrow(fq) > 0L) {
        land_rows[[length(land_rows) + 1L]] <- data.frame(
          Scenario = s_name,
          Year     = as.integer(yr),
          ID       = as.integer(fq$value),
          Area_ha  = as.numeric(fq$count) * conv_ha,
          stringsAsFactors = FALSE
        )
      }

      if (!is.null(zone_r)) {
        ct <- tryCatch(terra::crosstab(c(zone_r, r_yr), long = TRUE), error = function(e) NULL)
        if (!is.null(ct) && nrow(ct) > 0L) {
          names(ct)[1:3] <- c("PU", "ID", "Count")
          ct$PU <- as.integer(ct$PU)
          ct$ID <- as.integer(ct$ID)
          ct$Area_ha <- as.numeric(ct$Count) * conv_ha
          ct$Scenario <- s_name
          ct$Year <- as.integer(yr)
          pu_rows[[length(pu_rows) + 1L]] <- ct[, c("PU", "ID", "Area_ha", "Scenario", "Year")]
        }
      }

      ov <- encode_raster_overlays(r_yr)
      scen_uris[[s_name]][[yr]] <- ov$vis
      id_uris[[s_name]][[yr]] <- ov$id
    }
  }

  landscape_df <- dplyr::bind_rows(land_rows) %>%
    dplyr::group_by(Scenario, Year) %>%
    dplyr::mutate(
      Total_ha = sum(Area_ha, na.rm = TRUE),
      Pct = ifelse(Total_ha > 0, (Area_ha / Total_ha) * 100, 0)
    ) %>%
    dplyr::ungroup() %>%
    dplyr::left_join(lc_lookup[, c("ID", "Category", "color_palette")], by = "ID")

  pu_df <- if (length(pu_rows) > 0L) {
    df_p <- dplyr::bind_rows(pu_rows) %>%
      dplyr::left_join(lc_lookup[, c("ID", "Category")], by = "ID")
    if (!is.null(validated$zone_lookup_table) && ncol(validated$zone_lookup_table) >= 2L) {
      zt <- validated$zone_lookup_table[, 1:2]
      names(zt) <- c("PU", "PU_Name")
      zt$PU <- as.integer(zt$PU)
      df_p <- df_p %>% dplyr::left_join(zt, by = "PU")
      df_p$PU_Name[is.na(df_p$PU_Name)] <- paste("PU", df_p$PU[is.na(df_p$PU_Name)])
    } else {
      df_p$PU_Name <- paste("PU", df_p$PU)
    }
    df_p
  } else {
    data.frame()
  }

  lookup_list <- lapply(seq_len(nrow(lc_lookup)), function(i) {
    list(
      reclass_id = i,
      id         = lc_lookup$ID[i],
      name       = lc_lookup$Category[i],
      color      = lc_lookup$color_palette[i]
    )
  })

  list(
    landscape_df = landscape_df,
    pu_df        = pu_df,
    scen_uris    = scen_uris,
    id_uris      = id_uris,
    lookup_list  = lookup_list,
    dims         = dims,
    bounds       = bounds,
    years        = all_years,
    scenarios    = scenarios,
    lc_lookup    = lc_lookup
  )
}

#' Get Localized Labels for SCIENDO Comparison Report and Shiny UI
#' @export
get_compare_report_labels <- function(lang = "id") {
  is_en <- identical(tolower(lang), "en")
  if (is_en) {
    list(
      is_en        = TRUE,
      log_summary  = "Click here for Comparison Log",
      h_summary    = "Summary",
      h_desc       = "Module brief description",
      h_input      = "Input data",
      h_init_map   = "Land-Use/Cover Map Initial",
      h_pu_map     = "Planning Unit",
      h_lookup     = "Land-Use/Cover Lookup Table",
      h_scenarios  = "Compared Scenarios",
      h_results    = "Results",
      h_maps       = "1. Synchronized Scenario Projection Maps",
      h_graphs     = "2. Land Use/Cover Area Comparison Graphs",
      h_traj       = "2.1 Per-Class Area Trajectory (ha)",
      h_comp       = "2.2 Landscape Composition Overview",
      h_land_tbl   = "3. Landscape-Level Area Comparison (ha)",
      h_pu_tbl     = "4. Planning-Unit-Level Area Comparison (ha)",
      yr_filter    = "Filter Year:",
      cls_filter   = "LULC Class:",
      yr_select    = "Year:",
      legend_title = "LULC Legend (Shared)",
      all_years    = "All Years",
      spread_col   = "Spread (ha)",
      legend_lulc  = "LULC",
      log_cap      = "Comparison Log",
      no_t1        = "Initial LULC map path not available in scenario metadata.",
      no_pu        = "Planning Unit map path not available in scenario metadata."
    )
  } else {
    list(
      is_en        = FALSE,
      log_summary  = "Klik di sini untuk Log Perbandingan",
      h_summary    = "Ringkasan",
      h_desc       = "Deskripsi singkat modul",
      h_input      = "Data yang digunakan",
      h_init_map   = "Peta Tutupan/Penggunaan Lahan Awal",
      h_pu_map     = "Peta Unit Perencanaan",
      h_lookup     = "Tabel Referensi Tutupan/Penggunaan Lahan",
      h_scenarios  = "Skenario yang Dibandingkan",
      h_results    = "Hasil",
      h_maps       = "1. Peta Proyeksi Skenario Tersinkronisasi",
      h_graphs     = "2. Grafik Perbandingan Luas Tutupan/Penggunaan Lahan",
      h_traj       = "2.1 Tren Luas per Kelas (ha)",
      h_comp       = "2.2 Gambaran Komposisi Lanskap",
      h_land_tbl   = "3. Perbandingan Luas Tingkat Lanskap (ha)",
      h_pu_tbl     = "4. Perbandingan Luas Tingkat Unit Perencanaan (ha)",
      yr_filter    = "Filter Tahun:",
      cls_filter   = "Kelas Tutupan Lahan:",
      yr_select    = "Tahun:",
      legend_title = "Legenda Tutupan Lahan",
      all_years    = "Semua Tahun",
      spread_col   = "Selisih (ha)",
      legend_lulc  = "Tutupan Lahan",
      log_cap      = "Log Perbandingan",
      no_t1        = "Path peta tutupan lahan awal tidak tersedia pada metadata skenario.",
      no_pu        = "Path peta unit perencanaan tidak tersedia pada metadata skenario."
    )
  }
}

#' Build Synchronized Multi-Panel Comparison Maps Widget
#'
#' Works in both standalone RMarkdown HTML and dynamic Shiny `renderUI`.
#' @export
build_compare_maps_widget <- function(comp_data, legend_title = "LULC Legend (Shared)") {
  years <- comp_data$years
  scenarios <- comp_data$scenarios
  lc_lookup <- comp_data$lc_lookup
  bounds <- comp_data$bounds

  payload_json <- jsonlite::toJSON(list(
    years       = years,
    scenarios   = scenarios,
    scen_uris   = comp_data$scen_uris,
    id_uris     = comp_data$id_uris,
    lookup_list = comp_data$lookup_list,
    dims        = comp_data$dims,
    bounds      = bounds
  ), auto_unbox = TRUE)

  make_panel_map <- function(idx) {
    m <- leaflet::leaflet(width = "100%", height = "320px", options = leaflet::leafletOptions(zoomControl = (idx == 1L))) %>%
      leaflet::addTiles(
        urlTemplate = EOX_TILE_URL,
        attribution = EOX_ATTRIBUTION,
        options = leaflet::tileOptions(maxZoom = 18)
      ) %>%
      leaflet::fitBounds(lng1 = bounds[[1]][2], lat1 = bounds[[1]][1], lng2 = bounds[[2]][2], lat2 = bounds[[2]][1])

    htmlwidgets::onRender(m, sprintf("
      function(el, x) {
        var map = this;
        window._sciendoMaps = window._sciendoMaps || [];
        window._sciendoMaps[%d] = map;
        window._sciendoSyncing = false;
        map.on('moveend zoomend', function() {
          if (window._sciendoSyncing) return;
          window._sciendoSyncing = true;
          var c = map.getCenter();
          var z = map.getZoom();
          window._sciendoMaps.forEach(function(other, j) {
            if (other && j !== %d) other.setView(c, z, { animate: false });
          });
          window._sciendoSyncing = false;
        });
        if (window._bindSciendoHover) window._bindSciendoHover(map, %d);
        if (window._initSciendoOverlays) window._initSciendoOverlays();
      }
    ", idx - 1L, idx - 1L, idx - 1L))
  }

  controls_ui <- htmltools::tagList(
    htmltools::tags$style(htmltools::HTML("
      .sciendo-raster-overlay {
        image-rendering: -webkit-optimize-contrast !important;
        image-rendering: crisp-edges !important;
        image-rendering: pixelated !important;
        transition: none !important;
      }
      .cmp-hover-tooltip {
        position: fixed;
        z-index: 9999;
        pointer-events: none;
        background: rgba(15, 23, 42, 0.94);
        color: #f8fafc;
        padding: 6px 10px;
        border-radius: 6px;
        font-size: 12px;
        box-shadow: 0 4px 16px rgba(0,0,0,0.3);
        display: none;
        align-items: center;
        gap: 7px;
        white-space: nowrap;
      }
      .cmp-hover-tooltip .swatch {
        width: 12px; height: 12px; border-radius: 3px;
        border: 1px solid rgba(255,255,255,0.5); display: inline-block;
      }
      .cmp-hover-tooltip .id-badge {
        background: rgba(255,255,255,0.2); padding: 1px 5px;
        border-radius: 4px; font-size: 11px; font-weight: 700;
      }
      .sciendo-compare-ctrl {
        display: inline-flex; align-items: center; gap: 12px;
        background: rgba(255, 255, 255, 0.96); backdrop-filter: blur(8px);
        color: #0f172a; padding: 7px 14px; border-radius: 35px;
        box-shadow: 0 8px 30px rgba(0, 0, 0, 0.14); border: 1px solid rgba(0, 0, 0, 0.12);
        margin-bottom: 12px;
      }
      .sciendo-compare-ctrl button {
        background: #f8fafc; border: 1px solid #cbd5e1; color: #334155;
        width: 32px; height: 32px; border-radius: 50%; display: flex;
        align-items: center; justify-content: center; transition: all 0.2s;
        cursor: pointer; font-size: 1rem; font-weight: 700; line-height: 1;
      }
      .sciendo-compare-ctrl button:hover {
        background: #2563eb; color: white; border-color: #2563eb; transform: scale(1.08);
      }
      .sciendo-compare-ctrl button.btn-play { background: #2563eb; color: white; border-color: #2563eb; font-size: 0.85rem; }
      .sciendo-compare-ctrl button.btn-pause-active {
        background: #ef4444 !important; color: white !important; border-color: #ef4444 !important;
      }
      .sciendo-compare-ctrl .year-badge {
        font-weight: 600; font-size: 1.1rem; color: #1e293b;
        letter-spacing: 0.5px; min-width: 52px; text-align: center;
      }
      .sciendo-compare-ctrl input[type='range'] { width: 160px; accent-color: #2563eb; cursor: pointer; }
    ")),
    htmltools::tags$div(
      id = "cmp-global-hover-tip",
      class = "cmp-hover-tooltip",
      htmltools::tags$span(id = "cmp-tip-swatch", class = "swatch"),
      htmltools::tags$span(id = "cmp-tip-id", class = "id-badge"),
      htmltools::tags$span(id = "cmp-tip-name")
    ),
    htmltools::tags$div(
      class = "sciendo-compare-ctrl",
      htmltools::tags$button(id = "sc-prev", type = "button", title = "Previous", htmltools::HTML("&lsaquo;")),
      htmltools::tags$span(id = "sc-year-label", class = "year-badge", years[length(years)]),
      htmltools::tags$input(id = "sc-year-slider", type = "range", min = 0, max = length(years) - 1L, value = length(years) - 1L, step = 1),
      htmltools::tags$button(id = "sc-next", type = "button", title = "Next", htmltools::HTML("&rsaquo;")),
      htmltools::tags$button(id = "sc-play", type = "button", class = "btn-play", title = "Play / Stop", htmltools::HTML("&#9654;"))
    )
  )

  grid_ui <- htmltools::tags$div(
    style = "display:grid; grid-template-columns: repeat(2, minmax(0, 1fr)); gap:10px;",
    lapply(seq_along(scenarios), function(i) {
      htmltools::tags$div(
        style = "border:1px solid #dee2e6; border-radius:6px; overflow:hidden;",
        htmltools::tags$div(style = "background:#f1f3f5; padding:6px 10px; font-weight:600; font-size:13px; border-bottom:1px solid #dee2e6;", scenarios[i]),
        make_panel_map(i)
      )
    })
  )

  legend_ui <- htmltools::tags$div(
    style = "margin-top:10px; padding:10px 12px; border:1px solid #dee2e6; border-radius:6px; background:#f8f9fa;",
    htmltools::tags$div(style = "font-weight:600; font-size:13px; margin-bottom:8px;", legend_title),
    htmltools::tags$div(
      style = "display:grid; grid-template-columns: repeat(auto-fill, minmax(190px, 1fr)); gap:6px 12px; max-height:180px; overflow-y:auto;",
      lapply(seq_len(nrow(lc_lookup)), function(k) {
        htmltools::tags$div(
          style = "display:flex; align-items:center; gap:6px; font-size:12px;",
          htmltools::tags$span(style = sprintf("display:inline-block; width:12px; height:12px; border-radius:2px; flex-shrink:0; background:%s; border:1px solid rgba(0,0,0,0.15);", lc_lookup$color_palette[k])),
          htmltools::tags$span(style = "white-space:nowrap; overflow:hidden; text-overflow:ellipsis;", title = lc_lookup$Category[k], lc_lookup$Category[k])
        )
      })
    )
  )

  sync_script <- htmltools::tags$script(htmltools::HTML(sprintf("
    (function() {
      var payload = %s;
      if (window._sciendoPlayTimer) { clearInterval(window._sciendoPlayTimer); window._sciendoPlayTimer = null; }
      window._sciendoMaps = [];
      var lulcLayers = [];
      var idPixelCache = {};
      var lookupById = {};
      (payload.lookup_list || []).forEach(function(it) { lookupById[it.reclass_id] = it; });

      function loadIdMask(sName, yr) {
        var key = sName + '||' + yr;
        if (idPixelCache[key] || !payload.id_uris || !payload.id_uris[sName] || !payload.id_uris[sName][yr]) return;
        var img = new Image();
        img.src = payload.id_uris[sName][yr];
        img.onload = function() {
          var cvs = document.createElement('canvas');
          cvs.width = img.width; cvs.height = img.height;
          var ctx = cvs.getContext('2d', { willReadFrequently: true });
          ctx.imageSmoothingEnabled = false;
          ctx.drawImage(img, 0, 0);
          idPixelCache[key] = ctx.getImageData(0, 0, img.width, img.height).data;
        };
      }

      payload.scenarios.forEach(function(sName) {
        payload.years.forEach(function(yr) { loadIdMask(sName, yr); });
      });

      window._bindSciendoHover = function(map, scenIdx) {
        var tip = document.getElementById('cmp-global-hover-tip');
        var sw  = document.getElementById('cmp-tip-swatch');
        var idb = document.getElementById('cmp-tip-id');
        var nm  = document.getElementById('cmp-tip-name');
        var sName = payload.scenarios[scenIdx];

        map.on('mousemove', function(e) {
          if (!tip || !payload.dims || !payload.bounds) return;
          var slider = document.getElementById('sc-year-slider');
          if (!slider) return;
          var yIdx = Number(slider.value);
          var yr = payload.years[yIdx];
          var data = idPixelCache[sName + '||' + yr];
          if (!data) { tip.style.display = 'none'; return; }

          var ymin = payload.bounds[0][0], xmin = payload.bounds[0][1];
          var ymax = payload.bounds[1][0], xmax = payload.bounds[1][1];
          var lat = e.latlng.lat, lng = e.latlng.lng;
          if (lng < xmin || lng > xmax || lat < ymin || lat > ymax) { tip.style.display = 'none'; return; }

          var px = Math.floor(((lng - xmin) / (xmax - xmin)) * payload.dims.width);
          var py = Math.floor(((ymax - lat) / (ymax - ymin)) * payload.dims.height);
          if (px < 0 || px >= payload.dims.width || py < 0 || py >= payload.dims.height) { tip.style.display = 'none'; return; }

          var off = (py * payload.dims.width + px) * 4;
          if (data[off + 3] === 0) { tip.style.display = 'none'; return; }

          var recId = data[off] + (data[off + 1] * 256);
          var info = lookupById[recId];
          if (!info) { tip.style.display = 'none'; return; }

          sw.style.background = info.color;
          idb.textContent = 'ID ' + info.id;
          nm.textContent = info.name;
          if (e.originalEvent) {
            tip.style.left = (e.originalEvent.clientX + 14) + 'px';
            tip.style.top  = (e.originalEvent.clientY - 14) + 'px';
          }
          tip.style.display = 'flex';
        });
        map.on('mouseout movestart zoomstart dragstart', function() {
          if (tip) tip.style.display = 'none';
        });
      };

      function updateLayers() {
        var slider = document.getElementById('sc-year-slider');
        var lbl = document.getElementById('sc-year-label');
        if (!slider || !lbl) return;
        var yIdx = Number(slider.value);
        var yr = payload.years[yIdx];
        lbl.textContent = yr;
        payload.scenarios.forEach(function(sName, i) {
          if (lulcLayers[i]) lulcLayers[i].setUrl(payload.scen_uris[sName][yr]);
        });
      }

      window.sciendoResizeCompareMaps = function() {
        if (!window._sciendoMaps) return;
        window._sciendoMaps.forEach(function(m) {
          if (m && typeof m.invalidateSize === 'function') m.invalidateSize();
        });
      };

      window._initSciendoOverlays = function() {
        try {
          if (!window._sciendoMaps || window._sciendoMaps.filter(Boolean).length < payload.scenarios.length) return;
          if (lulcLayers.length > 0) return;
          var initYr = payload.years[payload.years.length - 1];
          payload.scenarios.forEach(function(sName, i) {
            lulcLayers[i] = L.imageOverlay(payload.scen_uris[sName][initYr], payload.bounds, {
              opacity: 0.85,
              className: 'sciendo-raster-overlay'
            }).addTo(window._sciendoMaps[i]);
          });
          if (window.sciendoResizeCompareMaps) setTimeout(window.sciendoResizeCompareMaps, 50);
          var slider = document.getElementById('sc-year-slider');
          var prevBtn = document.getElementById('sc-prev');
          var nextBtn = document.getElementById('sc-next');
          var playBtn = document.getElementById('sc-play');
          if (slider) slider.addEventListener('input', updateLayers);
          if (prevBtn) prevBtn.addEventListener('click', function() {
            slider.value = Math.max(0, Number(slider.value) - 1);
            updateLayers();
          });
          if (nextBtn) nextBtn.addEventListener('click', function() {
            slider.value = Math.min(payload.years.length - 1, Number(slider.value) + 1);
            updateLayers();
          });
          if (playBtn) playBtn.addEventListener('click', function() {
            if (window._sciendoPlayTimer) {
              clearInterval(window._sciendoPlayTimer); window._sciendoPlayTimer = null;
              playBtn.classList.remove('btn-pause-active'); playBtn.innerHTML = '&#9654;';
              return;
            }
            playBtn.classList.add('btn-pause-active'); playBtn.innerHTML = '&#9632;';
            window._sciendoPlayTimer = setInterval(function() {
              slider.value = (Number(slider.value) + 1) %% payload.years.length;
              updateLayers();
            }, 1200);
          });
        } catch (e) { console.error(e); }
      };
      if (document.readyState === 'complete') window._initSciendoOverlays();
      else window.addEventListener('load', window._initSciendoOverlays);
    })();
  ", payload_json)))

  htmltools::tagList(controls_ui, grid_ui, legend_ui, sync_script)
}

#' Build Interactive Comparison Charts Widget (Trajectory + Composition + Merge Classes)
#'
#' Compatible with both Bootstrap 3 RMarkdown HTML and Bootstrap 5 Shiny `renderUI`.
#' @export
build_compare_charts_widget <- function(comp_data, lang = "id") {
  lbls <- get_compare_report_labels(lang)
  is_en <- lbls$is_en
  years <- comp_data$years
  scenarios <- comp_data$scenarios
  lc_lookup <- comp_data$lc_lookup
  land_df <- comp_data$landscape_df
  classes <- lc_lookup$Category
  yrs_int <- as.integer(years)

  traj_data <- list()
  p <- plotly::plot_ly()
  p$elementId <- "cmp-traj-plot"

  for (cls in classes) {
    traj_data[[cls]] <- list()
    sub <- land_df %>% dplyr::filter(Category == cls)
    for (s_name in scenarios) {
      s_sub <- sub %>% dplyr::filter(Scenario == s_name) %>% dplyr::arrange(Year)
      traj_data[[cls]][[s_name]] <- as.numeric(s_sub$Area_ha)
    }
  }

  for (s_name in scenarios) {
    s_sub <- land_df %>% dplyr::filter(Category == classes[1], Scenario == s_name) %>% dplyr::arrange(Year)
    p <- p %>% plotly::add_trace(
      x = as.character(s_sub$Year),
      y = s_sub$Area_ha,
      type = "scatter",
      mode = "lines+markers",
      name = s_name,
      legendgroup = s_name,
      hovertemplate = paste0("<b>", s_name, "</b><br>Year: %{x}<br>Area: %{y:,.0f} ha<extra></extra>")
    )
  }

  p <- p %>% plotly::layout(
    title = list(text = classes[1], x = 0.02),
    margin = list(t = 45, b = 60),
    xaxis = list(title = if (is_en) "Year" else "Tahun", type = "category"),
    yaxis = list(title = if (is_en) "Area (ha)" else "Luas (ha)", tickformat = ",", autorange = TRUE),
    legend = list(orientation = "h", y = -0.22)
  )

  p_ov <- plotly::plot_ly()
  p_ov$elementId <- "cmp-ov-plot"

  for (y_i in seq_along(yrs_int)) {
    yr_val <- yrs_int[y_i]
    df_yr <- land_df %>% dplyr::filter(Year == yr_val)
    for (c_i in seq_along(classes)) {
      cls <- classes[c_i]
      sub_c <- df_yr %>% dplyr::filter(Category == cls) %>%
        dplyr::mutate(Scenario = factor(Scenario, levels = rev(scenarios))) %>%
        dplyr::arrange(Scenario)
      p_ov <- p_ov %>% plotly::add_trace(
        y = sub_c$Scenario,
        x = sub_c$Area_ha,
        type = "bar",
        orientation = "h",
        name = cls,
        marker = list(color = lc_lookup$color_palette[c_i]),
        visible = (y_i == length(yrs_int)),
        hovertemplate = paste0("%{y}<br>", cls, ": %{x:,.0f} ha<extra></extra>")
      )
    }
  }

  p_ov <- p_ov %>% plotly::layout(
    barmode = "stack",
    title = list(text = as.character(yrs_int[length(yrs_int)]), x = 0.02),
    xaxis = list(title = if (is_en) "Area (ha)" else "Luas (ha)", tickformat = ",", autorange = TRUE),
    yaxis = list(title = ""),
    margin = list(l = 130, r = 20, t = 45, b = 50),
    legend = list(orientation = "v", x = 1.02, y = 1)
  )

  ov_yr_opts <- lapply(seq_along(yrs_int), function(y_i) {
    if (y_i == length(yrs_int)) {
      htmltools::tags$option(value = y_i - 1L, selected = "selected", as.character(yrs_int[y_i]))
    } else {
      htmltools::tags$option(value = y_i - 1L, as.character(yrs_int[y_i]))
    }
  })

  mrg_btn_txt <- if (is_en) "+ Merge classes" else "+ Gabungan kelas"
  mrg_name_ph <- if (is_en) "Group name (e.g. Natural Forest)" else "Nama grup (mis. Hutan Alam)"
  mrg_add_txt <- if (is_en) "Add Group" else "Tambah Grup"
  exc_lbl     <- if (is_en) "Exclude classes:" else "Kecualikan kelas:"
  exc_ph      <- if (is_en) "None" else "Tidak ada"

  cls_opts <- lapply(classes, function(cls) htmltools::tags$option(value = cls, cls))
  mrg_pop_items <- lapply(classes, function(cls) {
    htmltools::tags$label(
      class = "sc-ms-item",
      htmltools::tags$input(type = "checkbox", value = cls),
      htmltools::tags$span(cls)
    )
  })

  shared_ctrl_ui <- htmltools::tags$div(
    class = "sc-ctrl-bar",
    htmltools::tags$select(id = "cmp-traj-select", class = "form-control form-select form-select-sm input-sm sc-ctrl-select", cls_opts),
    build_sciendo_multiselect("cmp-ov-exc-ms", exc_lbl, classes, placeholder = exc_ph),
    htmltools::tags$div(
      class = "sc-mrg-wrap", id = "cmp-mrg-wrap",
      htmltools::tags$button(type = "button", id = "cmp-mrg-btn", class = "sc-mrg-btn", mrg_btn_txt),
      htmltools::tags$div(
        class = "sc-mrg-pop",
        htmltools::tags$input(
          type = "text", id = "cmp-mrg-name", class = "form-control input-sm form-control-sm",
          style = "width:100%; height:32px; font-size:13px;", placeholder = mrg_name_ph
        ),
        htmltools::tags$div(class = "sc-mrg-pop-list", mrg_pop_items),
        htmltools::tags$button(
          type = "button", id = "cmp-mrg-add", class = "btn btn-primary btn-sm",
          style = "width:100%; background:#096456; border-color:#096456; font-size:13px;", mrg_add_txt
        )
      )
    )
  )
  chips_bar <- htmltools::tags$div(id = "cmp-mrg-chips", class = "sc-mrg-chips", style = "display:none;")

  yr_ctrl_ui <- htmltools::tags$div(
    style = "margin-bottom:8px; display:inline-flex; align-items:center; gap:8px;",
    htmltools::tags$label(`for` = "cmp-ov-year-select", style = "margin:0; font-weight:600; font-size:13px;", lbls$yr_select),
    htmltools::tags$select(
      id = "cmp-ov-year-select",
      class = "form-control form-select form-select-sm input-sm",
      style = "width:140px; height:34px; font-size:13px; display:inline-block;",
      ov_yr_opts
    )
  )

  cmp_tabs_ui <- htmltools::tags$div(
    class = "tabbable",
    htmltools::tags$ul(
      class = "nav nav-tabs", role = "tablist",
      htmltools::tags$li(
        class = "nav-item active",
        htmltools::tags$a(class = "nav-link active", href = "#cmp-tab-traj", `data-toggle` = "tab", `data-bs-toggle` = "tab", `data-cmp-plot` = "cmp-traj-plot", lbls$h_traj)
      ),
      htmltools::tags$li(
        class = "nav-item",
        htmltools::tags$a(class = "nav-link", href = "#cmp-tab-comp", `data-toggle` = "tab", `data-bs-toggle` = "tab", `data-cmp-plot` = "cmp-ov-plot", lbls$h_comp)
      )
    ),
    htmltools::tags$div(
      class = "tab-content", style = "padding-top:12px;",
      htmltools::tags$div(id = "cmp-tab-traj", class = "tab-pane active", p),
      htmltools::tags$div(id = "cmp-tab-comp", class = "tab-pane", yr_ctrl_ui, p_ov)
    )
  )

  cmp_cfg_js <- paste0(
    "var trajData = ", jsonlite::toJSON(traj_data, auto_unbox = FALSE), ",\n",
    "    scenarios = ", jsonlite::toJSON(scenarios, auto_unbox = FALSE), ",\n",
    "    classes = ", jsonlite::toJSON(classes, auto_unbox = FALSE), ",\n",
    "    defaultCls = ", jsonlite::toJSON(classes[1], auto_unbox = TRUE), ",\n",
    "    mergePrefix = ", jsonlite::toJSON(if (is_en) "Merged" else "Gabungan", auto_unbox = TRUE), ",\n",
    "    nYrs = ", length(yrs_int), ";\n"
  )

  cmp_charts_js <- htmltools::tags$script(htmltools::HTML(paste0(
    "(function(){\n",
    cmp_cfg_js,
    "    var groups = [];
      var mrgColors = ['#096456', '#D97706', '#2563EB', '#9333EA', '#DC2626', '#0D9488', '#4F46E5'];

      function usedInGroups() {
        var used = {};
        groups.forEach(function(g){ g.classes.forEach(function(c){ used[c] = true; }); });
        return used;
      }

      function refreshBuilderOptions() {
        var mrgWrap = document.getElementById('cmp-mrg-wrap');
        if (!mrgWrap) return;
        var used = usedInGroups();
        mrgWrap.querySelectorAll('.sc-mrg-pop-list .sc-ms-item').forEach(function(lbl){
          var cb = lbl.querySelector('input[type=checkbox]');
          if (!cb) return;
          if (used[cb.value]) {
            cb.checked = false; cb.disabled = true; lbl.classList.add('disabled');
          } else {
            cb.disabled = false; lbl.classList.remove('disabled');
          }
        });
      }

      function syncSelectOptions(selectValue) {
        var sel = document.getElementById('cmp-traj-select');
        if (!sel) return;
        var prev = selectValue || sel.value;
        sel.querySelectorAll('option[data-group-idx]').forEach(function(o){ o.remove(); });
        groups.forEach(function(g, idx){
          var opt = document.createElement('option');
          opt.value = '__GRP__' + idx;
          opt.textContent = g.name;
          opt.setAttribute('data-group-idx', String(idx));
          sel.appendChild(opt);
        });
        if (prev && Array.prototype.some.call(sel.options, function(o){ return o.value === prev; })) {
          sel.value = prev;
        } else if (sel.options.length > 0) {
          sel.selectedIndex = 0;
        }
      }

      function renderChips() {
        var chipsBar = document.getElementById('cmp-mrg-chips');
        if (!chipsBar) return;
        chipsBar.innerHTML = '';
        if (groups.length === 0) { chipsBar.style.display = 'none'; return; }
        chipsBar.style.display = 'flex';
        groups.forEach(function(g, idx){
          var chip = document.createElement('span');
          chip.className = 'sc-mrg-chip';
          chip.style.background = g.color;
          chip.title = g.classes.join(', ');
          var txt = document.createElement('span');
          txt.textContent = g.name + ' (' + g.classes.length + ')';
          var rm = document.createElement('button');
          rm.type = 'button';
          rm.innerHTML = '&times;';
          rm.onclick = function() {
            groups.splice(idx, 1);
            refreshBuilderOptions();
            renderChips();
            syncSelectOptions();
            updateCmpAll();
          };
          chip.appendChild(txt);
          chip.appendChild(rm);
          chipsBar.appendChild(chip);
        });
      }

      function updateCmpAll() {
        var sel = document.getElementById('cmp-traj-select');
        var excWrap = document.getElementById('cmp-ov-exc-ms');
        var yrSel = document.getElementById('cmp-ov-year-select');
        var elTraj = document.getElementById('cmp-traj-plot');
        var elOv = document.getElementById('cmp-ov-plot');

        var excluded = window.__scMsGetSelected ? window.__scMsGetSelected(excWrap) : [];
        var groupedSet = {};
        groups.forEach(function(g){
          g.classes.forEach(function(c){
            if (excluded.indexOf(c) === -1) groupedSet[c] = true;
          });
        });

        if (sel && elTraj && window.Plotly) {
          var val = sel.value || defaultCls;
          var targetClasses = [];
          var titleTxt = val;
          if (val.indexOf('__GRP__') === 0) {
            var gIdx = parseInt(val.replace('__GRP__', ''), 10);
            var grp = groups[gIdx];
            if (grp) {
              targetClasses = grp.classes.filter(function(c){ return excluded.indexOf(c) === -1; });
              titleTxt = grp.name;
            }
          } else {
            targetClasses = [val];
          }
          if (targetClasses.length === 0) {
            var avail = classes.filter(function(c){ return excluded.indexOf(c) === -1; });
            targetClasses = [avail.length > 0 ? avail[0] : defaultCls];
            titleTxt = targetClasses[0];
          }

          var yUpdates = scenarios.map(function(sName){
            var firstArr = (trajData[targetClasses[0]] && trajData[targetClasses[0]][sName]) ? trajData[targetClasses[0]][sName] : [];
            var sum = firstArr.map(function(){ return 0; });
            targetClasses.forEach(function(cls){
              var arr = (trajData[cls] && trajData[cls][sName]) ? trajData[cls][sName] : [];
              for (var i = 0; i < sum.length; i++) sum[i] += Number(arr[i] || 0);
            });
            return sum;
          });
          Plotly.restyle(elTraj, { y: yUpdates });
          Plotly.relayout(elTraj, { 'title.text': titleTxt, 'yaxis.autorange': true });
        }

        if (yrSel && elOv && window.Plotly && elOv.data) {
          var baseCount = nYrs * classes.length;
          if (elOv.data.length > baseCount) {
            var delC = [];
            for (var d = baseCount; d < elOv.data.length; d++) delC.push(d);
            Plotly.deleteTraces(elOv, delC);
          }
          var yrIdx = parseInt(yrSel.value, 10);
          var vis = [];
          for (var y = 0; y < nYrs; y++) {
            for (var c = 0; c < classes.length; c++) {
              var clsC = classes[c];
              vis.push(y === yrIdx && excluded.indexOf(clsC) === -1 && !groupedSet[clsC]);
            }
          }
          Plotly.restyle(elOv, {visible: vis});

          if (groups.length > 0 && elOv.data[0]) {
            var yVals = elOv.data[0].y;
            var addC = [];
            groups.forEach(function(g){
              var activeCls = g.classes.filter(function(c){ return excluded.indexOf(c) === -1; });
              if (activeCls.length === 0) return;
              var xSum = yVals.map(function(){ return 0; });
              activeCls.forEach(function(mc){
                var idx = classes.indexOf(mc);
                var traceIdx = yrIdx * classes.length + idx;
                if (idx !== -1 && elOv.data[traceIdx]) {
                  for (var k = 0; k < yVals.length; k++) {
                    xSum[k] += Number(elOv.data[traceIdx].x[k] || 0);
                  }
                }
              });
              addC.push({
                x: xSum, y: yVals, type: 'bar', orientation: 'h', name: g.name,
                marker: { color: g.color },
                hovertemplate: '%{y}<br>' + g.name + ': %{x:,.0f} ha<extra></extra>'
              });
            });
            if (addC.length > 0) Plotly.addTraces(elOv, addC);
          }

          Plotly.relayout(elOv, {
            'title.text': yrSel.options[yrSel.selectedIndex].text,
            'xaxis.autorange': true
          });
        }
      }

      window.sciendoResizeCompareCharts = function() {
        if (!window.Plotly) return;
        ['cmp-traj-plot', 'cmp-ov-plot'].forEach(function(pid){
          var pel = document.getElementById(pid);
          if (pel && pel.offsetParent !== null) Plotly.Plots.resize(pel);
        });
      };

      function initCompareCharts() {
        var sel = document.getElementById('cmp-traj-select');
        var excWrap = document.getElementById('cmp-ov-exc-ms');
        var yrSel = document.getElementById('cmp-ov-year-select');
        var mrgWrap = document.getElementById('cmp-mrg-wrap');
        var mrgBtn = document.getElementById('cmp-mrg-btn');
        var mrgName = document.getElementById('cmp-mrg-name');
        var mrgAdd = document.getElementById('cmp-mrg-add');
        if (!sel || sel.getAttribute('data-cmp-bound') === '1') return;
        sel.setAttribute('data-cmp-bound', '1');

        if (excWrap && window.__scMsRenderDisplay) window.__scMsRenderDisplay(excWrap);
        sel.addEventListener('change', updateCmpAll);
        if (excWrap) excWrap.addEventListener('sc:change', updateCmpAll);
        if (yrSel) yrSel.addEventListener('change', updateCmpAll);

        if (mrgBtn && mrgWrap) {
          mrgBtn.addEventListener('click', function(e){
            e.stopPropagation();
            mrgWrap.classList.toggle('open');
          });
        }
        if (!window.__scCmpMrgBound) {
          window.__scCmpMrgBound = true;
          document.addEventListener('click', function(e){
            var mw = document.getElementById('cmp-mrg-wrap');
            if (mw && !mw.contains(e.target)) mw.classList.remove('open');
          });
        }
        if (mrgAdd && mrgWrap) {
          mrgAdd.addEventListener('click', function(){
            var checked = [];
            mrgWrap.querySelectorAll('.sc-mrg-pop-list input[type=checkbox]:checked').forEach(function(cb){
              checked.push(cb.value);
            });
            if (checked.length === 0) return;
            var nm = (mrgName && mrgName.value.trim()) ? mrgName.value.trim() : (mergePrefix + ' ' + (groups.length + 1));
            var col = mrgColors[groups.length % mrgColors.length];
            groups.push({ name: nm, classes: checked, color: col });
            var newVal = '__GRP__' + (groups.length - 1);
            if (mrgName) mrgName.value = '';
            mrgWrap.querySelectorAll('.sc-mrg-pop-list input[type=checkbox]').forEach(function(cb){ cb.checked = false; });
            mrgWrap.classList.remove('open');
            refreshBuilderOptions();
            renderChips();
            syncSelectOptions(newVal);
            updateCmpAll();
          });
        }

        document.querySelectorAll('a[data-cmp-plot]').forEach(function(a){
          a.addEventListener('click', function(){
            var pid = a.getAttribute('data-cmp-plot');
            setTimeout(function(){
              var pel = document.getElementById(pid);
              if (pel && window.Plotly) Plotly.Plots.resize(pel);
            }, 60);
          });
        });
      }

      if (document.readyState === 'loading') {
        document.addEventListener('DOMContentLoaded', initCompareCharts);
      } else {
        setTimeout(initCompareCharts, 30);
      }
    })();
  ")))

  htmltools::tagList(sciendo_multiselect_assets(), shared_ctrl_ui, chips_bar, cmp_tabs_ui, cmp_charts_js)
}

#' Build LULC-ID-Sorted Comparison DT Table with Year Filter
#' @export
build_compare_dt_with_year_filter <- function(df_long, wrap_id, sel_id, scenarios, years, lbls, page_len = 12) {
  df_wide <- df_long %>%
    dplyr::select(Year, ID, Category, Scenario, Area_ha) %>%
    tidyr::pivot_wider(names_from = Scenario, values_from = Area_ha, values_fill = 0) %>%
    dplyr::arrange(Year, ID) %>%
    dplyr::select(-ID)

  yr_opts <- c(
    list(htmltools::tags$option(value = "", lbls$all_years)),
    lapply(years, function(y) htmltools::tags$option(value = y, y))
  )

  filter_ui <- htmltools::tags$div(
    style = "margin:8px 0; display:flex; align-items:center; gap:8px;",
    htmltools::tags$label(`for` = sel_id, style = "margin:0; font-weight:600;", lbls$yr_filter),
    htmltools::tags$select(
      id = sel_id,
      class = "form-control form-select form-select-sm input-sm",
      style = "width:140px; display:inline-block;",
      onchange = sprintf("var dt = jQuery('#%s table.dataTable').DataTable(); dt.column(0).search(this.value).draw();", wrap_id),
      yr_opts
    )
  )

  dt <- DT::datatable(
    df_wide,
    rownames = FALSE,
    extensions = c("Buttons", "Responsive"),
    options = list(
      order = list(),
      dom = "Blfrtip",
      buttons = list(
        list(extend = "copy",  className = "btn btn-default btn-light btn-sm"),
        list(extend = "csv",   className = "btn btn-default btn-light btn-sm"),
        list(extend = "excel", className = "btn btn-default btn-light btn-sm")
      ),
      pageLength = page_len,
      scrollX = TRUE
    )
  )
  num_cols <- base::intersect(scenarios, names(df_wide))
  if (length(num_cols) > 0L) {
    dt <- dt %>% DT::formatRound(columns = num_cols, digits = 1)
  }

  htmltools::tagList(filter_ui, htmltools::tags$div(id = wrap_id, dt))
}

#' Build Collapsible Planning-Unit Comparison Tables Widget
#' @export
build_compare_pu_tables_widget <- function(pu_df, scenarios, years, lbls) {
  if (is.null(pu_df) || nrow(pu_df) == 0L) {
    return(htmltools::tags$p(lbls$no_pu))
  }
  pu_labels <- unique(pu_df$PU_Name)
  pu_tags <- lapply(seq_along(pu_labels), function(idx) {
    pu_label <- pu_labels[idx]
    pu_sub <- pu_df %>% dplyr::filter(PU_Name == pu_label)
    wrap_id <- paste0("pu-table-wrap-", idx)
    htmltools::tags$details(
      style = "margin-bottom: 20px; border: 1px solid #ddd; border-radius: 5px; padding: 10px;",
      ontoggle = sprintf("if(this.open && window.jQuery){ setTimeout(function(){ jQuery('#%s table.dataTable').DataTable().columns.adjust(); }, 30); }", wrap_id),
      htmltools::tags$summary(
        style = "font-weight: bold; font-size: 1.1em; cursor: pointer; padding: 10px; background-color: #f8f9fa; border-radius: 3px; margin: -10px -10px 15px -10px;",
        pu_label
      ),
      build_compare_dt_with_year_filter(pu_sub, wrap_id, paste0("pu-yr-filter-", idx), scenarios, years, lbls, page_len = 10)
    )
  })
  htmltools::tagList(pu_tags)
}

#' Render the SCIENDO Scenario Comparison Report
#'
#' @param validated List returned by `validate_and_load_scenarios()`.
#' @param output_dir Output directory for the rendered HTML report.
#' @param lang Language code (`"id"` or `"en"`).
#' @param comp_data Optional pre-computed `build_comparison_data()` list.
#' @return Full path to the generated HTML report.
#' @export
generate_sciendo_compare_report <- function(validated, output_dir, lang = "id", comp_data = NULL) {
  start_time <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  if (is.null(comp_data)) {
    comp_data <- build_comparison_data(validated)
  }
  end_time <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")

  tmpl_name <- "sciendo_compare_report_template.Rmd"
  template_path <- resolve_sciendo_report_template(tmpl_name)
  if (is.null(template_path)) {
    stop("Comparison report template not found: ", tmpl_name)
  }

  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  }

  output_file <- paste0("sciendo_compare_report_", Sys.Date(), ".html")
  out_path <- file.path(output_dir, output_file)
  render_tmp <- tempfile("sciendo_cmp_rmd_")
  dir.create(render_tmp, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(render_tmp, recursive = TRUE), add = TRUE)

  rmarkdown::render(
    input             = template_path,
    output_file       = output_file,
    output_dir        = render_tmp,
    intermediates_dir = render_tmp,
    params            = list(
      comp_data   = comp_data,
      validated   = validated,
      lang        = lang,
      start_time  = start_time,
      end_time    = end_time,
      session_log = format_session_info_table()
    ),
    quiet = TRUE
  )
  rendered_tmp_file <- file.path(render_tmp, output_file)
  if (!file.copy(rendered_tmp_file, out_path, overwrite = TRUE)) {
    stop("Failed to copy rendered comparison report to: ", out_path)
  }
  out_path
}
