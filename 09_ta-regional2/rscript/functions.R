#' Check and Install Required Packages
#'
#' This function checks if a list of required packages are installed and loaded.
#' If any packages are missing or cannot be loaded, it prompts the user to install them.
#'
#' @param required_packages A character vector of package names to check and potentially install.
#'
#' @return None. This function is called for its side effects.
#'
#' @details
#' The function performs the following steps:
#' 1. Checks if each package in the list is installed.
#' 2. Attempts to load each installed package.
#' 3. If any packages are missing or fail to load, prompts the user to install them.
#' 4. If the user agrees, attempts to install and load the missing packages.
#'
#' @examples
#' \dontrun{
#' required_packages <- c("dplyr", "ggplot2", "tidyr")
#' check_and_install_packages(required_packages)
#' }
#'
#' @export
check_and_install_packages <- function(required_packages) {
  # Check if each package is installed and can be loaded
  missing_packages <- character(0)
  for (package in required_packages) {
    if (!requireNamespace(package, quietly = TRUE)) {
      missing_packages <- c(missing_packages, package)
    } else {
      tryCatch(
        {
          library(package, character.only = TRUE)
          cat(paste0("Package '", package, "' is installed and loaded.\n"))
        },
        error = function(e) {
          missing_packages <<- c(missing_packages, package)
          cat(paste0("Package '", package, "' is installed but could not be loaded: ", e$message, "\n"))
        }
      )
    }
  }
  
  # If there are missing packages, ask the user if they want to install them
  if (length(missing_packages) > 0) {
    cat("\nThe following packages are missing or could not be loaded:\n")
    cat(paste0("- ", missing_packages, "\n"))
    
    install_choice <- readline(prompt = "Do you want to install/reinstall these packages? (y/n): ")
    
    if (tolower(install_choice) == "y") {
      for (package in missing_packages) {
        cat(paste0("\nAttempting to install package '", package, "'...\n"))
        tryCatch(
          {
            install.packages(package)
            library(package, character.only = TRUE)
            cat(paste0("Package '", package, "' has been successfully installed and loaded.\n"))
          },
          error = function(e) {
            cat(paste0("Failed to install package '", package, "': ", e$message, "\n"))
          }
        )
      }
    } else {
      cat("\nPackage installation skipped. Some required packages are missing.\n")
    }
  } else {
    cat("\nAll required packages are installed and loaded.\n")
  }
}

#' Create area matrix from long projection data
#'
#' Converts a long data frame of land cover areas into a matrix where rows are
#' land cover IDs and columns are projection years.
#'
#' @param projection_long A data frame with columns `ID`, `YEAR`, and `AREA`.
#'   Usually created using `tidyr::pivot_longer()`.
#'
#' @return A numeric matrix with:
#'   \item{rows}{Land cover IDs}
#'   \item{columns}{Projection years (as character)}
#'
#' @examples
#' \dontrun{
#' area_matrix <- create_area_matrix(projection_long)
#' }
#'
#' @export
create_area_matrix <- function(projection_long) {
  if (anyNA(projection_long$ID) || any(!is.finite(projection_long$YEAR)) ||
      anyDuplicated(projection_long[c("ID", "YEAR")]) ||
      any(!is.finite(projection_long$AREA)) || any(projection_long$AREA < 0) ||
      nrow(projection_long) != length(unique(projection_long$ID)) * length(unique(projection_long$YEAR))) {
    stop("Periksa ID, tahun dan luas. Setiap kelas harus memiliki satu luas nonnegatif per tahun.")
  }
  years <- sort(unique(projection_long$YEAR))
  ids <- sort(unique(projection_long$ID))
  
  area_matrix <- matrix(
    0,
    nrow = length(ids),
    ncol = length(years),
    dimnames = list(ids, years)
  )
  
  for (i in seq_len(nrow(projection_long))) {
    area_matrix[
      as.character(projection_long$ID[i]),
      as.character(projection_long$YEAR[i])
    ] <- projection_long$AREA[i]
  }
  
  area_matrix
}

# ==============================================================================
# Null-coalescing operator
# ==============================================================================
#' Null-coalescing operator
#'
#' Mengembalikan `b` (RHS) jika `a` (LHS) adalah `NULL`, vektor kosong,
#' atau `NA`. Jika `a` memiliki nilai valid, `a` dikembalikan.
#'
#' @param a Nilai kiri.
#' @param b Nilai pengganti (fallback) jika `a` kosong/NA.
#'
#' @return `a` jika valid, selainnya `b`.
#'
#' @examples
#' NULL %||% "default"           # "default"
#' "Rp Juta" %||% "fallback"     # "Rp Juta"
#' NA %||% "default"             # "default"
#' character(0) %||% "default"   # "default"
#'
#' @name grapes-or-or-grapes
#' @aliases %||%
#' @export
`%||%` <- function(a, b) {
  if (is.null(a) || length(a) == 0 || (length(a) == 1 && is.na(a))) b else a
}

#' Read input file (Excel or CSV) into a tibble or matrix
#'
#' Reads an input file from Excel (`.xlsx`, `.xls`) or CSV (`.csv`, `.txt`),
#' with optional conversion to a numeric matrix.
#'
#' @param path Character. Path to the input file.
#' @param sheet Character or `NULL`. Sheet name for Excel files. If `NULL`,
#'   the first sheet is used.
#' @param skip Integer. Number of rows to skip before reading data.
#' @param header Logical. If `TRUE`, the first row after `skip` is used as
#'   column names.
#' @param as_matrix Logical. If `TRUE`, the data is returned as a matrix.
#'
#' @return A `tibble` if `as_matrix = FALSE`, or a `matrix` if `TRUE`.
#'
#' @details
#' The function automatically detects the file extension. For Excel files,
#' the `readxl` package is used. For CSV/TXT files, `utils::read.csv` is used.
#'
#' @importFrom readxl read_excel
#' @importFrom tools file_ext
#' @importFrom tibble as_tibble
#' @importFrom utils read.csv
#'
#' @examples
#' \dontrun{
#' sector <- read_input_file("data/io.xlsx", sheet = "sector", header = TRUE)
#' ic <- read_input_file("data/io.xlsx", sheet = "intermediate_consumption",
#'                        as_matrix = TRUE)
#' }
#'
#' @export
read_input_file <- function(path, sheet = NULL, skip = 0, header = FALSE, as_matrix = FALSE) {
  ext <- tolower(tools::file_ext(path))
  
  if (ext %in% c("xls", "xlsx")) {
    if (!requireNamespace("readxl", quietly = TRUE)) {
      stop("Package 'readxl' is required for Excel files.")
    }
    data <- readxl::read_excel(path, sheet = sheet, skip = skip, col_names = header)
  } else if (ext %in% c("csv", "txt")) {
    data <- utils::read.csv(path, skip = skip, header = header)
  } else {
    stop("Unsupported file format. Please upload CSV or Excel.")
  }
  
  data <- tibble::as_tibble(data)
  
  if (as_matrix) {
    return(as.matrix(data))
  }
  
  return(data)
}

# Read metadata separately so downloads work before the projection is run.
projection_money <- function(path = NULL, profile = NULL) {
  if (!is.null(path)) {
    if (grepl("[.]rds$", path, ignore.case = TRUE)) {
      obj <- readRDS(path)
      profile <- obj$profile %||% obj$metadata$profile
    } else {
      sheet <- intersect(c("Profile Data", "Profil Data", "0. Profil Data", "Profile", "Profil"),
                         readxl::excel_sheets(path))[1]
      profile <- list()
      if (!is.na(sheet)) {
        tab <- readxl::read_excel(path, sheet = sheet, col_types = "text")
        keys <- tolower(trimws(tab[[1]]))
        for (field in c("mata uang", "currency", "faktor pengali nilai moneter", "asal faktor")) {
          if (field %in% keys) {
            val <- tab[[2]][match(field, keys)]
            if (field == "faktor pengali nilai moneter") profile$currency_multiplier <- val
            if (field == "asal faktor") profile$scale_assumed <- grepl("tidak tercatat", val)
            if (field %in% c("mata uang", "currency")) profile$currency <- val
          }
        }
      }
    }
  }
  assumed <- !("currency_multiplier" %in% names(profile))
  scale <- if (assumed) 1e6 else suppressWarnings(as.numeric(profile$currency_multiplier))
  if (length(scale) != 1L || !is.finite(scale) || scale <= 0) stop("Faktor pengali nilai moneter tidak valid.")
  code <- profile$currency
  if (!length(code) || is.na(code) || !nzchar(trimws(code))) code <- "Rp"
  code <- trimws(gsub("(?i)^(juta|ribu|miliar) +| +(juta|ribu|miliar)$", "", trimws(code), perl = TRUE))
  if (toupper(code) %in% c("RP", "IDR", "RUPIAH")) code <- "IDR"
  prefix <- if (code == "IDR") "Rp" else code
  word <- switch(format(scale, scientific = FALSE, trim = TRUE),
    "1" = "", "1000" = "ribu", "1000000" = "juta", "1000000000" = "miliar",
    "1000000000000" = "triliun", format(scale, scientific = FALSE, trim = TRUE))
  list(currency = code, currency_multiplier = scale, scale_assumed = assumed || isTRUE(profile$scale_assumed),
       unit_label = trimws(paste(prefix, word)), currency_prefix = prefix)
}

#' Load projection baseline data from Excel or RDS
#'
#' Loads descriptive analysis results required to run the projection module.
#' The input can be either an Excel workbook (`IO_Analysis_Output.xlsx`) or
#' an RDS file produced by the descriptive analysis module.
#'
#' @param path Character. Path to the descriptive analysis file. Supported
#'   extensions are `.xlsx`, `.xls`, and `.rds`.
#' @param projection_area_file_bau Character. Path to the BAU land projection
#'   file (Excel/CSV) containing columns `ID`, `LC`, and one column per
#'   projection year.
#'
#' @return A list containing:
#'   \item{gdp_baseline}{Tibble of baseline GDP and related coefficients}
#'   \item{leontief_matrix}{Leontief inverse matrix}
#'   \item{full_io_table}{Complete IO matrix}
#'   \item{code_registry}{Code registry tibble}
#'   \item{sector_idx}{Index of sector rows in the IO table}
#'   \item{income_multiplier}{Income multiplier table}
#'   \item{labour_multiplier}{Labour multiplier table}
#'   \item{SUB_multiplier}{Gross operating surplus multiplier table}
#'   \item{output_multiplier}{Output multiplier table}
#'   \item{linkage_table}{Linkage table}
#'   \item{land_prop}{Land proportion matrix}
#'   \item{P_default}{Default land proportion matrix}
#'   \item{growth_rate}{Baseline growth rate data}
#'   \item{area_matrix_bau}{BAU area matrix}
#'   \item{projection_area_bau}{Raw BAU land projection table}
#'
#' @examples
#' \dontrun{
#' baseline <- load_projection_baseline(
#'   path = "output/descriptive_analysis_module.rds",
#'   projection_area_file_bau = "data/luc_projection_bau.xlsx"
#' )
#' }
#'
#' @export
load_projection_baseline <- function(path, projection_area_file_bau) {
  
  profile <- list(
    area_name = "Wilayah Tidak Diketahui",
    year      = NA_integer_,
    currency  = "Rp Juta",
    io_source = "-"
  )
  
  if (grepl("\\.rds$", path, ignore.case = TRUE)) {
    
    # =====================================================
    # RDS BRANCH
    # =====================================================
    io <- readRDS(path)
    
    gdp_baseline      <- io$gdp_baseline
    leontief_matrix   <- io$linkage$Leontief
    full_io_table     <- io$full_io_table
    code_registry     <- io$code_registry
    sector_idx        <- which(code_registry$Type == "Sector")
    income_multiplier <- io$multipliers$income
    labour_multiplier <- io$multipliers$labour
    SUB_multiplier    <- io$multipliers$sub
    output_multiplier <- io$multipliers$output
    linkage_table     <- io$linkage
    growth_rate       <- io$growth_rate
    
    if (!is.null(io$profile) && is.list(io$profile)) {
      profile <- list(
        area_name = io$profile$area_name %||% profile$area_name,
        year      = io$profile$year      %||% profile$year,
        currency  = io$profile$currency  %||% profile$currency,
        io_source = io$profile$io_source %||% profile$io_source
      )
    } else if (!is.null(io$metadata$profile) && is.list(io$metadata$profile)) {
      profile <- list(
        area_name = io$metadata$profile$area_name %||% profile$area_name,
        year      = io$metadata$profile$year      %||% profile$year,
        currency  = io$metadata$profile$currency  %||% profile$currency,
        io_source = io$metadata$profile$io_source %||% profile$io_source
      )
    }
    
    # Intermediate consumption: langsung dari RDS, fallback ke full_io_table
    if (!is.null(io$intermediate_consumption)) {
      intermediate_consumption <- io$intermediate_consumption
    } else {
      sector_idx <- which(code_registry$Type == "Sector")
      
      # Cek apakah rownames full_io_table = label atau kode
      row_labels_in_table <- rownames(full_io_table)
      sector_labels       <- as.character(code_registry$Label[sector_idx])
      sector_codes        <- as.character(code_registry$Code[sector_idx])
      
      if (all(sector_labels %in% row_labels_in_table)) {
        # full_io_table pakai LABEL
        intermediate_consumption <- full_io_table[sector_labels, sector_labels, drop = FALSE]
      } else if (all(sector_codes %in% row_labels_in_table)) {
        # full_io_table pakai KODE (backward compat)
        intermediate_consumption <- full_io_table[sector_codes, sector_codes, drop = FALSE]
      } else {
        # Fallback: subset by position
        intermediate_consumption <- full_io_table[sector_idx, sector_idx, drop = FALSE]
      }
    }
    storage.mode(intermediate_consumption) <- "numeric"
    
    # Land proportion
    land_prop <- io$land_proportion
    P_default <- as.matrix(land_prop)
    storage.mode(P_default) <- "numeric"
    
    # Sector index: constrained / unconstrained
    if (!is.null(io$constrained) && !is.null(io$unconstrained)) {
      constrained   <- io$constrained
      unconstrained <- io$unconstrained
    } else {
      berbasis_lahan <- tolower(trimws(as.character(io$sector$Berbasis_Lahan)))
      constrained    <- as.numeric(berbasis_lahan %in% c("ya", "yes", "true", "1"))
      unconstrained  <- 1 - constrained
    }
    
  } else if (grepl("\\.xlsx$|\\.xls$", path, ignore.case = TRUE)) {
    
    # =====================================================
    # EXCEL BRANCH
    # =====================================================
    sheets <- readxl::excel_sheets(path)
    
    profile_sheet <- intersect(
      c("Profile Data", "Profil Data", "0. Profil Data", "Profile", "Profil"),
      sheets
    )[1]
    
    if (!is.na(profile_sheet) && length(profile_sheet) == 1) {
      profile_raw <- tryCatch(
        readxl::read_excel(path, sheet = profile_sheet, col_names = TRUE),
        error = function(e) NULL
      )
      
      if (!is.null(profile_raw) && nrow(profile_raw) > 0) {
        pnames <- tolower(trimws(as.character(profile_raw[[1]])))
        pvals  <- as.character(profile_raw[[2]])
        
        pick <- function(pattern) {
          idx <- grep(pattern, pnames, ignore.case = TRUE)
          if (length(idx) > 0) trimws(pvals[idx[1]]) else NA_character_
        }
        
        area_name <- pick("lokasi|area")
        year_val  <- pick("tahun|year")
        currency  <- pick("mata uang|currency")
        io_source <- pick("sumber|source")
        
        profile <- list(
          area_name = if (!is.na(area_name)) area_name else profile$area_name,
          year      = if (!is.na(year_val))  as.integer(year_val) else profile$year,
          currency  = if (!is.na(currency))  currency  else profile$currency,
          io_source = if (!is.na(io_source)) io_source else profile$io_source
        )
      }
    }
    
    gdp_sheet_candidates <- c("GDP", "Analisis Deskriptif", "Analisis_Deskriptif",
                              "Gdp", "gdp")
    gdp_sheet <- intersect(gdp_sheet_candidates, sheets)[1]
    
    if (is.na(gdp_sheet) || length(gdp_sheet) == 0) {
      stop("Sheet 'GDP' (atau alias 'Analisis Deskriptif') tidak ditemukan. ",
           "Sheet tersedia: ", paste(sheets, collapse = ", "))
    }
    
    gdp_baseline <- read_input_file(path, sheet = gdp_sheet, header = TRUE)
    # Descriptive exports now use NTB labels. Keep the internal GDP fields.
    if (!"GDP" %in% names(gdp_baseline)) gdp_baseline$GDP <- gdp_baseline$NTB
    if (!"GDP_PROP" %in% names(gdp_baseline)) gdp_baseline$GDP_PROP <- gdp_baseline$NTB_PROP
    if (is.null(gdp_baseline$CATEGORY)) {
      gdp_baseline$CATEGORY <- rep("Unknown", nrow(gdp_baseline))
    }
    
    leontief_matrix <- as.matrix(
      read_input_file(path, sheet = "Leontief_Matrix", as_matrix = TRUE)
    )
    
    code_registry <- read_input_file(path, sheet = "Code_Registry", header = TRUE)
    
    # ---- Helper: baca matriks dengan rownames di kolom 1 ----
    read_matrix_with_rownames <- function(path, sheet) {
      raw <- readxl::read_excel(path, sheet = sheet, col_names = TRUE)
      
      row_labels <- as.character(raw[[1]])
      
      mat <- as.matrix(raw[, -1, drop = FALSE])
      storage.mode(mat) <- "numeric"
      
      rownames(mat) <- row_labels
      colnames(mat) <- row_labels   # paksa sama agar subset [row, col] konsisten
      
      mat
    }
    
    # ---- code_registry harus dibaca lebih dulu ----
    code_registry <- read_input_file(path, sheet = "Code_Registry", header = TRUE)
    
    # ---- Leontief: tetap seperti semula (tidak diubah) ----
    leontief_matrix <- as.matrix(
      read_input_file(path, sheet = "Leontief_Matrix", as_matrix = TRUE)
    )
    
    # ---- Full IO Table: baca dengan header + rownames ----
    full_io_table <- read_matrix_with_rownames(path, "Full_IO_Table")
    
    # ---- Filter sektor via code_registry ----
    sector_idx    <- which(code_registry$Type == "Sector")
    
    # full_io_table sekarang pakai LABEL sebagai rownames/colnames (bukan Code)
    # — ambil Label dari code_registry, bukan Code
    sector_labels <- as.character(code_registry$Label[sector_idx])
    
    # Validasi: label harus ada di rownames full_io_table
    missing <- setdiff(sector_labels, rownames(full_io_table))
    if (length(missing) > 0) {
      # Fallback: coba subset via posisi (Row_Index / Col_Index)
      message("[load_projection_baseline] Label sektor tidak match rownames. ",
              "Fallback ke subset via posisi (Row_Index/Col_Index).")
      
      row_pos <- code_registry$Row_Index[sector_idx]
      col_pos <- code_registry$Col_Index[sector_idx]
      
      # Buang NA
      row_pos <- row_pos[!is.na(row_pos)]
      col_pos <- col_pos[!is.na(col_pos)]
      
      if (length(row_pos) != length(col_pos)) {
        stop("Row_Index dan Col_Index tidak konsisten di code_registry. ",
             "Cek sheet Code_Registry.")
      }
      
      intermediate_consumption <- full_io_table[row_pos, col_pos, drop = FALSE]
    } else {
      # ---- Intermediate consumption: subset by name (label) ----
      intermediate_consumption <- full_io_table[sector_labels, sector_labels, drop = FALSE]
    }
    storage.mode(intermediate_consumption) <- "numeric"
    
    income_multiplier <- read_input_file(path, sheet = "Multiplier_Income", header = TRUE)
    labour_multiplier <- read_input_file(path, sheet = "Multiplier_Labour", header = TRUE)
    SUB_multiplier    <- read_input_file(path, sheet = "Multiplier_SUB",    header = TRUE)
    output_multiplier <- read_input_file(path, sheet = "Multiplier_Output", header = TRUE)
    linkage_table     <- read_input_file(path, sheet = "Linkage",           header = TRUE)
    
    # Land proportion — deteksi fleksibel berbagai format
    land_prop_raw <- read_input_file(path, sheet = "Land_Proportion", header = TRUE)
    col_names     <- colnames(land_prop_raw)
    
    # ---- Deteksi format ----
    # A. Format baru: kolom "V1", "V2", ... (LC codes) → orientasi Sektor × LC
    # B. Format lama: kolom "S1", "S2", ... (Sector codes) → orientasi LC × Sektor (perlu transpose)
    # C. Format label: ada kolom "Sektor"/"ID" + kolom numerik
    
    sector_cols <- grep("^S\\d+$", col_names, value = TRUE)   # S1, S2, ...
    lc_cols     <- grep("^V\\d+$", col_names, value = TRUE)   # V1, V2, ...
    
    if (length(lc_cols) > 0) {
      # ---- Format A: V1, V2, ... (26 LC) — orientasi sudah Sektor × LC ----
      P_default <- as.matrix(land_prop_raw[, lc_cols, drop = FALSE])
      storage.mode(P_default) <- "numeric"
      
    } else if (length(sector_cols) > 0) {
      # ---- Format B: S1, S2, ... (66 sektor) — orientasi LC × Sektor, perlu transpose ----
      P_default <- t(as.matrix(land_prop_raw[, sector_cols, drop = FALSE]))
      storage.mode(P_default) <- "numeric"
      
    } else {
      # ---- Format C: kolom pertama = label, sisanya LC ----
      label_candidates <- c("Sektor", "SECTOR", "Sector", "sector",
                            "ID", "id", "Kode", "KODE", "LC")
      label_col <- intersect(label_candidates, col_names)
      
      numeric_cols <- setdiff(col_names, label_col)
      if (length(numeric_cols) == 0) {
        stop("Land_Proportion sheet tidak memiliki kolom tutupan lahan yang valid.")
      }
      
      P_default <- suppressWarnings(
        as.matrix(land_prop_raw[, numeric_cols, drop = FALSE])
      )
      P_default <- apply(P_default, 2, function(x) as.numeric(as.character(x)))
      if (is.null(dim(P_default))) P_default <- matrix(P_default, ncol = 1)
      P_default[is.na(P_default)] <- 0
      storage.mode(P_default) <- "numeric"
    }
    
    # Growth rate
    growth_rate <- tryCatch(
      read_input_file(path, sheet = "Growth_Rate", header = TRUE),
      error = function(e) NULL
    )
    
    # Sector index: constrained / unconstrained from sector sheet
    sector_tbl <- read_input_file(path, sheet = "Sector", header = TRUE)
    berbasis_lahan <- tolower(trimws(as.character(sector_tbl[[3]])))
    constrained    <- as.numeric(berbasis_lahan %in% c("ya", "yes", "true", "1"))
    unconstrained  <- 1 - constrained
    
  } else {
    stop("Unsupported file format. Please provide .xlsx or .rds.")
  }
  
  # =====================================================
  # AREA MATRIX BAU
  # =====================================================
  sector_idx <- which(code_registry$Type == "Sector")
  
  money <- if (exists("io", inherits = FALSE)) {
    projection_money(profile = io$profile %||% io$metadata$profile)
  } else projection_money(path)
  profile[names(money)] <- money
  if (money$scale_assumed) warning("Faktor pengali tidak tercatat. Asumsi format lama: 1.000.000.")
  projection_area_bau <- read_input_file(projection_area_file_bau, header = TRUE)
  
  if (!all(c("ID", "LC") %in% names(projection_area_bau)) ||
      anyDuplicated(projection_area_bau$ID) || anyNA(projection_area_bau$LC) ||
      anyDuplicated(trimws(projection_area_bau$LC))) stop("Periksa ID dan nama kelas proyeksi BAU.")
  lookup <- if (exists("io", inherits = FALSE)) io$landuse_table else if ("Land_Cover" %in% readxl::excel_sheets(path)) {
    read_input_file(path, sheet = "Land_Cover", header = TRUE)
  }
  if (!is.null(lookup)) {
    pos <- match(lookup$ID, projection_area_bau$ID)
    if (length(pos) != nrow(projection_area_bau) || anyNA(pos) || anyDuplicated(pos) ||
        !identical(trimws(lookup$LC), trimws(projection_area_bau$LC[pos])))
      stop("Samakan ID dan nama tutupan lahan BAU dengan hasil deskriptif.")
  }
  projection_long_bau <- projection_area_bau |>
    tidyr::pivot_longer(
      cols = -c(ID, LC),
      names_to = "YEAR",
      values_to = "AREA"
    ) |>
    dplyr::mutate(YEAR = as.numeric(YEAR))
  
  area_matrix_bau <- create_area_matrix(projection_long_bau)
  if (!is.null(lookup)) area_matrix_bau <- area_matrix_bau[as.character(lookup$ID), , drop = FALSE]
  
  # Pastikan P_default memiliki nama baris (sektor) dan kolom (tutupan lahan)
  # agar pencocokan sheet 'land_proportion' selalu berbasis nama, bukan posisi.
  if (is.null(rownames(P_default)) && nrow(P_default) == nrow(gdp_baseline)) {
    rownames(P_default) <- as.character(gdp_baseline$SECTOR)
  }
  lc_labels <- if (!is.null(lookup) && "LC" %in% names(lookup)) {
    as.character(lookup$LC)
  } else {
    as.character(projection_area_bau$LC)
  }
  if ((is.null(colnames(P_default)) || all(grepl("^V\\d+$", colnames(P_default)))) &&
      ncol(P_default) == length(lc_labels)) {
    colnames(P_default) <- lc_labels
  }
  
  # =====================================================
  # RETURN
  # =====================================================
  list(
    gdp_baseline             = gdp_baseline,
    leontief_matrix          = leontief_matrix,
    full_io_table            = full_io_table,
    code_registry            = code_registry,
    sector_idx               = sector_idx,
    intermediate_consumption = intermediate_consumption,
    income_multiplier        = income_multiplier,
    labour_multiplier        = labour_multiplier,
    SUB_multiplier           = SUB_multiplier,
    output_multiplier        = output_multiplier,
    linkage_table            = linkage_table, 
    land_prop                = P_default, # proporsi lahan dari tahap IO, Data input statis
    P_default                = P_default, # parameter awal untuk proyeksi, Parameter yang bisa di-override
    growth_rate              = growth_rate,
    area_matrix_bau          = area_matrix_bau,
    projection_area_bau      = projection_area_bau,
    constrained              = constrained,
    unconstrained            = unconstrained,
    profile                  = profile
  )
}

#' Load scenario inputs with fallback to baseline
#'
#' @param sc_input Named list berisi path file skenario:
#'   `luc_projection`, `land_distribution`, `growth_rate`, `lpc`,
#'   `io_changes`, `intensity`.
#' @param P_default Matriks proporsi lahan baseline.
#' @param growth_rate Data growth rate baseline.
#'
#' @return List berisi:
#'   \item{luc_projection}{Path ke file proyeksi lahan}
#'   \item{area_matrix_scenario}{Matriks tutupan lahan skenario (opsional)}
#'   \item{P}{Matriks proporsi lahan skenario}
#'   \item{lpc_scenario}{Tibble LPC skenario atau NULL}
#'   \item{io_changes}{Tibble perubahan IO atau NULL}
#'
#' @export
load_scenario_inputs <- function(sc_input, P_default, profile = NULL) {
  
  # --- A. Land Distribution (sheet "land_proportion") ------------------------
  # Default: gunakan P_default baseline
  P_sc <- P_default
  
  if (!is.null(sc_input$land_distribution) &&
      file.exists(sc_input$land_distribution)) {
    
    # Cek apakah sheet "land_proportion" ada di file
    sheet_names <- readxl::excel_sheets(sc_input$land_distribution)
    
    if ("land_proportion" %in% sheet_names) {
      # ✓ Sheet ada → baca dan proses
      cat("✓ Sheet 'land_proportion' ditemukan → gunakan proporsi skenario\n")
      
      land_prop_sc <- read_input_file(
        sc_input$land_distribution,
        header = TRUE,
        sheet  = "land_proportion"
      )
      
      norm_key <- function(x) tolower(trimws(as.character(x)))
      lp_cols_norm <- norm_key(colnames(land_prop_sc))
      sec_col_idx <- which(lp_cols_norm %in% norm_key(c(
        "Sektor", "SECTOR", "Nama Sektor", "Nama_Sektor", "NAMA SEKTOR EKONOMI"
      )))
      if (length(sec_col_idx) == 0) {
        stop("Sheet 'land_proportion': kolom nama sektor ('Sektor') tidak ditemukan. Gunakan template Asumsi 1 agar baris sektor dapat dicocokkan dengan tepat.")
      }
      sec_col_name <- colnames(land_prop_sc)[sec_col_idx[1]]
      
      # Kolom LC = semua kolom selain kolom ID/NO dan kolom Sektor
      id_cols_mask <- lp_cols_norm %in% norm_key(c("ID", "NO", "Sector_Code", "Kode_Sektor"))
      lc_cols <- colnames(land_prop_sc)[!id_cols_mask & seq_along(colnames(land_prop_sc)) != sec_col_idx[1]]
      
      if (length(lc_cols) == 0) {
        stop("Tidak ditemukan kolom tutupan lahan pada sheet 'land_proportion'.")
      }
      
      # Validasi & pencocokan baris (Sektor) terhadap rownames(P_default)
      if (is.null(rownames(P_default)) || is.null(colnames(P_default))) {
        stop("Sheet 'land_proportion': matriks P_default baseline tidak memiliki nama sektor atau tutupan lahan untuk pencocokan.")
      }
      raw_sec <- land_prop_sc[[sec_col_name]]
      missing_sec <- is.na(raw_sec) | !nzchar(trimws(as.character(raw_sec)))
      if (any(missing_sec)) {
        stop(sprintf(
          "Sheet 'land_proportion': ditemukan %d baris dengan nama sektor kosong pada kolom '%s'.",
          sum(missing_sec), sec_col_name
        ))
      }
      sc_row_keys   <- norm_key(raw_sec)
      base_row_keys <- norm_key(rownames(P_default))
      
      if (any(duplicated(sc_row_keys))) {
        dup_sec <- unique(as.character(raw_sec)[duplicated(sc_row_keys)])
        stop(sprintf(
          "Sheet 'land_proportion': ditemukan nama sektor duplikat (%s). Pastikan setiap sektor hanya muncul satu kali.",
          paste(dup_sec, collapse = ", ")
        ))
      }
      if (any(duplicated(base_row_keys))) {
        stop("Sheet 'land_proportion': nama sektor baseline pada P_default mengandung duplikat sehingga pencocokan ambigu.")
      }
      
      unknown_sec <- as.character(raw_sec)[!(sc_row_keys %in% base_row_keys)]
      if (length(unknown_sec) > 0) {
        stop(sprintf(
          "Sheet 'land_proportion': sektor berikut tidak ditemukan di data baseline (%s). Periksa ejaan nama sektor agar sesuai dengan template.",
          paste(unique(unknown_sec), collapse = ", ")
        ))
      }
      missing_base_sec <- rownames(P_default)[!(base_row_keys %in% sc_row_keys)]
      if (length(missing_base_sec) > 0) {
        stop(sprintf(
          "Sheet 'land_proportion': sektor baseline berikut belum tersedia (%s).",
          paste(missing_base_sec, collapse = ", ")
        ))
      }
      
      # Validasi & pencocokan kolom (Tutupan Lahan) terhadap colnames(P_default)
      missing_lc <- is.na(lc_cols) | !nzchar(trimws(lc_cols))
      if (any(missing_lc)) {
        stop("Sheet 'land_proportion': ditemukan nama kolom tutupan lahan yang kosong.")
      }
      sc_col_keys   <- norm_key(lc_cols)
      base_col_keys <- norm_key(colnames(P_default))
      
      if (any(duplicated(sc_col_keys))) {
        dup_lc <- unique(lc_cols[duplicated(sc_col_keys)])
        stop(sprintf(
          "Sheet 'land_proportion': ditemukan kolom tutupan lahan duplikat (%s). Pastikan setiap kelas tutupan lahan hanya muncul satu kali.",
          paste(dup_lc, collapse = ", ")
        ))
      }
      if (any(duplicated(base_col_keys))) {
        stop("Sheet 'land_proportion': nama tutupan lahan baseline pada P_default mengandung duplikat sehingga pencocokan ambigu.")
      }
      
      unknown_lc <- lc_cols[!(sc_col_keys %in% base_col_keys)]
      if (length(unknown_lc) > 0) {
        stop(sprintf(
          "Sheet 'land_proportion': kolom tutupan lahan berikut tidak ditemukan di data baseline (%s).",
          paste(unique(unknown_lc), collapse = ", ")
        ))
      }
      missing_base_lc <- colnames(P_default)[!(base_col_keys %in% sc_col_keys)]
      if (length(missing_base_lc) > 0) {
        stop(sprintf(
          "Sheet 'land_proportion': kelas tutupan lahan baseline berikut belum tersedia (%s).",
          paste(missing_base_lc, collapse = ", ")
        ))
      }
      
      # Susun matriks numerik dan sejajarkan urutan baris & kolom ke P_default
      P_raw <- as.matrix(land_prop_sc[, lc_cols, drop = FALSE])
      storage.mode(P_raw) <- "numeric"
      
      row_idx <- match(base_row_keys, sc_row_keys)
      col_idx <- match(base_col_keys, sc_col_keys)
      P_sc <- P_raw[row_idx, col_idx, drop = FALSE]
      rownames(P_sc) <- rownames(P_default)
      colnames(P_sc) <- colnames(P_default)
      
    } else {
      # ✗ Sheet tidak ada → pakai P_default
      cat("ℹ Sheet 'land_proportion' tidak ditemukan → gunakan P_default baseline\n")
      P_sc <- P_default
    }
    
  } else {
    cat("ℹ File land_distribution tidak tersedia → gunakan P_default baseline\n")
    P_sc <- P_default
  }
  
  # --- B. LUC Projection (sheet "luc_projection") ----------------------------
  area_matrix_sc <- NULL
  if (!is.null(sc_input$luc_projection) &&
      file.exists(sc_input$luc_projection)) {
    
    sheet_names  <- readxl::excel_sheets(sc_input$luc_projection)
    sheet_target <- if ("luc_projection" %in% sheet_names) {
      "luc_projection"
    } else {
      1  # fallback: sheet pertama
    }
    
    df_luc <- read_input_file(
      sc_input$luc_projection,
      header = TRUE,
      sheet  = sheet_target
    )
    
    # Asumsi: kolom pertama = ID, kolom kedua = LC, sisanya tahun
    projection_long <- df_luc |>
      tidyr::pivot_longer(
        cols      = -c(ID, LC),
        names_to  = "YEAR",
        values_to = "AREA"
      ) |>
      dplyr::mutate(YEAR = as.numeric(YEAR))
    
    area_matrix_sc <- create_area_matrix(projection_long)
  }
  
  # --- C. LPC Productivity ---------------------------------------------------
  lpc_sc <- NULL
  
  if (!is.null(sc_input$lpc) && file.exists(sc_input$lpc)) {
    # 1. Panggil read_input_file dengan parameter sheet dan skip
    # Catatan: skip = 11 melompati 11 baris judul/info sehingga Baris 12 menjadi Header Kolom.
    lpc_sc <- read_input_file(
      path = sc_input$lpc,
      sheet = "Skenario_LPC",
      skip = 11, # Sesuaikan dengan template
      header = TRUE
    )
    
    # 2. Ekstraksi & Konversi Kolom secara Fleksibel (Mendukung Template Baru & Lama)
    legacy <- "LPC SKENARIO 2 (Rp Juta/Ha)"
    if (any(c("LPC_S2", legacy) %in% names(lpc_sc))) {
      target <- projection_money(profile = profile)
      from <- target
      if ("Monetary_Unit" %in% readxl::excel_sheets(sc_input$lpc)) {
        meta <- readxl::read_excel(sc_input$lpc, sheet = "Monetary_Unit")
        if (nrow(meta) != 1L || !all(c("currency", "currency_multiplier") %in% names(meta))) {
          stop("Metadata satuan LPC tidak lengkap.")
        }
        from <- projection_money(profile = as.list(meta))
      } else if (legacy %in% names(lpc_sc)) {
        from <- projection_money(profile = list(currency = "IDR", currency_multiplier = 1e6))
      }
      if (!identical(from$currency, target$currency)) stop("Mata uang LPC berbeda dari data dasar.")
      field <- if ("LPC_S2" %in% names(lpc_sc)) "LPC_S2" else legacy
      lpc_sc$LPC_S2 <- as.numeric(lpc_sc[[field]]) * from$currency_multiplier / target$currency_multiplier
      if (legacy %in% names(lpc_sc)) lpc_sc[[legacy]] <- NULL
      growth <- intersect(c("TARGET GROWTH FACTOR (%)", "TARGET GROWTH (%)"), names(lpc_sc))
      if (length(growth)) lpc_sc$Growth_Factor <- as.numeric(lpc_sc[[growth[1]]])
    } else if ("Increment_Rate" %in% colnames(lpc_sc)) {
      # Format Skrip Lama
      lpc_sc$Increment_Rate <- as.numeric(lpc_sc$Increment_Rate)
      
      if ("Area_Implemented" %in% colnames(lpc_sc)) {
        lpc_sc$Area_Implemented <- as.numeric(lpc_sc$Area_Implemented)
      }
    }
  }
  
  # --- D. IO Changes / Restrukturisasi (sheet "Restrukturisasi") ------------
  io_sc <- NULL     
  
  if (!is.null(sc_input$io_changes) && file.exists(sc_input$io_changes)) {
    sheet_names_io <- readxl::excel_sheets(sc_input$io_changes)
    
    # Deteksi nama sheet
    if ("Asumsi_3_Realokasi_FD" %in% sheet_names_io) {
      sheet_target <- "Asumsi_3_Realokasi_FD"
      # Cek apakah header di baris 1 (v2) atau baris 4 (v1)
      preview_df <- read_input_file(sc_input$io_changes, sheet = sheet_target, skip = 0, header = FALSE)
      if (any(grepl("Sektor Asal", unlist(preview_df[1, ]), ignore.case = TRUE))) {
        skip_rows <- 0
      } else {
        skip_rows <- 3
      }
    } else {
      sheet_target <- 1
      skip_rows <- 0
    }
    
    # Pembacaan menggunakan fungsi kustom read_input_file()
    io_sc <- read_input_file(
      path = sc_input$io_changes,
      sheet = sheet_target,
      skip = skip_rows,
      header = TRUE
    )
    colnames(io_sc) <- trimws(colnames(io_sc))
    
    # --- Validasi & Capping Maksimal 90% (0.90) pada Kolom Tahun (misal 2025 s/d 2045) ---
    year_cols <- grep("^[0-9]{4}$", colnames(io_sc), value = TRUE)
    
    if (length(year_cols) > 0) {
      for (yr in year_cols) {
        io_sc[[yr]] <- as.numeric(io_sc[[yr]])
        
        for (idx in seq_along(io_sc[[yr]])) {
          val <- io_sc[[yr]][idx]
          if (!is.na(val)) {
            # Konversi jika persentase diinput dalam skala 0-100 (misal 95% -> 0.95)
            if (val > 1) val <- val / 100
            
            # Capping maksimal 90% (0.90)
            if (val > 0.90) {
              warning(sprintf(
                "⚠️ [CAPPING 90%%] Baris %d pada tahun %s melebihi 90%% (%.1f%%). Nilai otomatis dibatasi menjadi 90.0%%.",
                idx, yr, val * 100
              ))
              val <- 0.90
            }
            io_sc[[yr]][idx] <- val
          }
        }
      }
    }
    
    # Penanganan format kolom lama (jika menggunakan kolom Change_Pct)
    if ("Change_Pct" %in% colnames(io_sc)) {
      io_sc$Change_Pct <- as.numeric(io_sc$Change_Pct)
      io_sc$Change_Pct <- ifelse(io_sc$Change_Pct > 1, io_sc$Change_Pct / 100, io_sc$Change_Pct)
      io_sc$Change_Pct <- pmin(io_sc$Change_Pct, 0.90)
    }
    
    message("✓ Data IO Changes / Asumsi 3 berhasil dimuat via read_input_file().")
  }
  
  # Return List Struktur Lengkap
  list(
    luc_projection = sc_input$luc_projection,
    area_matrix_scenario = area_matrix_sc,
    P = P_sc,
    lpc_scenario = lpc_sc,
    io_changes = io_sc
  )
}

#' Load Population Projection from Excel or CSV
#'
#' Membaca file proyeksi penduduk dengan 2 kolom wajib:
#' `Tahun` (atau `YEAR`) dan `Populasi` (atau `POPULATION`).
#' Nama kolom dideteksi secara fleksibel (case-insensitive).
#'
#' @param path Character. Path ke file `.xlsx`, `.xls`, atau `.csv`.
#' @param sheet Character atau Integer. Nama/indeks sheet untuk file Excel.
#'   Default: sheet pertama.
#'
#' @return Tibble dengan kolom `Tahun` (integer) dan `Populasi` (numeric),
#'   terurut menaik berdasarkan Tahun. Mengembalikan `NULL` jika file tidak
#'   valid atau kolom wajib tidak ditemukan.
#'
#' @export
load_population_projection <- function(path, sheet = 1) {
  if (is.null(path) || !file.exists(path)) return(NULL)
  
  # ---- 1. Baca file sesuai ekstensi ----
  ext <- tolower(tools::file_ext(path))
  
  df <- tryCatch({
    if (ext %in% c("xlsx", "xls")) {
      as.data.frame(readxl::read_excel(path, sheet = sheet))
    } else if (ext == "csv") {
      as.data.frame(readr::read_csv(path, show_col_types = FALSE))
    } else {
      return(NULL)
    }
  }, error = function(e) {
    warning("[load_population_projection] Gagal baca file: ", conditionMessage(e))
    NULL
  })
  
  if (is.null(df) || nrow(df) == 0) return(NULL)
  
  # ---- 2. Deteksi kolom Tahun dan Populasi secara fleksibel ----
  col_names <- tolower(trimws(colnames(df)))
  
  year_candidates <- c("tahun", "year", "yr", "periode", "period")
  pop_candidates  <- c("populasi", "population", "pop", "jumlah_penduduk",
                       "jumlah penduduk", "penduduk", "total_population")
  
  year_col <- which(col_names %in% year_candidates)
  pop_col  <- which(col_names %in% pop_candidates)
  
  if (length(year_col) == 0 || length(pop_col) == 0) {
    warning(
      "[load_population_projection] Kolom 'Tahun' dan/atau 'Populasi' tidak ditemukan. ",
      "Kolom tersedia: ", paste(colnames(df), collapse = ", ")
    )
    return(NULL)
  }
  
  # Ambil kolom pertama jika ada duplikat
  year_col <- year_col[1]
  pop_col  <- pop_col[1]
  
  # ---- 3. Sanitasi nilai ----
  years <- suppressWarnings(as.integer(df[[year_col]]))
  pops  <- suppressWarnings(as.numeric(df[[pop_col]]))
  
  if (!length(years) || anyNA(years) || anyDuplicated(years) || any(!is.finite(pops) | pops <= 0))
    stop("Periksa tahun yang berulang atau kosong dan jumlah penduduk yang tidak positif.")
  
  # ---- 4. Urutkan dan kembalikan tibble ----
  ord <- order(years)
  tibble::tibble(
    Tahun    = years[ord],
    Populasi = pops[ord]
  )
}

#' Interpolate Population Vector to Match Projection Years
#'
#' Menginterpolasi (dan ekstrapolasi linear) vektor populasi agar sesuai
#' dengan rentang tahun proyeksi. Jika tahun berada di luar rentang data,
#' ekstrapolasi linear menggunakan 2 titik terdekat.
#'
#' @param pop_df Tibble hasil `load_population_projection()`.
#' @param target_years Numeric vector. Tahun proyeksi yang diinginkan.
#'
#' @return Numeric vector sepanjang `length(target_years)` dengan nilai
#'   populasi hasil interpolasi.
#'
#' @export
interpolate_population <- function(pop_df, target_years) {
  if (is.null(pop_df) || nrow(pop_df) == 0) {
    stop("[interpolate_population] pop_df kosong.")
  }
  if (anyDuplicated(pop_df$Tahun) || any(!is.finite(pop_df$Tahun)) ||
      any(!is.finite(pop_df$Populasi) | pop_df$Populasi <= 0))
    stop("Periksa tahun dan jumlah penduduk sebelum interpolasi.")
  
  pop_df <- pop_df[order(pop_df$Tahun), ]
  
  # Jika hanya 1 titik, anggap populasi konstan
  if (nrow(pop_df) == 1) {
    return(rep(pop_df$Populasi[1], length(target_years)))
  }
  
  # Interpolasi linear; ekstrapolasi otomatis dengan rule = 2
  # (batas kiri/kanan = titik terdekat)
  approx(
    x    = pop_df$Tahun,
    y    = pop_df$Populasi,
    xout = target_years,
    method = "linear",
    rule   = 2,
    ties   = mean
  )$y
}

#' Calculate LPC growth rate
#'
#' Calculates the Land Productivity Coefficient (LPC) growth rate for a given
#' sector and projection period, based on crop type.
#'
#' @param lpc_scenario Data frame containing LPC scenario inputs with columns:
#'   `Sector_Code`, `Start_Year`, `End_Year`, `Increment_Rate`,
#'   `Area_Implemented`, and `Crop_Type`.
#' @param sector Numeric. Sector code to be evaluated.
#' @param period_idx Numeric. Index of the current projection period.
#' @param periods_df Data frame containing `Start_Year` and `End_Year`.
#'
#' @return Numeric. LPC growth rate.
#'
#' @details
#' For annual crops, the growth rate is:
#' \deqn{growth = IncrementRate \times AreaImplemented}
#'
#' For perennial crops, the growth rate is:
#' \deqn{growth = AreaImplemented_{now} \times \sum_{k=1}^{now} IncrementRate_k}
#'
#' @examples
#' \dontrun{
#' gr <- calculate_lpc_growth_rate(lpc_scenario, 1, 1, periods_df)
#' }
#'
#' @export
calculate_lpc_growth_rate <- function(lpc_scenario, sector, period_idx, periods_df) {
  if (is.null(lpc_scenario)) return(0)
  
  sub <- lpc_scenario[
    lpc_scenario$Sector_Code == sector &
      lpc_scenario$Start_Year <= periods_df$End_Year[period_idx],
  ]
  
  if (nrow(sub) == 0) return(0)
  
  # Urutkan agar periode berurutan
  sub <- sub[order(sub$Start_Year), ]
  
  crop_type <- sub$Crop_Type[1]
  
  if (crop_type == "annual") {
    row_now <- sub[sub$Start_Year == periods_df$Start_Year[period_idx], ]
    if (nrow(row_now) == 0) return(0)
    return(row_now$Increment_Rate * row_now$Area_Implemented)
  } else if (crop_type == "perennial") {
    area_now <- sub$Area_Implemented[nrow(sub)]
    total_increment <- sum(sub$Increment_Rate)
    return(area_now * total_increment)
  } else {
    stop("Crop_Type tidak dikenal: ", crop_type)
  }
}

#' Apply IO table changes for a specific period
#'
#' Modifies cells in the full IO table according to user-defined scenario
#' changes for the given projection period.
#'
#' @param full_io_table Numeric matrix. Complete Input-Output table.
#' @param io_changes Data frame with columns `Start_Year`, `End_Year`,
#'   `Row_Code`, `Col_Code`, and `Change_Pct`. Can be `NULL` if no changes.
#' @param period_start Numeric. Start year of the period.
#' @param period_end Numeric. End year of the period.
#'
#' @return Numeric matrix. Updated full IO table.
#'
#' @examples
#' \dontrun{
#' new_io <- apply_io_changes(full_io_table, io_changes, 2024, 2029)
#' }
#'
#' @export
apply_io_changes <- function(full_io_table, io_changes, period_start, period_end) {
  if (is.null(io_changes)) return(full_io_table)
  
  changes_period <- io_changes[
    io_changes$Start_Year == period_start &
      io_changes$End_Year == period_end,
  ]
  
  if (nrow(changes_period) == 0) return(full_io_table)
  
  for (i in seq_len(nrow(changes_period))) {
    r <- changes_period$Row_Code[i]
    c <- changes_period$Col_Code[i]
    pct <- changes_period$Change_Pct[i]
    full_io_table[r, c] <- full_io_table[r, c] * (1 + pct)
  }
  
  return(full_io_table)
}

#' Recalculate Leontief inverse after IO changes
#'
#' Recalculates the Leontief inverse matrix using the current full IO table
#' and sector output.
#'
#' @param full_io_table Numeric matrix. Complete IO table.
#' @param sector_idx Integer vector. Row/column indices of sectors.
#' @param output_total Numeric vector. Total output per sector.
#'
#' @return Numeric matrix. New Leontief inverse.
#'
#' @examples
#' \dontrun{
#' L <- recalculate_leontief(full_io_table, sector_idx, output_baseline)
#' }
#'
#' @export
recalculate_leontief <- function(full_io_table, sector_idx, output_total) {
  intermediate <- full_io_table[sector_idx, sector_idx, drop = FALSE]
  A <- sweep(intermediate, 2, output_total, "/")
  A[!is.finite(A)] <- 0
  I <- diag(nrow(A))
  L <- solve(I - A)
  return(L)
}

#' Get intensity for a sector and period
#'
#' Returns the implementation intensity for a given sector in a specific
#' projection period. If no intensity table is provided, returns 1 (100%).
#'
#' @param intensity_table Data frame with columns `Sector_Code`,
#'   `Start_Year`, `End_Year`, and `Intensity`. Can be `NULL`.
#' @param sector Numeric. Sector code.
#' @param period_start Numeric. Start year of the period.
#' @param period_end Numeric. End year of the period.
#'
#' @return Numeric. Intensity value (0–1).
#'
#' @examples
#' \dontrun{
#' inten <- get_intensity(intensity_table, 1, 2024, 2029)
#' }
#'
#' @export
get_intensity <- function(intensity_table, sector, period_start, period_end) {
  if (is.null(intensity_table)) return(1.0)
  
  row <- intensity_table[
    intensity_table$Sector_Code == sector &
      intensity_table$Start_Year == period_start &
      intensity_table$End_Year == period_end,
  ]
  
  if (nrow(row) == 0) return(1.0)
  return(row$Intensity[1])
}

projection_groups <- function(output, fd, z, land, lpc, rates, constrained, unconstrained, sectors,
                              allocation, areas, labour, surplus) {
  n <- length(output)
  if (nrow(allocation) != n || ncol(allocation) != nrow(areas) || any(!is.finite(allocation)) ||
      any(allocation < 0 | allocation > 1) || any(abs(colSums(allocation) - 1) > 1e-6))
    stop("Periksa dimensi dan proporsi alokasi lahan.")
  for (tbl in list(labour, surplus)) {
    if (nrow(tbl) != n || (!is.null(tbl$SECTOR) && !identical(as.character(tbl$SECTOR), sectors)))
      stop("Urutan sektor pengganda berbeda dari tabel deskriptif.")
  }
  if (anyNA(sectors) || any(!nzchar(trimws(sectors))) || anyDuplicated(trimws(sectors)) ||
      any(!is.finite(c(output, fd, z))) || any(output < 0)) {
    stop("Periksa nama sektor, output, permintaan akhir dan transaksi tahun dasar.")
  }
  active <- which(output > 0)
  if (!length(active) || any(output == 0 & (rowSums(abs(z)) + colSums(abs(z)) + abs(fd)) > 0))
    stop("Periksa sektor tanpa output yang masih memiliki transaksi.")
  if (is.null(constrained) && is.null(unconstrained)) {
    constrained <- as.integer(land > 0 & lpc > 0)
    unconstrained <- 1 - constrained
  }
  if (length(constrained) != n || length(unconstrained) != n ||
      !all(c(constrained, unconstrained) %in% 0:1) || any(constrained + unconstrained != 1))
    stop("Periksa status berbasis lahan untuk setiap sektor.")
  co <- which(constrained[active] == 1)
  nc <- which(unconstrained[active] == 1)
  id <- active[co]
  if (any(!is.finite(c(land[id], lpc[id]))) || any(land[id] <= 0 | lpc[id] <= 0))
    stop("Sektor aktif berbasis lahan memerlukan luas dan LPC positif pada tahun dasar.")
  rates <- as.numeric(unlist(rates))
  if (length(rates) != n || any(!is.finite(rates[active])) || any(rates[active] < -1))
    stop("Periksa laju pertumbuhan. Isi satu nilai per sektor aktif dalam urutan tabel, minimal -100%.")
  list(active = active, co = co, nc = nc, rates = rates[active])
}

# Fixed land output makes final demand a residual. Keep its sign even when supply falls short.
projection_balance <- function(A, x, nc, demand, year) {
  intermediate <- drop(A %*% x)
  fd <- x - intermediate
  if (any(!is.finite(c(x, intermediate, fd, demand))) || any(x < 0))
    stop("Output negatif atau hasil tidak valid pada tahun ", year)
  tol <- sqrt(.Machine$double.eps) * pmax(abs(x), abs(intermediate), abs(fd))
  if (any(abs(fd[nc] - demand) > tol[nc]))
    stop("Permintaan akhir tidak konsisten dengan persamaan I-O pada tahun ", year)
  list(fd = fd, intermediate = intermediate, gap = ifelse(fd < -tol, -fd, 0))
}

check_projection_results <- function(rows, has_population) {
  data <- do.call(rbind, rows)
  required <- names(data)[vapply(data, is.numeric, logical(1))]
  if (!has_population) required <- setdiff(required, c("POPULATION", "GDP_PER_CAPITA", "INCOME_PER_CAPITA"))
  if (any(!is.finite(as.matrix(data[required])))) stop("Indikator proyeksi tidak valid. Periksa data input.")
  data
}

labour_diagnostic <- function(data) {
  data |>
    dplyr::group_by(YEAR) |>
    dplyr::summarise(Kebutuhan = sum(LABOUR), Penduduk = dplyr::first(POPULATION),
                     Rasio_Persen = 100 * Kebutuhan / Penduduk, .groups = "drop")
}

#' Run Projection Scenario (Supply-Constrained Mixed Input-Output Model)
#'
#' Accepts any free combination of BAU scenario, Assumption 1, Assumption 2,
#' and Assumption 3. All scenario parameters are optional. The function will
#' automatically enable the appropriate logic based on which parameters are
#' not NULL.
#'
#' Supported combinations:
#' \enumerate{
#'   \item BAU only                              (area_bau, lpc=NULL,  io=NULL)
#'   \item BAU + A1                              (area_sc,  lpc=NULL,  io=NULL)
#'   \item BAU + A1 + A2                         (area_sc,  lpc=...,  io=NULL)
#'   \item BAU + A1 + A3                         (area_sc,  lpc=NULL,  io=...)
#'   \item BAU + A2                              (area_bau, lpc=...,  io=NULL)
#'   \item BAU + A2 + A3                         (area_bau, lpc=...,  io=...)
#'   \item BAU + A3                              (area_bau, lpc=NULL,  io=...)
#' }
#'
#' @param gdp_baseline Data frame. Baseline GDP table.
#' @param income_multiplier,labour_multiplier,SUB_multiplier,output_multiplier,linkage_table
#'   Data frame. Baseline multiplier & linkage tables.
#' @param leontief_matrix Numeric matrix. Baseline Leontief inverse (unused).
#' @param full_io_table Numeric matrix. Complete Z matrix.
#' @param sector_idx Integer vector. Sector indices in the full IO table.
#' @param P_baseline Numeric matrix. Baseline land proportion [n_sector x n_cover].
#' @param area_matrix_bau Numeric matrix. BAU land area [n_cover x n_year].
#' @param growth_rate Numeric vector. Baseline final demand growth rate.
#' @param constrained,unconstrained Integer vector. Co/nc indicator flags.
#'
#' @param P_scenario Numeric matrix or NULL. Scenario land proportion (Assumption 1).
#' @param area_matrix_scenario Numeric matrix or NULL. Scenario land area (Assumption 1).
#' @param lpc_scenario Data frame or NULL. New LPC targets (Assumption 2).
#' @param lpc_target_year Integer or NULL. LPC target year (Assumption 2). Default: last year.
#' @param io_changes Data frame or NULL. Scenario ΔZ & ΔX (Assumption 3).
#' @param growth_rate_scenario Numeric vector or NULL. Growth rate override.
#' @param pop_projection Data frame atau NULL. Proyeksi penduduk dengan kolom
#'   `Tahun` dan `Populasi`. Jika NULL, kolom Pendapatan/PDRB per Kapita akan
#'   bernilai NA. (Opsional)
#'
#' @return Tibble of projection results per (year x sector) with columns:
#'   YEAR, SECTOR, LAND_REQUIREMENT, LPC, LPC_GROWTH_RATE, FD, OUTPUT,
#'   GDP, INCOME, LABOUR, SURPLUS, ITBL, ITFL (end/active condition values).
#'   Diagnostic attributes, including `linkage_compare`: a data frame per sector
#'   containing SECTOR, ITBL_BEFORE, ITBL_AFTER, DELTA_ITBL, ITFL_BEFORE,
#'   ITFL_AFTER, DELTA_ITFL. Without Assumption 3, BEFORE values equal AFTER values.
#'
#' @export
align_lpc_scenario <- function(lpc_scenario, lpc_col, gdp_baseline, idx_valid) {
  norm_key <- function(x) tolower(trimws(as.character(x)))
  
  lpc_vals <- as.numeric(lpc_col)
  base_sectors <- as.character(unlist(gdp_baseline$SECTOR))
  base_keys    <- norm_key(base_sectors)
  valid_keys   <- base_keys[idx_valid]
  
  sc_cols_norm <- norm_key(colnames(lpc_scenario))
  name_candidates <- norm_key(c(
    "NAMA SEKTOR EKONOMI", "Sektor", "SECTOR", "Nama_Sektor", "Nama Sektor"
  ))
  code_candidates <- norm_key(c(
    "NO", "ID", "Sector_Code", "Kode_Sektor"
  ))
  
  name_col_idx <- which(sc_cols_norm %in% name_candidates)
  code_col_idx <- which(sc_cols_norm %in% code_candidates)
  
  if (length(name_col_idx) > 0) {
    name_col <- colnames(lpc_scenario)[name_col_idx[1]]
    raw_names <- lpc_scenario[[name_col]]
    missing_nm <- is.na(raw_names) | !nzchar(trimws(as.character(raw_names)))
    if (any(missing_nm)) {
      stop(sprintf(
        "Asumsi 2 (LPC): ditemukan %d baris dengan nama sektor kosong pada kolom '%s'. Lengkapi semua nama sektor agar sesuai dengan data baseline.",
        sum(missing_nm), name_col
      ))
    }
    
    sc_keys <- norm_key(raw_names)
    if (any(duplicated(sc_keys))) {
      dup_nm <- unique(as.character(raw_names)[duplicated(sc_keys)])
      stop(sprintf(
        "Asumsi 2 (LPC): ditemukan nama sektor duplikat pada kolom '%s' (%s). Pastikan setiap sektor hanya tercantum satu kali.",
        name_col, paste(dup_nm, collapse = ", ")
      ))
    }
    if (any(duplicated(base_keys))) {
      stop("Asumsi 2 (LPC): daftar sektor pada data baseline mengandung nama duplikat sehingga pencocokan sektor ambigu.")
    }
    
    unknown_nm <- as.character(raw_names)[!(sc_keys %in% base_keys)]
    if (length(unknown_nm) > 0) {
      stop(sprintf(
        "Asumsi 2 (LPC): nama sektor berikut pada kolom '%s' tidak ditemukan di data baseline (%s). Pastikan nama sektor sesuai dengan template Asumsi 2.",
        name_col, paste(unique(unknown_nm), collapse = ", ")
      ))
    }
    
    missing_valid <- base_sectors[idx_valid][!(valid_keys %in% sc_keys)]
    if (length(missing_valid) > 0) {
      stop(sprintf(
        "Asumsi 2 (LPC): sektor aktif baseline berikut belum tersedia pada file Asumsi 2 (%s).",
        paste(missing_valid, collapse = ", ")
      ))
    }
    
    match_idx <- match(valid_keys, sc_keys)
    return(lpc_vals[match_idx])
  }
  
  if (length(code_col_idx) > 0) {
    code_col <- colnames(lpc_scenario)[code_col_idx[1]]
    raw_codes <- lpc_scenario[[code_col]]
    num_codes <- suppressWarnings(as.numeric(raw_codes))
    invalid_code <- is.na(num_codes) | !is.finite(num_codes) | (num_codes != floor(num_codes))
    if (any(invalid_code)) {
      stop(sprintf(
        "Asumsi 2 (LPC): ditemukan %d kode sektor kosong atau bukan bilangan bulat pada kolom '%s'.",
        sum(invalid_code), code_col
      ))
    }
    
    int_codes <- as.integer(num_codes)
    if (any(duplicated(int_codes))) {
      dup_codes <- unique(int_codes[duplicated(int_codes)])
      stop(sprintf(
        "Asumsi 2 (LPC): ditemukan kode sektor duplikat pada kolom '%s' (%s).",
        code_col, paste(dup_codes, collapse = ", ")
      ))
    }
    
    valid_range <- seq_len(nrow(gdp_baseline))
    unknown_codes <- int_codes[!(int_codes %in% valid_range)]
    if (length(unknown_codes) > 0) {
      stop(sprintf(
        "Asumsi 2 (LPC): kode sektor berikut pada kolom '%s' di luar rentang baseline 1..%d (%s).",
        code_col, nrow(gdp_baseline), paste(unique(unknown_codes), collapse = ", ")
      ))
    }
    
    missing_codes <- idx_valid[!(idx_valid %in% int_codes)]
    if (length(missing_codes) > 0) {
      stop(sprintf(
        "Asumsi 2 (LPC): kode sektor aktif baseline berikut belum tersedia pada file Asumsi 2 (%s).",
        paste(missing_codes, collapse = ", ")
      ))
    }
    
    match_idx <- match(idx_valid, int_codes)
    return(lpc_vals[match_idx])
  }
  
  stop("Asumsi 2 (LPC): tidak ditemukan kolom identitas sektor (seperti 'NAMA SEKTOR EKONOMI', 'Sektor', 'SECTOR', 'NO', atau 'ID'). Gunakan template Asumsi 2 agar urutan sektor dapat dicocokkan dengan tepat.")
}

run_projection_scenario_bau <- function(
    # --- Required baseline ---
  gdp_baseline,
  income_multiplier,
  labour_multiplier,
  SUB_multiplier,
  output_multiplier,
  linkage_table,
  leontief_matrix,
  full_io_table,
  sector_idx,
  P_baseline,
  area_matrix_bau,
  growth_rate,
  constrained     = NULL,
  unconstrained   = NULL,
  
  # --- Assumption 1: Land Use Change ---
  P_scenario           = NULL,
  area_matrix_scenario = NULL,
  
  # --- Assumption 2: Productivity Improvement ---
  lpc_scenario    = NULL,
  lpc_target_year = NULL,
  
  # --- Assumption 3: Downstreaming (Hilirisasi) ---
  io_changes = NULL,
  
  # --- Optional override ---
  growth_rate_scenario = NULL,
  
  # --- Population Projection ---
  pop_projection = NULL
) {
  
  # ==========================================================================
  # 0. ACTIVE SCENARIO LOG (for debugging & Shiny)
  # ==========================================================================
  use_a1 <- !is.null(area_matrix_scenario)
  use_a2 <- !is.null(lpc_scenario) && nrow(lpc_scenario) > 0
  use_a3 <- !is.null(io_changes)   && nrow(io_changes)   > 0
  
  active_assumptions <- c(
    if (use_a1) "A1",
    if (use_a2) "A2",
    if (use_a3) "A3"
  )
  if (length(active_assumptions) == 0) active_assumptions <- "BAU"
  
  message(sprintf("[run_projection] Active assumptions: %s",
                  paste(active_assumptions, collapse = " + ")))
  
  # ==========================================================================
  # 1. BASELINE DIMENSION & VECTOR PREPARATION
  # ==========================================================================
  
  # ---- Area matrix: use scenario if available, fallback to BAU ----
  area_matrix <- if (use_a1) area_matrix_scenario else area_matrix_bau
  
  years <- as.numeric(colnames(area_matrix))
  if (!length(years) || any(!is.finite(years)) || is.unsorted(years, strictly = TRUE) ||
      any(!is.finite(area_matrix)) || any(area_matrix < 0)) stop("Periksa urutan tahun dan luas tutupan lahan.")
  t_max <- length(years)
  initial_year <- getOption("initial_year", years[1])
  
  # ---- Interpolasi populasi ke rentang tahun proyeksi ----
  pop_vector <- NULL
  has_population <- !is.null(pop_projection) && 
    is.data.frame(pop_projection) && 
    nrow(pop_projection) > 0
  
  if (has_population) {
    pop_vector <- interpolate_population(pop_projection, years)
    if (all(is.finite(pop_vector) & pop_vector > 0)) {
      message(sprintf(
        "[run_projection] Population projection loaded: %d years, %.0f → %.0f",
        t_max, pop_vector[1], pop_vector[t_max]
      ))
    } else {
      stop("Jumlah penduduk harus positif dan tersedia untuk setiap tahun.")
    }
  } else {
    message("[run_projection] No population projection provided; per-capita indicators will be NA.")
  }
  
  # ---- P matrix: use scenario if available, fallback to baseline ----
  P <- if (!is.null(P_scenario)) P_scenario else P_baseline
  
  # ---- Vector extraction ----
  sektor_names <- as.character(unlist(gdp_baseline$SECTOR))
  Y_0    <- as.numeric(unlist(gdp_baseline$FD));      names(Y_0)    <- sektor_names
  x_0    <- as.numeric(unlist(gdp_baseline$OUTPUT));  names(x_0)    <- sektor_names
  v_0    <- as.numeric(unlist(gdp_baseline$GDP));     names(v_0)    <- sektor_names
  Land_0 <- as.numeric(unlist(gdp_baseline$Land_Requirement))
  LPC_0  <- as.numeric(unlist(gdp_baseline$LPC))
  
  # ---- Z matrix ----
  Z <- as.matrix(full_io_table); storage.mode(Z) <- "numeric"
  rownames(Z) <- colnames(Z) <- sektor_names
  
  # ---- Filter dummy sectors ----
  rates <- if (is.null(growth_rate_scenario)) growth_rate else growth_rate_scenario
  groups <- projection_groups(x_0, Y_0, Z, Land_0, LPC_0, rates, constrained, unconstrained,
                              sektor_names, P, area_matrix, labour_multiplier, SUB_multiplier)
  idx_valid <- groups$active
  Z            <- Z[idx_valid, idx_valid, drop = FALSE]
  x_0          <- x_0[idx_valid]
  Y_0          <- Y_0[idx_valid]
  v_0          <- v_0[idx_valid]
  Land_0       <- Land_0[idx_valid]
  LPC_0        <- LPC_0[idx_valid]
  sektor_names <- sektor_names[idx_valid]
  n            <- length(idx_valid)
  
  # ---- Primary input coefficients ----
  v_c   <- as.numeric(unlist(gdp_baseline$GDP_PROP))[idx_valid]
  w_c   <- as.numeric(unlist(labour_multiplier$Labour_Compensation))[idx_valid] / x_0
  l_c   <- as.numeric(unlist(labour_multiplier$Labour))[idx_valid] / x_0
  sub_c <- as.numeric(unlist(SUB_multiplier$Surplus))[idx_valid] / x_0
  
  # Nominal vectors for RAS
  labour_nominal <- as.numeric(unlist(labour_multiplier$Labour))[idx_valid]
  wage_nominal   <- as.numeric(unlist(labour_multiplier$Labour_Compensation))[idx_valid]
  
  # ---- Growth rate: override if provided ----
  gr_vec <- groups$rates
  idx_co <- groups$co
  idx_nc <- groups$nc
  p_0_co <- as.numeric(LPC_0[idx_co])
  m      <- length(idx_co)
  
  # ==========================================================================
  # 3. BASELINE LEONTIEF MATRIX & "BEFORE" LINKAGE FORMULATION
  # ==========================================================================
  A_full <- sweep(Z, 2, x_0, "/")
  M_full <- diag(n) - A_full
  B_full <- solve(M_full)
  
  # "Before" linkage: from baseline Leontief inverse (A = Z / x_0, same basis
  # as the RAS starting point, so the before-vs-after comparison is apples-to-apples)
  link_before <- compute_linkage_index(B_full, sektor_names)
  ITBL_vector <- link_before$itbl
  ITFL_vector <- link_before$itfl
  
  # ==========================================================================
  # 4. ASSUMPTION 3: IO SYSTEM OVERRIDE VIA RAS
  # ==========================================================================
  sc_io_system <- NULL
  
  if (use_a3) {
    message("[run_projection] Running RAS balancing (Assumption 3)...")
    
    # Diagnostics: sector name mismatches / From-To sectors with zero values
    check_io_changes(io_changes, sektor_names, Z)
    
    sc_io_system <- process_sc_ras_system(
      df_input     = io_changes,
      Z_base       = Z,
      X_base       = x_0,
      Labour_base  = labour_nominal,
      Wage_base    = wage_nominal,
      sektor_names = sektor_names
    )
    
    message(sprintf("  ✓ RAS iterations=%d, max diff=%.3e",
                    sc_io_system$ras_iterations, sc_io_system$ras_diff))
    
    # ==========================================================
    # GUARD: Cek apakah RAS gagal konvergen / menghasilkan NaN
    # ==========================================================
    is_ras_failed <- is.na(sc_io_system$ras_diff) || 
      !is.finite(sc_io_system$ras_diff) || 
      sc_io_system$ras_diff > 1e3
    
    if (is_ras_failed) {
      warning(
        "\n[RAS GAGAL] Target Output (ΔX) atau Transaksi (ΔZ) di file Asumsi 3 terlalu besar ",
        "dibandingkan baseline (max diff = ", sc_io_system$ras_diff, "). ",
        "Mengabaikan Asumsi 3 dan menggunakan tabel I-O baseline."
      )
      
      # Fallback: Jangan pakai hasil RAS, kembalikan ke baseline
      use_a3 <- FALSE
      active_assumptions <- setdiff(active_assumptions, "A3")
      
      L_new <- NULL
      link_after <- link_before
      
      A_full      <- sweep(Z, 2, x_0, "/")
      M_full      <- diag(n) - A_full
      B_full      <- solve(M_full)
      # v_c, w_c, l_c, Y_0, x_0, ITBL, ITFL dibiarkan menggunakan nilai baseline
      
    } else {
      # Jika RAS berhasil, lanjutkan seperti biasa
      L_new <- sc_io_system$L_new
      if (is.null(L_new)) L_new <- solve(diag(n) - sc_io_system$A_new)
      
      link_after <- compute_linkage_index(L_new, sektor_names)
      
      A_full      <- sc_io_system$A_new
      M_full      <- diag(n) - A_full
      B_full      <- L_new
      v_c         <- sc_io_system$v_c_new
      w_c         <- sc_io_system$w_c_new
      l_c         <- sc_io_system$l_c_new
      Y_0         <- sc_io_system$Y_new
      x_0         <- sc_io_system$X_new
      ITBL_vector <- link_after$itbl
      ITFL_vector <- link_after$itfl
      
      d_itbl <- max(abs(link_after$itbl - link_before$itbl), na.rm = TRUE)
      d_itfl <- max(abs(link_after$itfl - link_before$itfl), na.rm = TRUE)
      message(sprintf("  ✓ max|dITBL|=%.4g, max|dITFL|=%.4g", d_itbl, d_itfl))
    }
    
    if (max(d_itbl, d_itfl) < 1e-8) {
      warning(
        "Assumption 3 is active but ITBL/ITFL did not change. Check: ",
        "(1) sector names in io_changes exactly match baseline sectors, ",
        "(2) the delta Z column contains values > 0.",
        call. = FALSE
      )
    }
  }
  
  # ==========================================================================
  # 5. SUB-PARTITION (AFTER A3 OVERRIDE)
  # ==========================================================================
  M_nc_co     <- M_full[idx_nc, idx_co, drop = FALSE]
  M_nc_nc     <- M_full[idx_nc, idx_nc, drop = FALSE]
  M_nc_nc_inv <- solve(M_nc_nc)
  
  P_sub <- as.matrix(P[idx_valid[idx_co], , drop = FALSE])
  storage.mode(P_sub) <- "numeric"
  
  # ==========================================================================
  # 6. ASSUMPTION 2: PREPARE LPC TARGET & TARGET YEAR
  # ==========================================================================
  p_0_co_target <- p_0_co
  target_year   <- if (!is.null(lpc_target_year)) lpc_target_year else max(years)
  
  if (use_a2) {
    message("[run_projection] Preparing LPC target (Assumption 2)...")
    
    # Flexible LPC column name detection
    lpc_col <- NULL
    candidates <- c(
      "LPC SKENARIO 2 (Rp Juta/Ha)",
      "LPC_S2", "LPC", "LPC_Scenario", "LPC Scenario"
    )
    for (cand in candidates) {
      if (cand %in% colnames(lpc_scenario)) {
        lpc_col <- lpc_scenario[[cand]]
        break
      }
    }
    
    if (is.null(lpc_col)) {
      warning("LPC column not found in lpc_scenario. Assumption 2 ignored.")
      use_a2 <- FALSE
      active_assumptions <- setdiff(active_assumptions, "A2")
    } else {
      lpc_new <- align_lpc_scenario(lpc_scenario, lpc_col, gdp_baseline, idx_valid)
      
      if (use_a2) {
        lpc_new[is.na(lpc_new)] <- 0
        
        # Fallback: if zero, use baseline (do not collapse)
        zero_mask <- lpc_new == 0
        lpc_new[zero_mask] <- LPC_0[zero_mask]
        
        p_0_co_target <- as.numeric(lpc_new[idx_co])
        
        message(sprintf("  ✓ LPC target prepared for %d co sectors (interpolation %d → %d)",
                        length(p_0_co_target), initial_year, target_year))
      }
    }
  }
  
  # ==========================================================================
  # 7. PROJECTION ITERATION
  Y_out <- matrix(0, nrow = t_max, ncol = n)
  # ==========================================================================
  intermediate_out <- gap_out <- matrix(0, nrow = t_max, ncol = n)
  x_out             <- matrix(0, nrow = t_max, ncol = n)
  PDRB_sektoral     <- matrix(0, nrow = t_max, ncol = n)
  Inc_sektoral      <- matrix(0, nrow = t_max, ncol = n)
  Lab_sektoral      <- matrix(0, nrow = t_max, ncol = n)
  SUB_sektoral      <- matrix(0, nrow = t_max, ncol = n)
  L_co_matrix       <- matrix(0, nrow = t_max, ncol = m)
  LPC_growth_matrix <- matrix(0, nrow = t_max, ncol = m)
  LPC_t_matrix      <- matrix(0, nrow = t_max, ncol = m)
  
  for (k in seq_len(t_max)) {
    yr            <- years[k]
    selisih_tahun <- yr - initial_year
    
    # --- A. Final demand for nc sectors ---
    Y_nc_t <- Y_0[idx_nc] * ((1 + gr_vec[idx_nc]) ^ selisih_tahun)
    
    # --- B. Dynamic LPC for A2, static otherwise ---
    if (use_a2 && yr > initial_year) {
      if (yr >= target_year) {
        p_0_co_t <- p_0_co_target
      } else {
        prop     <- (yr - initial_year) / (target_year - initial_year)
        p_0_co_t <- p_0_co + prop * (p_0_co_target - p_0_co)
      }
      lpc_gr_vec <- (p_0_co_t / p_0_co) - 1
    } else {
      p_0_co_t   <- p_0_co
      lpc_gr_vec <- rep(0, m)
    }
    
    # --- C. Output of co sectors constrained by land ---
    luas_tutupan_t <- as.numeric(unlist(area_matrix[, k]))
    L_co_t         <- as.vector(P_sub %*% luas_tutupan_t)
    x_co_t         <- matrix(L_co_t * p_0_co_t, ncol = 1)
    
    # --- D. Mixed IO solve ---
    rhs    <- Y_nc_t - (M_nc_co %*% x_co_t)
    x_nc_t <- M_nc_nc_inv %*% rhs
    
    # --- E. Output reconstruction ---
    x_t         <- numeric(n)
    x_t[idx_co] <- as.vector(x_co_t)
    x_t[idx_nc] <- as.vector(x_nc_t)
    balance <- projection_balance(A_full, x_t, idx_nc, Y_nc_t, yr)
    Y_out[k, ] <- balance$fd
    intermediate_out[k, ] <- balance$intermediate
    gap_out[k, ] <- balance$gap
    # --- F. Multi-indicator ---
    PDRB_sektoral[k, ]     <- v_c * x_t
    Inc_sektoral[k, ]      <- w_c * x_t
    Lab_sektoral[k, ]      <- l_c * x_t
    SUB_sektoral[k, ]      <- sub_c * x_t
    x_out[k, ]             <- x_t
    L_co_matrix[k, ]       <- L_co_t
    LPC_growth_matrix[k, ] <- lpc_gr_vec
    LPC_t_matrix[k, ]      <- p_0_co_t
  }
  
  # ==========================================================================
  # 8. RESULT RECAPITULATION
  # ==========================================================================
  results_list <- list()
  
  for (k in seq_len(t_max)) {
    yr <- years[k]
    
    land_req_t         <- numeric(n)
    land_req_t[idx_co] <- L_co_matrix[k, ]
    
    lpc_growth_t         <- numeric(n)
    lpc_growth_t[idx_co] <- LPC_growth_matrix[k, ]
    
    lpc_t         <- numeric(n)
    lpc_t[idx_co] <- LPC_t_matrix[k, ]
    
    # ---- Total makroekonomi per tahun ----
    total_pdrb   <- sum(PDRB_sektoral[k, ], na.rm = TRUE)
    total_inc_tk <- sum(Inc_sektoral[k, ],  na.rm = TRUE)
    
    # ---- Indikator per kapita ----
    pop_k <- if (has_population) pop_vector[k] else NA_real_
    
    pdrb_per_kapita <- if (!is.na(pop_k) && pop_k > 0) total_pdrb   / pop_k else NA_real_
    inc_per_kapita  <- if (!is.na(pop_k) && pop_k > 0) total_inc_tk / pop_k else NA_real_
    
    results_list[[as.character(yr)]] <- tibble::tibble(
      YEAR                           = yr,
      SECTOR                         = sektor_names,
      LAND_REQUIREMENT               = land_req_t,
      LPC                            = lpc_t,
      LPC_GROWTH_RATE                = lpc_growth_t,
      FD                             = Y_out[k, ],
      OUTPUT                         = x_out[k, ],
      GDP                            = PDRB_sektoral[k, ],
      INCOME                         = Inc_sektoral[k, ],
      LABOUR                         = Lab_sektoral[k, ],
      SURPLUS                        = SUB_sektoral[k, ],
      ITBL                           = as.numeric(ITBL_vector),
      ITFL                           = as.numeric(ITFL_vector),
      # ---- per-kapita untuk sektor terkait ----
      POPULATION                     = pop_k,
      GDP_PER_CAPITA                 = pdrb_per_kapita,
      INCOME_PER_CAPITA              = inc_per_kapita,
      INTERMEDIATE_DEMAND            = intermediate_out[k, ],
      SUPPLY_GAP                     = gap_out[k, ]
    )
  }
  
  final_result <- check_projection_results(results_list, has_population)
  
  # ==========================================================================
  # 9. LINKAGE COMPARISON BEFORE vs AFTER (ITBL & ITFL)
  # ==========================================================================
  linkage_compare <- data.frame(
    SECTOR      = sektor_names,
    ITBL_BEFORE = as.numeric(link_before$itbl),
    ITBL_AFTER  = as.numeric(ITBL_vector),
    ITFL_BEFORE = as.numeric(link_before$itfl),
    ITFL_AFTER  = as.numeric(ITFL_vector),
    stringsAsFactors = FALSE
  )
  linkage_compare$DELTA_ITBL <- linkage_compare$ITBL_AFTER - linkage_compare$ITBL_BEFORE
  linkage_compare$DELTA_ITFL <- linkage_compare$ITFL_AFTER - linkage_compare$ITFL_BEFORE
  linkage_compare <- linkage_compare[, c(
    "SECTOR",
    "ITBL_BEFORE", "ITBL_AFTER", "DELTA_ITBL",
    "ITFL_BEFORE", "ITFL_AFTER", "DELTA_ITFL"
  )]
  
  # ==========================================================================
  # 10. METADATA (for Shiny / debugging)
  # ==========================================================================
  attr(final_result, "active_assumptions") <- active_assumptions
  attr(final_result, "use_a1") <- use_a1
  attr(final_result, "use_a2") <- use_a2
  attr(final_result, "use_a3") <- use_a3
  attr(final_result, "ras_iterations") <- if (!is.null(sc_io_system)) sc_io_system$ras_iterations else NA
  attr(final_result, "ras_diff")       <- if (!is.null(sc_io_system)) sc_io_system$ras_diff       else NA
  attr(final_result, "linkage_compare")  <- linkage_compare
  # Preserved so that older code using these attributes continues to work
  attr(final_result, "backward_linkage") <- as.numeric(ITBL_vector)
  attr(final_result, "forward_linkage")  <- as.numeric(ITFL_vector)
  attr(final_result, "sector_names")     <- sektor_names
  attr(final_result, "years")            <- years
  attr(final_result, "has_population")   <- has_population
  attr(final_result, "pop_vector")       <- pop_vector
  
  return(final_result)
}


#' Indeks keterkaitan total (Rasmussen) dari matriks invers Leontief
#'
#' ITBL_j = n * sum_i(L_ij) / sum(L)   (backward, per kolom)
#' ITFL_i = n * sum_j(L_ij) / sum(L)   (forward,  per baris)
#'
#' Dipakai untuk kondisi "sebelum" (invers Leontief baseline) dan "sesudah"
#' (L_new hasil RAS) supaya definisinya identik.
#'
#' @param L Matriks invers Leontief [n x n].
#' @param sector_names Vektor nama sektor (opsional).
#' @return List berisi `itbl` dan `itfl` (vektor numerik panjang n).
#' @keywords internal
#' @noRd
compute_linkage_index <- function(L, sector_names = NULL) {
  L     <- as.matrix(L)
  n     <- nrow(L)
  total <- sum(L)
  
  itbl <- as.numeric((n * colSums(L)) / total)
  itfl <- as.numeric((n * rowSums(L)) / total)
  
  if (!is.null(sector_names)) {
    names(itbl) <- sector_names
    names(itfl) <- sector_names
  }
  
  list(itbl = itbl, itfl = itfl)
}

#' Diagnostik: Cek Kecocokan Nama Sektor di io_changes vs Baseline
#'
#' @param io_changes Data frame. Isi file A3.
#' @param sektor_names Character vector. Nama sektor baseline.
#' @param Z Numeric matrix. Matriks transaksi antara baseline.
#'
#' @return Invisible NULL. Memunculkan warning jika ada masalah.
#' @export
check_io_changes <- function(io_changes, sektor_names, Z) {
  if (is.null(io_changes) || nrow(io_changes) == 0) {
    warning("[check_io_changes] io_changes kosong.")
    return(invisible(NULL))
  }
  names_df <- trimws(names(io_changes))
  find_col <- function(p) {
    h <- names_df[grep(p, names_df, ignore.case = TRUE)]
    if (length(h) == 0) NA_character_ else h[1]
  }
  col_from <- find_col("Sektor Asal|From Sector")
  col_to   <- find_col("Sektor Tujuan|To Sector")
  if (is.na(col_from) || is.na(col_to)) {
    warning("[check_io_changes] Kolom 'Sektor Asal'/'Sektor Tujuan' tidak ditemukan.")
    return(invisible(NULL))
  }
  from_vals <- unique(trimws(as.character(io_changes[[col_from]])))
  to_vals   <- unique(trimws(as.character(io_changes[[col_to]])))
  all_vals  <- unique(c(from_vals, to_vals))
  all_vals  <- all_vals[!is.na(all_vals) & all_vals != ""]
  unmatched <- setdiff(tolower(all_vals), tolower(trimws(sektor_names)))
  if (length(unmatched) > 0) {
    warning(sprintf(
      "[check_io_changes] %d nama sektor di file A3 tidak match baseline: %s",
      length(unmatched), paste(unmatched, collapse = ", ")
    ))
  }
  invisible(NULL)
}

#' Run Projection Scenario 1 + 2 + 3 (Supply-Constrained Mixed Input-Output Model)
#'
#' Accepts any free combination of BAU scenario, Assumption 1, Assumption 2,
#' and Assumption 3. All scenario parameters are optional. The function will
#' automatically enable the appropriate logic based on which parameters are
#' not NULL.
#'
#' Supported combinations:
#' \enumerate{
#'   \item BAU only                              (area_bau, lpc=NULL,  io=NULL)
#'   \item BAU + A1                              (area_sc,  lpc=NULL,  io=NULL)
#'   \item BAU + A1 + A2                         (area_sc,  lpc=...,  io=NULL)
#'   \item BAU + A1 + A3                         (area_sc,  lpc=NULL,  io=...)
#'   \item BAU + A2                              (area_bau, lpc=...,  io=NULL)
#'   \item BAU + A2 + A3                         (area_bau, lpc=...,  io=...)
#'   \item BAU + A3                              (area_bau, lpc=NULL,  io=...)
#' }
#'
#' @param gdp_baseline Data frame. Baseline GDP table.
#' @param income_multiplier,labour_multiplier,SUB_multiplier,output_multiplier,linkage_table
#'   Data frame. Baseline multiplier & linkage tables.
#' @param leontief_matrix Numeric matrix. Baseline Leontief inverse (unused).
#' @param full_io_table Numeric matrix. Complete Z matrix.
#' @param sector_idx Integer vector. Sector indices in the full IO table.
#' @param P_baseline Numeric matrix. Baseline land proportion [n_sector x n_cover].
#' @param area_matrix_bau Numeric matrix. BAU land area [n_cover x n_year].
#' @param growth_rate Numeric vector. Baseline final demand growth rate.
#' @param constrained,unconstrained Integer vector. Co/nc indicator flags.
#'
#' @param P_scenario Numeric matrix or NULL. Scenario land proportion (Assumption 1).
#' @param area_matrix_scenario Numeric matrix or NULL. Scenario land area (Assumption 1).
#' @param lpc_scenario Data frame or NULL. New LPC targets (Assumption 2).
#' @param lpc_target_year Integer or NULL. LPC target year (Assumption 2). Default: last year.
#' @param io_changes Data frame or NULL. Scenario ΔZ & ΔX (Assumption 3).
#' @param growth_rate_scenario Numeric vector or NULL. Growth rate override.
#' @param pop_projection Data frame atau NULL. Proyeksi penduduk dengan kolom
#'   `Tahun` dan `Populasi`. Jika NULL, kolom Pendapatan/PDRB per Kapita akan
#'   bernilai NA. (Opsional)
#'
#' @return Tibble of projection results per (year x sector) with columns:
#'   YEAR, SECTOR, LAND_REQUIREMENT, LPC, LPC_GROWTH_RATE, FD, OUTPUT,
#'   GDP, INCOME, LABOUR, SURPLUS, ITBL, ITFL (end/active condition values).
#'   Diagnostic attributes, including `linkage_compare`: a data frame per sector
#'   containing SECTOR, ITBL_BEFORE, ITBL_AFTER, DELTA_ITBL, ITFL_BEFORE,
#'   ITFL_AFTER, DELTA_ITFL. Without Assumption 3, BEFORE values equal AFTER values.
#'
#' @export
run_projection_scenario <- function(
    # --- Required baseline ---
  gdp_baseline,
  income_multiplier,
  labour_multiplier,
  SUB_multiplier,
  output_multiplier,
  linkage_table,
  leontief_matrix,
  full_io_table,
  sector_idx,
  P_baseline,
  area_matrix_bau,
  growth_rate,
  constrained     = NULL,
  unconstrained   = NULL,
  
  # --- Assumption 1: Land Use Change ---
  P_scenario           = NULL,
  area_matrix_scenario = NULL,
  
  # --- Assumption 2: Productivity Improvement ---
  lpc_scenario    = NULL,
  lpc_target_year = NULL,
  
  # --- Assumption 3: Downstreaming (Hilirisasi) ---
  io_changes = NULL,
  
  # --- Optional override ---
  growth_rate_scenario = NULL,
  
  # --- Population Projection ---
  pop_projection = NULL
) {
  
  # ==========================================================================
  # 0. ACTIVE SCENARIO LOG (for debugging & Shiny)
  # ==========================================================================
  use_a1 <- !is.null(area_matrix_scenario)
  use_a2 <- !is.null(lpc_scenario) && nrow(lpc_scenario) > 0
  use_a3 <- !is.null(io_changes)   && nrow(io_changes)   > 0
  
  active_assumptions <- c(
    if (use_a1) "A1",
    if (use_a2) "A2",
    if (use_a3) "A3"
  )
  if (length(active_assumptions) == 0) active_assumptions <- "BAU"
  
  message(sprintf("[run_projection] Active assumptions: %s",
                  paste(active_assumptions, collapse = " + ")))
  
  # ==========================================================================
  # 1. BASELINE DIMENSION & VECTOR PREPARATION
  # ==========================================================================
  
  # ---- Area matrix: use scenario if available, fallback to BAU ----
  area_matrix <- if (use_a1) area_matrix_scenario else area_matrix_bau
  
  years <- as.numeric(colnames(area_matrix))
  if (!length(years) || any(!is.finite(years)) || is.unsorted(years, strictly = TRUE) ||
      any(!is.finite(area_matrix)) || any(area_matrix < 0)) stop("Periksa urutan tahun dan luas tutupan lahan.")
  t_max <- length(years)
  initial_year <- getOption("initial_year", years[1])
  
  # ---- Interpolasi populasi ke rentang tahun proyeksi ----
  pop_vector <- NULL
  has_population <- !is.null(pop_projection) && 
    is.data.frame(pop_projection) && 
    nrow(pop_projection) > 0
  
  if (has_population) {
    pop_vector <- interpolate_population(pop_projection, years)
    if (all(is.finite(pop_vector) & pop_vector > 0)) {
      message(sprintf(
        "[run_projection] Population projection loaded: %d years, %.0f → %.0f",
        t_max, pop_vector[1], pop_vector[t_max]
      ))
    } else {
      stop("Jumlah penduduk harus positif dan tersedia untuk setiap tahun.")
    }
  } else {
    message("[run_projection] No population projection provided; per-capita indicators will be NA.")
  }
  
  # ---- P matrix: use scenario if available, fallback to baseline ----
  P <- if (!is.null(P_scenario)) P_scenario else P_baseline
  
  # ---- Vector extraction ----
  sektor_names <- as.character(unlist(gdp_baseline$SECTOR))
  Y_0    <- as.numeric(unlist(gdp_baseline$FD));      names(Y_0)    <- sektor_names
  x_0    <- as.numeric(unlist(gdp_baseline$OUTPUT));  names(x_0)    <- sektor_names
  v_0    <- as.numeric(unlist(gdp_baseline$GDP));     names(v_0)    <- sektor_names
  Land_0 <- as.numeric(unlist(gdp_baseline$Land_Requirement))
  LPC_0  <- as.numeric(unlist(gdp_baseline$LPC))
  
  # ---- Z matrix ----
  Z <- as.matrix(full_io_table); storage.mode(Z) <- "numeric"
  rownames(Z) <- colnames(Z) <- sektor_names
  
  # ---- Filter dummy sectors ----
  rates <- if (is.null(growth_rate_scenario)) growth_rate else growth_rate_scenario
  groups <- projection_groups(x_0, Y_0, Z, Land_0, LPC_0, rates, constrained, unconstrained,
                              sektor_names, P, area_matrix, labour_multiplier, SUB_multiplier)
  idx_valid <- groups$active
  Z            <- Z[idx_valid, idx_valid, drop = FALSE]
  x_0          <- x_0[idx_valid]
  Y_0          <- Y_0[idx_valid]
  v_0          <- v_0[idx_valid]
  Land_0       <- Land_0[idx_valid]
  LPC_0        <- LPC_0[idx_valid]
  sektor_names <- sektor_names[idx_valid]
  n            <- length(idx_valid)
  
  # ---- Primary input coefficients ----
  v_c   <- as.numeric(unlist(gdp_baseline$GDP_PROP))[idx_valid]
  w_c   <- as.numeric(unlist(labour_multiplier$Labour_Compensation))[idx_valid] / x_0
  l_c   <- as.numeric(unlist(labour_multiplier$Labour))[idx_valid] / x_0
  sub_c <- as.numeric(unlist(SUB_multiplier$Surplus))[idx_valid] / x_0
  
  # Nominal vectors for RAS
  labour_nominal <- as.numeric(unlist(labour_multiplier$Labour))[idx_valid]
  wage_nominal   <- as.numeric(unlist(labour_multiplier$Labour_Compensation))[idx_valid]
  
  # ---- Growth rate: override if provided ----
  gr_vec <- groups$rates
  idx_co <- groups$co
  idx_nc <- groups$nc
  p_0_co <- as.numeric(LPC_0[idx_co])
  m      <- length(idx_co)
  
  # ==========================================================================
  # 3. BASELINE LEONTIEF MATRIX & "BEFORE" LINKAGE FORMULATION
  # ==========================================================================
  A_full <- sweep(Z, 2, x_0, "/")
  M_full <- diag(n) - A_full
  B_full <- solve(M_full)
  
  # "Before" linkage: from baseline Leontief inverse (A = Z / x_0, same basis
  # as the RAS starting point, so the before-vs-after comparison is apples-to-apples)
  link_before <- compute_linkage_index(B_full, sektor_names)
  ITBL_vector <- link_before$itbl
  ITFL_vector <- link_before$itfl
  
  # ==========================================================================
  # 4. ASSUMPTION 3: IO SYSTEM OVERRIDE (DYNAMIC PER YEAR)
  # ==========================================================================
  sc_io_system <- NULL
  
  if (use_a3) {
    message("[run_projection] Processing Assumption 3 (re-alokasi FD → Z)...")
    
    # Diagnostics: sector name mismatches
    check_io_changes(io_changes, sektor_names, Z)
    
    sc_io_system <- process_sc_ras_system_dynamic(
      df_input     = io_changes,
      Z_base       = Z,
      X_base       = x_0,
      Labour_base  = labour_nominal,
      Wage_base    = wage_nominal,
      sektor_names = sektor_names,
      years        = years
    )
    
    # Guard: jika tidak ada A_list (tidak ada delta), matikan A3
    if (is.null(sc_io_system$A_list) || length(sc_io_system$A_list) == 0) {
      warning("[run_projection] A3 file loaded but no year columns matched. A3 ignored.")
      use_a3 <- FALSE
      active_assumptions <- setdiff(active_assumptions, "A3")
      sc_io_system <- NULL
    } else {
      message(sprintf("  ✓ A3: %d tahun berisi delta (mode=%s)",
                      length(sc_io_system$A_list), sc_io_system$mode))
    }
  }
  
  # ==========================================================================
  # 5. SUB-PARTITION (AFTER A3 OVERRIDE)
  # ==========================================================================
  P_sub <- as.matrix(P[idx_valid[idx_co], , drop = FALSE])
  storage.mode(P_sub) <- "numeric"
  
  # ==========================================================================
  # 6. ASSUMPTION 2: PREPARE LPC TARGET & TARGET YEAR
  # ==========================================================================
  p_0_co_target <- p_0_co
  target_year   <- if (!is.null(lpc_target_year)) lpc_target_year else max(years)
  
  if (use_a2) {
    message("[run_projection] Preparing LPC target (Assumption 2)...")
    
    # Flexible LPC column name detection
    lpc_col <- NULL
    candidates <- c(
      "LPC SKENARIO 2 (Rp Juta/Ha)",
      "LPC_S2", "LPC", "LPC_Scenario", "LPC Scenario"
    )
    for (cand in candidates) {
      if (cand %in% colnames(lpc_scenario)) {
        lpc_col <- lpc_scenario[[cand]]
        break
      }
    }
    
    if (is.null(lpc_col)) {
      warning("LPC column not found in lpc_scenario. Assumption 2 ignored.")
      use_a2 <- FALSE
      active_assumptions <- setdiff(active_assumptions, "A2")
    } else {
      lpc_new <- align_lpc_scenario(lpc_scenario, lpc_col, gdp_baseline, idx_valid)
      
      if (use_a2) {
        lpc_new[is.na(lpc_new)] <- 0
        
        # Fallback: if zero, use baseline (do not collapse)
        zero_mask <- lpc_new == 0
        lpc_new[zero_mask] <- LPC_0[zero_mask]
        
        p_0_co_target <- as.numeric(lpc_new[idx_co])
        
        message(sprintf("  ✓ LPC target prepared for %d co sectors (interpolation %d → %d)",
                        length(p_0_co_target), initial_year, target_year))
      }
    }
  }
  
  # ==========================================================================
  # 7. PROJECTION ITERATION (A3 handled dynamically per-year)
  # ==========================================================================
  intermediate_out <- gap_out <- matrix(0, nrow = t_max, ncol = n)
  x_out             <- matrix(0, nrow = t_max, ncol = n)
  PDRB_sektoral     <- matrix(0, nrow = t_max, ncol = n)
  Inc_sektoral      <- matrix(0, nrow = t_max, ncol = n)
  Lab_sektoral      <- matrix(0, nrow = t_max, ncol = n)
  SUB_sektoral      <- matrix(0, nrow = t_max, ncol = n)
  L_co_matrix       <- matrix(0, nrow = t_max, ncol = m)
  LPC_growth_matrix <- matrix(0, nrow = t_max, ncol = m)
  LPC_t_matrix      <- matrix(0, nrow = t_max, ncol = m)
  Y_out             <- matrix(0, nrow = t_max, ncol = n)
  ITBL_matrix       <- matrix(0, nrow = t_max, ncol = n)
  ITFL_matrix       <- matrix(0, nrow = t_max, ncol = n)
  
  for (k in seq_len(t_max)) {
    yr            <- years[k]
    yr_str        <- as.character(yr)
    selisih_tahun <- yr - initial_year
    
    # --- A. Dynamic A_t, Y_k, linkage (A3 per tahun) ---
    if (use_a3 && !is.null(sc_io_system$A_list) &&
        yr_str %in% names(sc_io_system$A_list)) {
      A_t    <- sc_io_system$A_list[[yr_str]]
      Y_k    <- sc_io_system$Y_list[[yr_str]]
      ITBL_k <- sc_io_system$ITBL_list[[yr_str]]
      ITFL_k <- sc_io_system$ITFL_list[[yr_str]]
    } else {
      A_t    <- A_full
      Y_k    <- Y_0
      ITBL_k <- ITBL_vector
      ITFL_k <- ITFL_vector
    }
    
    # Recompute dynamic mixed-IO sub-matrices from A_t
    M_t           <- diag(n) - A_t
    M_nc_co_t     <- M_t[idx_nc, idx_co, drop = FALSE]
    M_nc_nc_t     <- M_t[idx_nc, idx_nc, drop = FALSE]
    M_nc_nc_inv_t <- solve(M_nc_nc_t)
    
    # --- B. Final demand NC (A3 sudah tercermin di Y_k) ---
    Y_nc_t <- Y_k[idx_nc] * ((1 + gr_vec[idx_nc]) ^ selisih_tahun)
    
    # --- C. Dynamic LPC for A2, static otherwise ---
    if (use_a2 && yr > initial_year) {
      if (yr >= target_year) {
        p_0_co_t <- p_0_co_target
      } else {
        prop     <- (yr - initial_year) / (target_year - initial_year)
        p_0_co_t <- p_0_co + prop * (p_0_co_target - p_0_co)
      }
      lpc_gr_vec <- (p_0_co_t / p_0_co) - 1
    } else {
      p_0_co_t   <- p_0_co
      lpc_gr_vec <- rep(0, m)
    }
    
    # --- D. Output CO ---
    luas_tutupan_t <- as.numeric(unlist(area_matrix[, k]))
    L_co_t         <- as.vector(P_sub %*% luas_tutupan_t)
    x_co_t         <- matrix(L_co_t * p_0_co_t, ncol = 1)
    
    # --- E. Mixed IO solve ---
    rhs    <- Y_nc_t - (M_nc_co_t %*% x_co_t)
    x_nc_t <- M_nc_nc_inv_t %*% rhs
    
    # --- F. Rekonstruksi ---
    x_t         <- numeric(n)
    x_t[idx_co] <- as.vector(x_co_t)
    x_t[idx_nc] <- as.vector(x_nc_t)
    balance <- projection_balance(A_t, x_t, idx_nc, Y_nc_t, yr)
    Y_out[k, ] <- balance$fd
    intermediate_out[k, ] <- balance$intermediate
    gap_out[k, ] <- balance$gap
    # --- G. Indikator ---
    PDRB_sektoral[k, ]     <- v_c * x_t
    Inc_sektoral[k, ]      <- w_c * x_t
    Lab_sektoral[k, ]      <- l_c * x_t
    SUB_sektoral[k, ]      <- sub_c * x_t
    x_out[k, ]             <- x_t
    L_co_matrix[k, ]       <- L_co_t
    LPC_growth_matrix[k, ] <- lpc_gr_vec
    LPC_t_matrix[k, ]      <- p_0_co_t
    
    # --- H. Simpan Y dan linkage ---
    ITBL_matrix[k, ] <- ITBL_k
    ITFL_matrix[k, ] <- ITFL_k
  }
  
  # ==========================================================================
  # 8. RESULT RECAPITULATION
  # ==========================================================================
  results_list <- list()
  
  for (k in seq_len(t_max)) {
    yr <- years[k]
    
    land_req_t         <- numeric(n)
    land_req_t[idx_co] <- L_co_matrix[k, ]
    
    lpc_growth_t         <- numeric(n)
    lpc_growth_t[idx_co] <- LPC_growth_matrix[k, ]
    
    lpc_t         <- numeric(n)
    lpc_t[idx_co] <- LPC_t_matrix[k, ]
    
    # ---- Total makroekonomi per tahun ----
    total_pdrb   <- sum(PDRB_sektoral[k, ], na.rm = TRUE)
    total_inc_tk <- sum(Inc_sektoral[k, ],  na.rm = TRUE)
    
    # ---- Indikator per kapita ----
    pop_k <- if (has_population) pop_vector[k] else NA_real_
    
    pdrb_per_kapita <- if (!is.na(pop_k) && pop_k > 0) total_pdrb   / pop_k else NA_real_
    inc_per_kapita  <- if (!is.na(pop_k) && pop_k > 0) total_inc_tk / pop_k else NA_real_
    
    results_list[[as.character(yr)]] <- tibble::tibble(
      YEAR                           = yr,
      SECTOR                         = sektor_names,
      LAND_REQUIREMENT               = land_req_t,
      LPC                            = lpc_t,
      LPC_GROWTH_RATE                = lpc_growth_t,
      FD                             = Y_out[k, ],
      OUTPUT                         = x_out[k, ],
      GDP                            = PDRB_sektoral[k, ],
      INCOME                         = Inc_sektoral[k, ],
      LABOUR                         = Lab_sektoral[k, ],
      SURPLUS                        = SUB_sektoral[k, ],
      ITBL                           = as.numeric(ITBL_matrix[k, ]),   # <-- dinamis
      ITFL                           = as.numeric(ITFL_matrix[k, ]),   # <-- dinamis
      POPULATION                     = pop_k,
      GDP_PER_CAPITA                 = pdrb_per_kapita,
      INCOME_PER_CAPITA              = inc_per_kapita,
      INTERMEDIATE_DEMAND            = intermediate_out[k, ],
      SUPPLY_GAP                     = gap_out[k, ]
    )
  }
  
  final_result <- check_projection_results(results_list, has_population)
  
  # ==========================================================================
  # 9. LINKAGE COMPARISON BEFORE vs AFTER (ITBL & ITFL)
  # ==========================================================================
  linkage_compare <- data.frame(
    SECTOR      = sektor_names,
    ITBL_BEFORE = as.numeric(link_before$itbl),
    ITBL_AFTER  = as.numeric(ITBL_matrix[t_max, ]),
    ITFL_BEFORE = as.numeric(link_before$itfl),
    ITFL_AFTER  = as.numeric(ITFL_matrix[t_max, ]),
    stringsAsFactors = FALSE
  )
  linkage_compare$DELTA_ITBL <- linkage_compare$ITBL_AFTER - linkage_compare$ITBL_BEFORE
  linkage_compare$DELTA_ITFL <- linkage_compare$ITFL_AFTER - linkage_compare$ITFL_BEFORE
  linkage_compare <- linkage_compare[, c(
    "SECTOR",
    "ITBL_BEFORE", "ITBL_AFTER", "DELTA_ITBL",
    "ITFL_BEFORE", "ITFL_AFTER", "DELTA_ITFL"
  )]
  
  # ==========================================================================
  # 10. METADATA (for Shiny / debugging)
  # ==========================================================================
  attr(final_result, "active_assumptions") <- active_assumptions
  attr(final_result, "use_a1") <- use_a1
  attr(final_result, "use_a2") <- use_a2
  attr(final_result, "use_a3") <- use_a3
  attr(final_result, "ras_iterations") <- if (!is.null(sc_io_system)) sc_io_system$ras_iterations else NA
  attr(final_result, "ras_diff")       <- if (!is.null(sc_io_system)) sc_io_system$ras_diff       else NA
  attr(final_result, "linkage_compare")  <- linkage_compare
  # Preserved so that older code using these attributes continues to work
  attr(final_result, "backward_linkage") <- as.numeric(ITBL_vector)
  attr(final_result, "forward_linkage")  <- as.numeric(ITFL_vector)
  attr(final_result, "sector_names")     <- sektor_names
  attr(final_result, "years")            <- years
  attr(final_result, "has_population")   <- has_population
  attr(final_result, "pop_vector")       <- pop_vector
  
  return(final_result)
}


#' Save projection scenario results to RDS
#'
#' Saves the result of a single projection scenario (BAU or intervention) into
#' an RDS file. The file name is derived from the scenario label after
#' sanitising invalid characters.
#'
#' @param scenario_label Character. Name of the scenario, e.g., `"BAU"` or
#'   `"Skenario_Pertanian_Maju"`.
#' @param result Data frame. Projection result returned by [run_projection()].
#' @param area_matrix Numeric matrix. Area matrix used in the projection.
#' @param inputs List. Input parameters used in the projection.
#' @param output_dir Character. Directory to save the RDS file.
#'   Default is `"inst/extdata/output"`.
#'
#' @return Invisibly returns the full path to the saved RDS file.
#' @export
save_projection_results <- function(scenario_label,
                                    result,
                                    area_matrix,
                                    inputs,
                                    output_dir = "inst/extdata/output") {
  
  dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
  
  safe_label <- gsub("[^A-Za-z0-9_]", "_", scenario_label)
  file_name <- paste0("projection_", safe_label, ".rds")
  full_path <- file.path(output_dir, file_name)
  
  output <- list(
    scenario    = scenario_label,
    result      = result,
    area_matrix = area_matrix,
    inputs      = inputs
  )
  
  saveRDS(output, full_path)
  invisible(full_path)
}

#' @title RAS Biproportional Matrix Balancing
#' @keywords internal
#' @noRd
ras_balance_io <- function(A_0, x_target, u_target, v_target,
                           tol = 1e-6, max_iter = 1000) {
  n    <- length(x_target)
  A_k  <- A_0
  iter <- 0
  diff <- Inf
  
  while (diff > tol && iter < max_iter) {
    iter <- iter + 1
    
    Z_k <- sweep(A_k, 2, x_target, "*")
    
    u_k <- rowSums(Z_k)
    r   <- ifelse(u_k == 0, 1, u_target / u_k)
    r[!is.finite(r)] <- 1
    A_k <- sweep(A_k, 1, r, "*")
    
    Z_k <- sweep(A_k, 2, x_target, "*")
    v_k <- colSums(Z_k)
    s   <- ifelse(v_k == 0, 1, v_target / v_k)
    s[!is.finite(s)] <- 1
    A_k <- sweep(A_k, 2, s, "*")
    
    Z_k  <- sweep(A_k, 2, x_target, "*")
    diff <- max(abs(c(rowSums(Z_k) - u_target,
                      colSums(Z_k) - v_target)), na.rm = TRUE)
  }
  
  list(
    A_balanced = A_k,
    Z_balanced = Z_k,
    L_balanced = solve(diag(n) - A_k),
    iterations = iter,
    max_diff   = diff
  )
}

#' RAS Balancing (Biproportional Matrix Balancing)
#'
#' Menyesuaikan matriks koefisien teknis A agar row sums dan col sums dari Z
#' cocok dengan target u dan v.
#'
#' @param A_0 Numeric matrix. Koefisien teknis awal.
#' @param x_target Numeric vector. Target output total.
#' @param u_target Numeric vector. Target row sums Z.
#' @param v_target Numeric vector. Target col sums Z.
#' @param tol Numeric. Toleransi konvergensi.
#' @param max_iter Integer. Maksimum iterasi.
#'
#' @return List dengan `A_balanced`, `Z_balanced`, `L_balanced`, `iterations`, `max_diff`.
#' @keywords internal
#' @noRd
ras_balance_io <- function(A_0, x_target, u_target, v_target, tol = 1e-6, max_iter = 1000) {
  n <- length(x_target); A_k <- A_0; iter <- 0; diff <- Inf
  while (diff > tol && iter < max_iter) {
    iter <- iter + 1
    Z_k <- sweep(A_k, 2, x_target, "*")
    u_k <- rowSums(Z_k); r <- ifelse(u_k == 0, 1, u_target / u_k); r[!is.finite(r)] <- 1
    A_k <- sweep(A_k, 1, r, "*")
    Z_k <- sweep(A_k, 2, x_target, "*")
    v_k <- colSums(Z_k); s <- ifelse(v_k == 0, 1, v_target / v_k); s[!is.finite(s)] <- 1
    A_k <- sweep(A_k, 2, s, "*")
    Z_k <- sweep(A_k, 2, x_target, "*")
    diff <- max(abs(c(rowSums(Z_k) - u_target, colSums(Z_k) - v_target)), na.rm = TRUE)
  }
  L_k <- solve(diag(n) - A_k)
  list(A_balanced = A_k, Z_balanced = Z_k, L_balanced = L_k,
       iterations = iter, max_diff = diff)
}

#' Proses Input Asumsi 3 dan Bangun A_list / Y_list per Tahun
#'
#' Mendukung dua format input:
#' - **persen_per_tahun**: kolom tahun (2025, 2026, ...) berisi persentase
#'   realokasi dari Y_0 sektor asal.
#' - **nominal_dz**: kolom `PENAMBAHAN TRANSAKSI ANTARA / ΔZ` berisi nominal.
#'
#' @param df_input Data frame. Isi file A3.
#' @param Z_base Numeric matrix. Matriks transaksi antara baseline.
#' @param X_base Numeric vector. Output baseline.
#' @param Labour_base Numeric vector. Labour nominal baseline.
#' @param Wage_base Numeric vector. Wage nominal baseline.
#' @param sektor_names Character vector. Nama sektor.
#' @param years Numeric vector. Tahun proyeksi.
#' @param max_share Numeric. Batas maksimal porsi Y_0 yang dialihkan (default 0.90).
#'
#' @return List dengan `A_list`, `Y_list`, `ITBL_list`, `ITFL_list`,
#'   `Delta_Z_list`, `Delta_Y_list`, `A_base`, `L_base`, `Y_base`,
#'   `v_c_new`, `w_c_new`, `l_c_new`, `backward_linkage`, `forward_linkage`,
#'   `output_multiplier`, `mode`, `ras_iterations`, `ras_diff`.
#' @export
process_sc_ras_system_dynamic <- function(df_input, Z_base, X_base, Labour_base, Wage_base,
                                          sektor_names, years, max_share = 0.90) {
  Z_base <- as.matrix(Z_base); storage.mode(Z_base) <- "numeric"
  n <- length(sektor_names)
  X_base      <- as.numeric(unlist(X_base))
  Labour_base <- as.numeric(unlist(Labour_base))
  Wage_base   <- as.numeric(unlist(Wage_base))
  X_safe      <- ifelse(X_base == 0, 1, X_base)
  Y_0         <- X_base - rowSums(Z_base)
  
  if (is.null(df_input) || nrow(df_input) == 0) {
    stop("[A3] io_changes kosong atau NULL.", call. = FALSE)
  }
  
  # ---- Deteksi kolom ----
  names_df <- trimws(names(df_input))
  find_col <- function(pattern) {
    hit <- names_df[grep(pattern, names_df, ignore.case = TRUE)]
    if (length(hit) == 0) NA_character_ else hit[1]
  }
  col_from <- find_col("Sektor Asal|From Sector")
  col_to   <- find_col("Sektor Tujuan|To Sector")
  if (is.na(col_from) || is.na(col_to)) {
    stop("[A3] io_changes harus punya kolom 'Sektor Asal' dan 'Sektor Tujuan'. ",
         "Kolom ditemukan: ", paste(names_df, collapse = " | "), call. = FALSE)
  }
  
  # ---- Deteksi mode ----
  year_cols <- intersect(as.character(years), names_df)
  col_dz    <- find_col("PENAMBAHAN TRANSAKSI ANTARA|DELTA_?Z|ΔZ|Delta Z")
  
  mode <- if (length(year_cols) > 0) {
    "persen_per_tahun"
  } else if (!is.na(col_dz)) {
    "nominal_dz"
  } else {
    stop("[A3] io_changes tidak punya kolom tahun (", paste(range(years), collapse = "-"),
         ") maupun kolom ΔZ. Kolom ditemukan: ", paste(names_df, collapse = " | "),
         call. = FALSE)
  }
  
  # ---- Pemetaan nama sektor ----
  idx_of <- function(nm) {
    nm <- as.character(nm)
    if (is.na(nm) || !nzchar(trimws(nm))) return(NA_integer_)
    hit <- which(tolower(trimws(sektor_names)) == tolower(trimws(nm)))
    if (length(hit) == 0) NA_integer_ else hit[1]
  }
  from_raw <- as.character(df_input[[col_from]])
  to_raw   <- as.character(df_input[[col_to]])
  idx_from <- vapply(from_raw, idx_of, integer(1), USE.NAMES = FALSE)
  idx_to   <- vapply(to_raw,   idx_of, integer(1), USE.NAMES = FALSE)
  
  filled <- !is.na(from_raw) & !is.na(to_raw) &
    nzchar(trimws(from_raw)) & nzchar(trimws(to_raw))
  valid  <- filled & !is.na(idx_from) & !is.na(idx_to)
  
  if (any(filled & !valid)) {
    bad <- which(filled & !valid)
    warning("[A3] Nama sektor tidak cocok dengan baseline, baris dilewati: ",
            paste0(from_raw[bad], " -> ", to_raw[bad], collapse = "; "),
            call. = FALSE)
  }
  if (!any(valid)) {
    stop("[A3] Tidak ada baris dengan sektor asal & tujuan yang cocok dengan baseline.",
         call. = FALSE)
  }
  
  # ---- Builder delta per tahun ----
  n_capped <- 0L
  build_year <- function(amounts) {
    Z_delta <- matrix(0, nrow = n, ncol = n)
    Y_delta <- numeric(n)
    used    <- numeric(n)
    for (i in which(valid)) {
      a <- amounts[i]
      if (is.na(a) || a <= 0) next
      f <- idx_from[i]; j <- idx_to[i]
      room <- max(0, max_share * Y_0[f] - used[f])
      if (a > room) { a <- room; n_capped <<- n_capped + 1L }
      if (a <= 0) next
      used[f]       <- used[f] + a
      Y_delta[f]    <- Y_delta[f] - a
      Y_delta[j]    <- Y_delta[j] + a
      Z_delta[f, j] <- Z_delta[f, j] + a
    }
    list(Z = Z_delta, Y = Y_delta)
  }
  
  # ---- Isi Delta_Z_list / Delta_Y_list ----
  Delta_Z_list <- list(); Delta_Y_list <- list()
  
  if (mode == "persen_per_tahun") {
    parse_pct <- function(x) {
      if (is.character(x)) x <- suppressWarnings(as.numeric(gsub("%", "", x)))
      x <- suppressWarnings(as.numeric(x))
      ifelse(!is.na(x) & x > 1, x / 100, x)
    }
    for (yr in year_cols) {
      pct     <- parse_pct(df_input[[yr]])
      amounts <- ifelse(valid, Y_0[ifelse(is.na(idx_from), 1L, idx_from)] * pct, NA_real_)
      res     <- build_year(amounts)
      if (any(res$Y != 0)) {
        Delta_Z_list[[yr]] <- res$Z
        Delta_Y_list[[yr]] <- res$Y
      }
    }
  } else {
    dz <- suppressWarnings(as.numeric(df_input[[col_dz]]))
    for (yr in years) {
      amounts <- ifelse(valid, dz, NA_real_)
      res     <- build_year(amounts)
      if (any(res$Y != 0)) {
        Delta_Z_list[[as.character(yr)]] <- res$Z
        Delta_Y_list[[as.character(yr)]] <- res$Y
      }
    }
  }
  
  if (length(Delta_Y_list) == 0) {
    stop("[A3] Tidak ada tahun dengan delta. Cek nilai persen > 0 di kolom tahun.",
         call. = FALSE)
  }
  
  # ---- Turunkan A_list / Y_list / ITBL / ITFL per tahun ----
  A_list <- list(); Y_list <- list(); L_list <- list()
  ITBL_list <- list(); ITFL_list <- list()
  
  for (yr_str in names(Delta_Z_list)) {
    Z_yr <- Z_base + Delta_Z_list[[yr_str]]
    Y_yr <- Y_0    + Delta_Y_list[[yr_str]]
    
    A_yr <- sweep(Z_yr, 2, X_safe, "/")
    A_yr[!is.finite(A_yr)] <- 0
    
    L_yr <- tryCatch(
      solve(diag(n) - A_yr),
      error = function(e) MASS::ginv(diag(n) - A_yr)
    )
    
    link_yr <- compute_linkage_index(L_yr, sektor_names)
    
    A_list[[yr_str]]    <- A_yr
    Y_list[[yr_str]]    <- Y_yr
    L_list[[yr_str]]    <- L_yr
    ITBL_list[[yr_str]] <- link_yr$itbl
    ITFL_list[[yr_str]] <- link_yr$itfl
  }
  
  # ---- Baseline default ----
  A_base <- sweep(Z_base, 2, X_safe, "/")
  A_base[!is.finite(A_base)] <- 0
  L_base <- solve(diag(n) - A_base)
  link_base <- compute_linkage_index(L_base, sektor_names)
  
  # ---- Nilai statis (tahun terakhir) ----
  last_yr <- names(Delta_Z_list)[length(Delta_Z_list)]
  A_last  <- A_list[[last_yr]]
  Y_last  <- Y_list[[last_yr]]
  Z_last  <- Z_base + Delta_Z_list[[last_yr]]
  X_last  <- X_base
  VA_last <- X_last - colSums(Z_last)
  X_safe_last <- ifelse(X_last == 0, 1, X_last)
  
  message(sprintf("[A3] mode=%s | tahun berisi delta=%d | capping=%d | max|ΔY|=%.3e",
                  mode, length(Delta_Y_list), n_capped,
                  max(abs(unlist(Delta_Y_list)))))
  
  list(
    # per tahun
    Z_list = Delta_Z_list, A_list = A_list, Y_list = Y_list, L_list = L_list,
    ITBL_list = ITBL_list, ITFL_list = ITFL_list,
    Delta_Z_list = Delta_Z_list, Delta_Y_list = Delta_Y_list,
    # baseline
    A_base = A_base, L_base = L_base, Y_base = Y_0,
    ITBL_base = link_base$itbl, ITFL_base = link_base$itfl,
    # statis (tahun terakhir) untuk kompatibilitas
    Z_new = Z_last, A_new = A_last, L_new = L_list[[last_yr]],
    X_new = X_last, Y_new = Y_last, VA_new = VA_last,
    v_c_new = VA_last / X_safe_last,
    w_c_new = Wage_base / X_safe_last,
    l_c_new = Labour_base / X_safe_last,
    output_multiplier = colSums(L_list[[last_yr]]),
    backward_linkage  = ITBL_list[[last_yr]],
    forward_linkage   = ITFL_list[[last_yr]],
    mode = mode,
    ras_iterations = NA_integer_,
    ras_diff = NA_real_
  )
}
# ==============================================================================
# UI HELP DICTIONARY & HELPER FUNCTIONS
# ==============================================================================

#' Regional Economic Projection UI Help Text Dictionary
#'
#' Named list of help dialog content (title + HTML body) for each input in the
#' Regional Economic Projection Shiny module.
#'
#' @format A named list of lists with \code{title} and \code{body}.
#' @export
proj_help_texts <- list(
  io_output_file = list(
    title = "Hasil Analisis Input-Output Deskriptif",
    body = "<p>Berkas spreadsheet Excel (.xlsx) hasil ekspor modul Analisis Deskriptif (misal <code>Hasil_Analisis_Modul_Deskriptif.xlsx</code> atau <code>IO_Analysis_Output.xlsx</code>).</p>
            <p>Memuat seluruh sheet data dasar yang diperlukan: <code>GDP</code>, <code>Leontief_Matrix</code>, <code>Full_IO_Table</code>, <code>Land_Proportion</code>, <code>Multiplier_*</code>, <code>Linkage</code>, dan <code>Code_Registry</code>.</p>"
  ),
  descriptive_rds_file = list(
    title = "RDS Analisis Deskriptif",
    body = "<p>Berkas RDS hasil olahan modul Analisis Deskriptif (misal <code>descriptive_analysis_module_output.rds</code>).</p>
            <p>Menyimpan seluruh objek matriks, koefisien, dan parameter baseline secara terkompresi. Penggunaan berkas RDS ini sangat disarankan untuk mempercepat pemrosesan data dasar tanpa perlu membaca ulang file Excel.</p>"
  ),
  projection_area_file = list(
    title = "Proyeksi Luas Lahan BAU",
    body = "<p>Berkas spreadsheet Excel (.xlsx) yang memuat proyeksi luas tutupan lahan untuk skenario dasar (<i>Business-As-Usual</i> / BAU).</p>
            <p>Memiliki kolom <code>ID</code>, <code>LC</code> (nama tutupan lahan), serta kolom tahun proyeksi (misal <code>2025</code>, <code>2030</code>, <code>2035</code>, dst.). Tahun awal, tahun akhir, dan interval proyeksi akan dideteksi secara otomatis dari kolom-kolom tahun di berkas ini.</p>"
  ),
  population_file = list(
    title = "Proyeksi Jumlah Penduduk",
    body = "<p>Berkas tabel (.xlsx atau .csv) yang memuat proyeksi jumlah penduduk di wilayah studi sepanjang horizon proyeksi.</p>
            <p>Wajib memiliki minimal dua kolom: <code>Tahun</code> dan <code>Populasi</code> (atau <code>Jumlah_Penduduk</code>). Digunakan untuk menghitung indikator per kapita (PDRB per kapita dan pendapatan tenaga kerja per kapita).</p>"
  ),
  has_scenario = list(
    title = "Skenario Intervensi",
    body = "<p>Tentukan apakah analisis proyeksi akan menerapkan skenario intervensi kebijakan atau hanya menghitung skenario dasar (BAU).</p>
            <p>Jika memilih <b>Ya</b>, Anda dapat menentukan nama skenario dan menggabungkan satu atau lebih asumsi (Asumsi 1: Lahan, Asumsi 2: Produktivitas, Asumsi 3: Hilirisasi).</p>"
  ),
  scenario_name = list(
    title = "Nama Skenario Intervensi",
    body = "<p>Nama atau label deskriptif untuk skenario intervensi (misal <i>Skenario Pembangunan Rendah Karbon</i> atau <i>Skenario Hilirisasi Pertanian</i>).</p>
            <p>Label ini akan ditampilkan pada judul grafik dinamika indikator, tabel perbandingan, dan laporan proyeksi.</p>"
  ),
  a1_land_file = list(
    title = "Asumsi 1: Perubahan Lahan",
    body = "<p>Berkas spreadsheet Excel (.xlsx) yang menyimulasikan dampak perubahan luas atau alokasi penggunaan lahan.</p>
            <p>Sheet wajib: <code>luc_projection</code> (proyeksi luas tutupan lahan intervensi). Sheet opsional: <code>land_proportion</code> (proporsi alokasi tutupan lahan ke sektor ekonomi). Disarankan menggunakan tombol <b>Unduh Template Asumsi 1</b> untuk struktur kolom yang valid.</p>"
  ),
  a2_lpc_file = list(
    title = "Asumsi 2: Peningkatan Produktivitas",
    body = "<p>Berkas spreadsheet Excel (.xlsx) yang menyimulasikan peningkatan Koefisien Produktivitas Lahan (<i>Land Productivity Coefficient</i> / LPC) dari waktu ke waktu menuju target yang ditentukan.</p>
            <p>Meningkatkan produktivitas output sektor berbasis lahan per hektare tanpa perlu memperluas area tutupan lahan. Disarankan menggunakan tombol <b>Unduh Template Asumsi 2</b>.</p>"
  ),
  a3_io_changes_file = list(
    title = "Asumsi 3: Hilirisasi Industri",
    body = "<p>Berkas spreadsheet Excel (.xlsx) yang menyimulasikan perubahan struktural tabel I-O akibat industri pengolahan hilir.</p>
            <p>Memuat perubahan transaksi antar-sektor (&Delta;Z) dan perubahan output (&Delta;X). Keseimbangan tabel I-O baru akan dihitung secara otomatis menggunakan algoritma <b>RAS balancing</b>. Disarankan menggunakan tombol <b>Unduh Template Asumsi 3</b>.</p>"
  ),
  wd = list(
    title = "Folder Output",
    body = "<p>Direktori tempat seluruh hasil analisis proyeksi akan disimpan, meliputi:</p>
            <ul>
              <li>Laporan proyeksi interaktif dalam format HTML (<code>ta_regional2_report_*.html</code>)</li>
              <li>Ekspor hasil proyeksi lengkap dalam buku kerja Excel multi-sheet (<code>Hasil_Proyeksi_Ekonomi_Regional.xlsx</code>)</li>
              <li>Berkas data proyeksi untuk keperluan analisis lanjutan</li>
            </ul>"
  )
)

#' Clickable Help Icon for Regional Economic Projection UI
#'
#' @param id Help topic ID (matches a key in [proj_help_texts]).
#' @return A `shiny.tag` containing an `actionLink` with a circle-question icon.
#' @export
proj_help_icon <- function(id) {
  tags$span(
    class = "alloc-help-icon",
    actionLink(
      inputId = paste0("proj_help_", id),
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
#' @export
label_with_help <- function(text, help_id) {
  tags$div(
    class = "alloc-label",
    tags$span(text),
    proj_help_icon(help_id)
  )
}

#' Directory-Picker Button With an Inline Help Icon
#'
#' @param id Shiny input ID.
#' @param label Button label.
#' @param title Button title tooltip.
#' @param help_id Help topic ID.
#' @return A `shiny.tag` containing a directory-picker button and help icon.
#' @export
dir_button_with_help <- function(id, label, title, help_id) {
  tags$div(
    class = "dir-btn-wrapper",
    shinyDirButton(id, label, title),
    tags$div(
      class = "dir-help-overlay",
      proj_help_icon(help_id)
    )
  )
}
