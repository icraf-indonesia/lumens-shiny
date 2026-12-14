# ==============================================================================
# functions_ta_regeco1.R
# Fungsi kalkulasi untuk Regional Economic Descriptive Analysis
# Mengacu pada: TA Regional Economy Module - Descriptive Analysis Notebook
# ==============================================================================

# ==============================================================================
# 0. UTILITY FUNCTIONS
# ==============================================================================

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

# ==============================================================================
# 1. PREPROCESSING & VALIDATION
# ==============================================================================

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

check_land_order <- function(actual, expected = actual, label) {
  clean <- function(x) tolower(trimws(as.character(x)))
  x <- clean(actual)
  y <- clean(expected)
  if (!length(x) || anyNA(c(x, y)) || any(!nzchar(c(x, y))) ||
      anyDuplicated(x) || anyDuplicated(y)) {
    stop(sprintf("Periksa %s. Setiap nama atau kode harus terisi dan unik.", label))
  }
  if (length(x) != length(y)) stop(sprintf("Jumlah entri %s berbeda. Periksa kedua tabel.", label))
  i <- which(x != y)[1]
  if (!is.na(i)) stop(sprintf(
    "Periksa urutan %s pada posisi %d. Ditemukan '%s', seharusnya '%s'. Samakan urutan beserta datanya.",
    label, i, actual[i], expected[i]))
}

# Mask only presentation copies. Projection still consumes the original numeric fields.
land_report <- function(gdp, sector, active) {
  land <- sector$Constrained == 1
  area <- gdp$Land_Requirement
  ok <- active & land & gdp$OUTPUT > 0 & area > 0
  gdp$LPC[!ok] <- gdp$LRC[!ok] <- NA_real_
  gdp$Status_Lahan <- dplyr::case_when(
    !active & area > 0 ~ "Tidak tersedia. Periksa alokasi ke sektor tidak aktif",
    !active ~ "Tidak tersedia. Sektor tidak aktif",
    !land ~ "Tidak diterapkan. Sektor nonbasis lahan",
    !ok ~ "Periksa luas alokasi dan output",
    TRUE ~ "Dihitung"
  )
  gdp
}

read_landuse_metadata <- function(path) {
  row <- readxl::read_excel(path, range = "B2:G2", col_names = FALSE,
                            col_types = "text", .name_repair = "minimal")
  cells <- trimws(unlist(row[1, ], use.names = FALSE))
  year <- cells[2]
  source <- cells[6]
  list(
    year = if (isTRUE(cells[1] == "Tahun acuan luas") &&
               !is.na(year) && grepl("^[1-9][0-9]{3}$", year)) as.integer(year),
    source = if (isTRUE(cells[4] == "Sumber data") &&
                 !is.na(source) && nzchar(source)) source
  )
}

# Legacy workbooks and RDS files used millions. Only an absent field
# qualifies for this fallback, never a supplied but invalid value.
monetary_profile <- function(profile, sheet = NULL) {
  supplied <- "currency_multiplier" %in% names(profile)
  value <- profile$currency_multiplier
  if (!is.null(sheet)) {
    labels <- tolower(trimws(as.character(sheet[[2]])))
    idx <- which(labels == "faktor pengali nilai moneter")
    if (length(idx) > 1L) stop("Faktor pengali nilai moneter tercantum lebih dari sekali.")
    supplied <- length(idx) == 1L
    if (supplied) value <- sheet$Deskripsi[idx]
  }
  if (!supplied) value <- 1e6
  scale <- suppressWarnings(as.numeric(as.character(value)))
  if (length(scale) != 1L || !is.finite(scale) || scale <= 0) {
    stop("Isi Faktor Pengali Nilai Moneter dengan angka positif, misalnya 1, 1000, atau 1000000.")
  }
  profile$currency_multiplier <- scale
  profile$scale_assumed <- !supplied || isTRUE(profile$scale_assumed)
  profile
}

scale_warning <- "Faktor pengali tidak tercatat. LUMENS menggunakan 1.000.000 sesuai format lama. Periksa satuan sumber."

monetary_unit <- function(currency, multiplier) {
  name <- if (identical(currency, "IDR")) "rupiah" else currency
  prefix <- switch(as.character(format(multiplier, scientific = FALSE, trim = TRUE)),
    "1" = "", "1000" = "ribu", "1000000" = "juta", "1000000000" = "miliar",
    "1000000000000" = "triliun", format(multiplier, scientific = FALSE, trim = TRUE))
  trimws(paste(prefix, name))
}

format_money_amount <- function(x, multiplier) {
  amount <- x * multiplier
  i <- findInterval(abs(amount), c(1e3, 1e6, 1e9, 1e12)) + 1L
  ifelse(is.na(x), "-", trimws(paste(
    formatC(amount / 1000^(i - 1L), format = "f", digits = 2, big.mark = ",", decimal.mark = "."),
    c("", "Ribu", "Juta", "Miliar", "Triliun")[i])))
}

landuse_year_warning <- function(io_year, landuse_year) {
  if (isTRUE(landuse_year != io_year)) {
    sprintf(
      "Tahun luas tutupan lahan (%s) berbeda dari tahun acuan IO (%s). Periksa apakah perbedaan ini disengaja.",
      landuse_year, io_year
    )
  }
}
  
#' Parse consolidated "Tabel IO" sheet into IC, FD, and AV blocks
#'
#' Reads a single consolidated Input-Output sheet (layout: Kode | Sektor Ekonomi |
#' Sektor 1..N | Total Permintaan Antara | FD 1..FD m | Total Permintaan Akhir |
#' Total Output) and extracts the three core blocks required by the analysis:
#' intermediate consumption (IC), final demand (FD), and added value (AV).
#'
#' Aggregate columns ("Total Permintaan Antara", "Total Permintaan Akhir",
#' "Total Output") and the aggregate row ("Total Konsumsi Antara") are used
#' **only for validation** and are excluded from the returned matrices, so that
#' `build_full_io_table()` and `validate_io_data()` do not double-count.
#'
#' @param io_file_path Character. Path to the Excel workbook.
#' @param n_sector Integer. Number of economic sectors, taken from
#'   "0. Profil Data" (row 5, column "Deskripsi").
#' @param sheet Character. Name of the consolidated IO sheet.
#'   Default `"2. Tabel IO"`.
#' @param skip Integer. Number of rows to skip before the header row.
#'   Default `7` (title rows 1-7, header at row 8).
#' @param col_code Integer. Column index of the row code (default `1`).
#' @param col_label Integer. Column index of the row label (default `2`).
#' @param tolerance Numeric. Absolute tolerance for aggregate consistency
#'   checks. Default `0.5`.
#' @param stop_on_fail Logical. If `TRUE` (default), stops when an aggregate
#'   check fails; otherwise emits a warning and continues.
#'
#' @return A list with elements:
#'   \item{intermediate_consumption}{Numeric matrix (N x N) of IC.}
#'   \item{final_demand}{Numeric matrix (N x m) of FD.}
#'   \item{added_value}{Numeric matrix (k x N) of AV rows.}
#'   \item{final_demand_component}{Tibble with `ID` and `Nama_Komponen` for FD.}
#'   \item{added_value_lookup}{Tibble with `ID` and `Nama_Komponen` for AV.}
#'   \item{aggregates}{List of sheet aggregate values (for reporting):}
#'     \itemize{
#'       \item `total_permintaan_antara` (vector length N)
#'       \item `total_permintaan_akhir` (vector length N)
#'       \item `total_output` (vector length N)
#'       \item `total_konsumsi_antara` (vector length N)
#'       \item `total_input_columns` (vector length N; IC colSum + AV colSum)
#'     }
#'   \item{validation}{Tibble with `Check`, `Status`, `Details`.}
#'   \item{raw}{The raw tibble read from the sheet (for debugging).}
#'   \item{layout}{List of resolved indices (columns and rows) used.}
#'
#' @details
#' The function assumes the following layout (1-indexed sheet rows/columns):
#' \preformatted{
#' Row 1-7 : title / blank
#' Row 8   : header  → A="Kode", B="Sektor Ekonomi", C..=Sektor 1..N,
#'                     then "Total Permintaan Antara", FD 1..FD m,
#'                     "Total Permintaan Akhir", "Total Output"
#' Row 9 .. 8+N    : sector rows (N rows)
#' Row 9+N         : "Total Konsumsi Antara" (aggregate)
#' Row 10+N .. end : added value rows (k rows)
#' }
#'
#' The returned `intermediate_consumption`, `final_demand`, and `added_value`
#' matrices use **sector names** as row/column names (not codes), matching the
#' convention used by `build_full_io_table()`.
#'
#' @examples
#' \dontrun{
#' parsed <- parse_io_sheet("io.xlsx", n_sector = 61)
#' ic <- parsed$intermediate_consumption
#' fd <- parsed$final_demand
#' av <- parsed$added_value
#' }
#'
#' @export
parse_io_sheet <- function(io_file_path,
                           n_sector,
                           sheet        = "2. Tabel IO",
                           skip         = 7,
                           col_code     = 1,
                           col_label    = 2,
                           tolerance    = 0.5,
                           stop_on_fail = TRUE) {
  
  # ---- 0. Validasi argumen ----
  if (!file.exists(io_file_path)) {
    stop("File IO tidak ditemukan: ", io_file_path, call. = FALSE)
  }
  if (!is.numeric(n_sector) || length(n_sector) != 1 || is.na(n_sector) || n_sector < 1) {
    stop("`n_sector` harus berupa bilangan bulat positif.", call. = FALSE)
  }
  n_sector <- as.integer(n_sector)
  
  # ---- 1. Baca sheet ----
  raw <- read_input_file(io_file_path, sheet = sheet, skip = skip, header = TRUE)
  
  if (nrow(raw) < n_sector + 2) {
    stop(sprintf(
      "Sheet '%s' hanya memiliki %d baris; minimal %d baris diperlukan (N sektor + Total Konsumsi Antara + minimal 1 baris AV).",
      sheet, nrow(raw), n_sector + 2
    ), call. = FALSE)
  }
  
  # Pastikan kolom label ada
  if (ncol(raw) < col_label + n_sector) {
    stop(sprintf(
      "Sheet '%s' memiliki %d kolom; minimal %d kolom diperlukan (label + %d sektor).",
      sheet, ncol(raw), col_label + n_sector, n_sector
    ), call. = FALSE)
  }
  
  # ---- 2. Resolusi indeks kolom (berbasis nama header) ----
  n_col <- ncol(raw)
  col_sektor <- (col_label + 1):(col_label + n_sector)   # C .. (B+N)
  
  # Header kolom (baris 1 tibble)
  header_cols <- tolower(trimws(as.character(unlist(raw[1, , drop = TRUE]))))
  
  # Deteksi kolom agregat berdasarkan nama (case-insensitive)
  find_col <- function(pattern, label) {
    hit <- which(grepl(pattern, header_cols, perl = TRUE))
    if (length(hit) == 0) {
      stop(sprintf("Kolom '%s' tidak ditemukan di header sheet '2. Tabel IO'.", label),
           call. = FALSE)
    }
    if (length(hit) > 1) {
      stop(sprintf("Kolom '%s' ditemukan lebih dari sekali di header.", label),
           call. = FALSE)
    }
    hit
  }
  
  col_tot_ia  <- find_col("^total permintaan antara$",  "Total Permintaan Antara")
  col_tot_fa  <- find_col("^total permintaan akhir$",   "Total Permintaan Akhir")
  col_tot_out <- find_col("^total output$",             "Total Output")
  
  # FD = semua kolom antara col_tot_ia dan col_tot_fa (eksklusif)
  col_fd <- (col_tot_ia + 1):(col_tot_fa - 1)
  
  if (length(col_fd) < 1) {
    stop("Tidak ada kolom Final Demand terdeteksi antara 'Total Permintaan Antara' dan 'Total Permintaan Akhir'.",
         call. = FALSE)
  }
  
  # Kolom tambahan di kanan "Total Output" (409, 509, 600, 700, 800) — diabaikan
  col_extra <- if (col_tot_out < n_col) (col_tot_out + 1):n_col else integer(0)
  if (length(col_extra) > 0) {
    message(sprintf(
      "[parse_io_sheet] %d kolom tambahan di kanan 'Total Output' diabaikan: %s",
      length(col_extra),
      paste(header_cols[col_extra], collapse = ", ")
    ))
  }
  
  # ---- 3. Resolusi indeks baris ----
  # Layout: baris 1 tibble = header NAMA (kode sudah jadi colnames),
  #         baris 2.. = data sektor
  header_rows <- 1L
  row_sektor  <- (header_rows + 1):(header_rows + n_sector)
  row_tot_ia  <- header_rows + n_sector + 1
  row_av      <- (header_rows + n_sector + 2):nrow(raw)
  
  if (length(row_av) < 1) {
    stop("Tidak ada baris Added Value di sheet '2. Tabel IO'.", call. = FALSE)
  }
  
  # ---- 4. Ambil label baris & kolom ----
  # Baris 1 tibble = header NAMA; kode kolom ada di `colnames`
  row_labels <- trimws(as.character(raw[[col_label]][row_sektor]))
  av_labels  <- trimws(as.character(raw[[col_label]][row_av]))
  
  # Nama kolom sektor & FD = baris 1 tibble
  col_labels <- trimws(as.character(unlist(raw[1, col_sektor, drop = TRUE])))
  fd_labels  <- trimws(as.character(unlist(raw[1, col_fd,    drop = TRUE])))
  
  # Kode asli: sektor & AV dari kolom "Kode" (kolom A); FD dari `colnames`
  row_codes <- trimws(as.character(raw[[col_code]][row_sektor]))
  av_codes  <- trimws(as.character(raw[[col_code]][row_av]))
  fd_codes  <- trimws(as.character(colnames(raw)[col_fd]))
  if (any(is.na(row_labels) | row_labels == "")) {
    stop("Ada label sektor kosong/NA pada baris sektor. Periksa sheet 'Tabel IO'.", call. = FALSE)
  }
  if (any(is.na(fd_labels) | fd_labels == "")) {
    stop("Ada nama komponen Final Demand kosong/NA. Periksa header kolom FD.", call. = FALSE)
  }
  if (any(is.na(av_labels) | av_labels == "")) {
    stop("Ada label baris Added Value kosong/NA. Periksa blok AV.", call. = FALSE)
  }
  
  # ---- 5. Helper konversi blok ke numeric matrix ----
  to_num_matrix <- function(df_block, row_names, col_names, block_name = "block") {
    df <- as.data.frame(df_block, stringsAsFactors = FALSE)
    
    # Ganti string kosong / "-" / "n/a" / "NA" menjadi NA
    df[] <- lapply(df, function(x) {
      if (is.character(x)) {
        x <- trimws(x)
        x[x %in% c("", "-", "–", "n/a", "N/A", "na", "NA", "null", "NULL")] <- NA_character_
      }
      x
    })
    
    m <- suppressWarnings(as.matrix(df))
    storage.mode(m) <- "numeric"
    
    # Laporkan sel yang jadi NA akibat coercion
    na_idx <- which(is.na(m))
    if (length(na_idx) > 0) {
      warning(sprintf(
        "[parse_io_sheet] %d sel non-numerik/kosong di blok '%s' dikonversi menjadi NA. Contoh baris: %s",
        length(na_idx), block_name,
        paste(head(unique(arrayInd(na_idx, dim(m))[, 1]), 5), collapse = ", ")
      ), call. = FALSE)
    }
    
    rownames(m) <- row_names
    colnames(m) <- col_names
    m
  }
  
  # ---- 6a. Ekstraksi blok inti ----
  ic <- to_num_matrix(raw[row_sektor, col_sektor], row_labels, col_labels, "IC")
  fd <- to_num_matrix(raw[row_sektor, col_fd], row_labels, fd_codes, "FD")
  av <- to_num_matrix(raw[row_av,     col_sektor], av_labels,  col_labels, "AV")
  
  # ---- 6b. Filter baris AV agregat ----
  # Pola agregat yang harus dikeluarkan dari matriks AV:
  #   Padagimo : "Total Input Primer", "Total Input"
  #   Sulsel   : "Nilai Tambah Bruto"
  #   Varian   : "Total Nilai Tambah"
  av_aggregate_pattern <- paste0(
    "^(total\\s+input(\\s+primer)?|",
    "nilai\\s+tambah\\s+bruto|",
    "total\\s+nilai\\s+tambah)$"
  )
  is_aggregate_av <- grepl(av_aggregate_pattern, tolower(trimws(av_labels)), perl = TRUE)
  if (any(is_aggregate_av)) {
    message(sprintf(
      "[parse_io_sheet] %d baris AV agregat dikeluarkan dari matriks AV: %s",
      sum(is_aggregate_av),
      paste(av_labels[is_aggregate_av], collapse = ", ")
    ))
    av         <- av[!is_aggregate_av, , drop = FALSE]
    av_labels  <- av_labels[!is_aggregate_av]
    av_codes   <- av_codes[!is_aggregate_av]
  }
  
  # ---- 6c. Bersihkan NA & cek kritis ----
  na_fd_before <- sum(is.na(fd))
  if (na_fd_before > 0) {
    fd[is.na(fd)] <- 0
    warning(sprintf(
      "[parse_io_sheet] %d NA di blok FD diisi 0 (baris: %s).",
      na_fd_before,
      paste(head(unique(which(is.na(fd), arr.ind = TRUE)[, 1]), 10), collapse = ", ")
    ), call. = FALSE)
  }
  
  na_ic <- sum(is.na(ic))
  na_av <- sum(is.na(av))
  if (na_ic + na_av > 0) {
    stop(sprintf(
      "Blok IC/AV mengandung NA setelah konversi numerik: IC=%d, AV=%d. Periksa sel non-numerik di sheet '2. Tabel IO'.",
      na_ic, na_av
    ), call. = FALSE)
  }
  
  # ---- 7. Ambil nilai agregat dari sheet ----
  tot_ia_row  <- suppressWarnings(as.numeric(unlist(raw[row_sektor, col_tot_ia,  drop = TRUE])))
  tot_fa_row  <- suppressWarnings(as.numeric(unlist(raw[row_sektor, col_tot_fa,  drop = TRUE])))
  tot_fa_row[is.na(tot_fa_row)] <- 0
  tot_out_row <- suppressWarnings(as.numeric(unlist(raw[row_sektor, col_tot_out, drop = TRUE])))
  tot_ia_col  <- suppressWarnings(as.numeric(unlist(raw[row_tot_ia, col_sektor,  drop = TRUE])))
  
  # "Total Input" per kolom tidak tersedia sebagai baris di sheet; turunkan dari IC + AV
  tot_input_col <- colSums(ic, na.rm = TRUE) + colSums(av, na.rm = TRUE)
  
  # ---- 8. Komponen FD & AV lookup (pakai kode asli, bukan seq) ----
  final_demand_component <- tibble::tibble(
    ID            = fd_codes,
    Nama_Komponen = fd_labels
  )
  added_value_lookup <- tibble::tibble(
    ID            = av_codes,
    Nama_Komponen = av_labels
  )
  
  # ---- 9. Validasi agregat ----
  checks <- list()
  add_check <- function(check, status, details = NA_character_) {
    checks[[length(checks) + 1]] <<- tibble::tibble(
      Check = check, Status = status, Details = details
    )
  }
  
  check_vec <- function(sheet_val, calc_val, label) {
    if (length(sheet_val) != length(calc_val)) {
      add_check(label, "FAIL", sprintf(
        "Panjang tidak cocok: sheet=%d, calc=%d", length(sheet_val), length(calc_val)))
      return(invisible(FALSE))
    }
    bad <- which(abs(sheet_val - calc_val) > tolerance)
    if (length(bad) > 0) {
      add_check(label, "FAIL", sprintf(
        "%d selisih > toleransi (%g). Contoh: baris %s; sheet=%s; calc=%s",
        length(bad), tolerance,
        paste(head(bad, 5), collapse = ", "),
        paste(signif(sheet_val[bad][1:min(5, length(bad))], 6), collapse = ", "),
        paste(signif(calc_val[bad][1:min(5, length(bad))], 6), collapse = ", ")
      ))
      invisible(FALSE)
    } else {
      add_check(label, "PASS", NA_character_)
      invisible(TRUE)
    }
  }
  
  ok_ia  <- check_vec(tot_ia_row,  rowSums(ic), "Total Permintaan Antara == rowSums(IC)")
  ok_fa  <- check_vec(tot_fa_row,  rowSums(fd), "Total Permintaan Akhir == rowSums(FD)")
  ok_out <- check_vec(tot_out_row, tot_ia_row + tot_fa_row,
                      "Total Output == Total Permintaan Antara + Akhir")
  ok_ic  <- check_vec(tot_ia_col,  colSums(ic), "Total Konsumsi Antara == colSums(IC)")
  
  # Cek IO identity (row output vs col input)
  rel_diff <- abs(tot_out_row - tot_input_col) / pmax(abs(tot_out_row), abs(tot_input_col), 1e-9)
  bad_id <- which(rel_diff > 0.01)
  if (length(bad_id) > 0) {
    add_check("IO identity (Total Output == Total Input)", "WARN", sprintf(
      "%d sektor dengan selisih > 1%%: %s",
      length(bad_id), paste(row_labels[bad_id][1:min(5, length(bad_id))], collapse = ", ")
    ))
  } else {
    add_check("IO identity (Total Output == Total Input)", "PASS", NA_character_)
  }
  
  validation <- dplyr::bind_rows(checks)
  has_fail   <- any(validation$Status == "FAIL")
  
  if (has_fail && stop_on_fail) {
    msg <- paste(
      "Validasi agregat sheet 'Tabel IO' GAGAL:",
      paste(sprintf("  - %s: %s", validation$Check[validation$Status == "FAIL"],
                    validation$Details[validation$Status == "FAIL"]), collapse = "\n"),
      sep = "\n"
    )
    stop(msg, call. = FALSE)
  }
  if (has_fail && !stop_on_fail) {
    warning("Validasi agregat sheet 'Tabel IO' gagal (stop_on_fail = FALSE); lanjut dengan risiko.", call. = FALSE)
  }
  
  # ---- 10. Return ----
  list(
    intermediate_consumption = ic,
    final_demand             = fd,
    added_value              = av,
    final_demand_component   = final_demand_component,
    added_value_lookup       = added_value_lookup,
    aggregates = list(
      total_permintaan_antara = tot_ia_row,
      total_permintaan_akhir  = tot_fa_row,
      total_output            = tot_out_row,
      total_konsumsi_antara   = tot_ia_col,
      total_input_columns     = tot_input_col
    ),
    validation = validation,
    raw        = raw,
    layout = list(
      n_sector    = n_sector,
      n_fd        = length(fd_labels),
      n_av        = length(av_labels),
      col_sektor  = col_sektor,
      col_tot_ia  = col_tot_ia,
      col_fd      = col_fd,
      col_tot_fa  = col_tot_fa,
      col_tot_out = col_tot_out,
      col_extra   = col_extra,                      
      extra_names = header_cols[col_extra],          
      row_sektor  = row_sektor,
      row_tot_ia  = row_tot_ia,
      row_av      = row_av
    )
  )
}

#' Build full Input-Output table and code registry
#'
#' Combines Intermediate Consumption, Final Demand, and Added Value into a
#' single complete matrix, along with a Code Registry that maps each code to
#' label, type, and row/column position.
#'
#' The returned `full_io_table` uses **labels** (sector names, FD names, VA names)
#' as row/column names, so it is human-readable. The `code_registry` retains the
#' original numeric codes for internal mapping.
#'
#' @param sector A data frame or tibble with at least one column of sector names.
#' @param intermediate_consumption_m Numeric matrix of intermediate consumption.
#' @param final_demand_m Numeric matrix of final demand.
#' @param final_demand_component Data frame or tibble with two columns:
#'   code and label for final demand components.
#' @param added_value_m Numeric matrix of added value.
#' @param added_value_lookup Data frame or tibble with two columns:
#'   code and label for added value components.
#'
#' @return A list with elements:
#'   \item{full_io_table}{Complete IO matrix (rownames/colnames = labels)}
#'   \item{code_registry}{Tibble with code mapping (Code column kept as-is)}
#'   \item{n_sector}{Number of sectors}
#'
#' @examples
#' \dontrun{
#' full <- build_full_io_table(sector, ic, fd, fd_comp, av, av_lookup)
#' }
#'
#' @export
build_full_io_table <- function(sector, intermediate_consumption_m, final_demand_m,
                                final_demand_component, added_value_m, added_value_lookup) {
  n_sector     <- nrow(sector)
  sector_codes <- as.character(seq_len(n_sector))
  sector_labels <- as.character(sector[[1]])
  
  fd_codes  <- as.character(final_demand_component[[1]])
  fd_labels <- as.character(final_demand_component[[2]])
  va_codes  <- as.character(added_value_lookup[[1]])
  va_labels <- as.character(added_value_lookup[[2]])
  
  # ---- Validasi ----
  if (anyNA(fd_codes) || any(trimws(fd_codes) == ""))
    stop("There are empty/NA codes in the first column of 'final_demand'.", call. = FALSE)
  if (anyNA(va_codes) || any(trimws(va_codes) == ""))
    stop("There are empty/NA codes in the first column of 'added_value'.", call. = FALSE)
  if (any(fd_codes %in% sector_codes))
    stop("Final Demand codes conflict with sector codes (1..N).")
  if (any(va_codes %in% sector_codes))
    stop("Added Value codes conflict with sector codes (1..N).")
  if (any(fd_codes %in% va_codes))
    stop("Final Demand codes conflict with Added Value codes.")
  
  if (anyNA(sector_labels) || any(trimws(sector_labels) == ""))
    stop("There are empty/NA sector labels.", call. = FALSE)
  if (anyNA(fd_labels) || any(trimws(fd_labels) == ""))
    stop("There are empty/NA labels in 'final_demand'.", call. = FALSE)
  if (anyNA(va_labels) || any(trimws(va_labels) == ""))
    stop("There are empty/NA labels in 'added_value'.", call. = FALSE)
  
  # ---- Cek duplikat label (rownames/colnames harus unik) ----
  all_row_labels <- c(sector_labels, va_labels)
  all_col_labels <- c(sector_labels, fd_labels)
  if (anyDuplicated(all_row_labels))
    stop("Duplicate labels detected in rownames (sector + added value). ",
         "Pastikan nama sektor dan komponen added value unik.", call. = FALSE)
  if (anyDuplicated(all_col_labels))
    stop("Duplicate labels detected in colnames (sector + final demand). ",
         "Pastikan nama sektor dan komponen final demand unik.", call. = FALSE)
  
  # ---- Bangun matriks dengan LABEL sebagai dimnames ----
  row_codes <- c(sector_codes, va_codes)   # untuk internal mapping (registry)
  col_codes <- c(sector_codes, fd_codes)
  row_labels <- c(sector_labels, va_labels)
  col_labels <- c(sector_labels, fd_labels)
  
  n_row <- length(row_codes)
  n_col <- length(col_codes)
  
  full_io <- matrix(
    NA_real_,
    nrow = n_row, ncol = n_col,
    dimnames = list(row_labels, col_labels)   # <-- LABEL, bukan kode
  )
  full_io[seq_len(n_sector), seq_len(n_sector)]                   <- intermediate_consumption_m
  full_io[seq_len(n_sector), (n_sector + 1):n_col]                <- final_demand_m
  full_io[(n_sector + 1):n_row, seq_len(n_sector)]                <- added_value_m
  
  # ---- Code Registry (Code tetap kode asli, Label untuk referensi) ----
  code_registry <- dplyr::bind_rows(
    tibble::tibble(
      Code      = sector_codes,
      Label     = sector_labels,
      Type      = "Sector",
      Axis      = "Both",
      Row_Index = seq_len(n_sector),
      Col_Index = seq_len(n_sector)
    ),
    tibble::tibble(
      Code      = fd_codes,
      Label     = fd_labels,
      Type      = "Final_Demand",
      Axis      = "Column",
      Row_Index = NA_integer_,
      Col_Index = (n_sector + 1):n_col
    ),
    tibble::tibble(
      Code      = va_codes,
      Label     = va_labels,
      Type      = "Added_Value",
      Axis      = "Row",
      Row_Index = (n_sector + 1):n_row,
      Col_Index = NA_integer_
    )
  )
  
  list(
    full_io_table = full_io,
    code_registry = code_registry,
    n_sector      = n_sector
  )
}

#' Extract Final Demand Sectors by KBLI Code Range
#'
#' Retrieves a subset of Final Demand sectors from the `code_registry` table 
#' within the baseline object based on a 3-digit KBLI code range and (optionally) 
#' the sector category.
#'
#' @param baseline List. A baseline object containing `code_registry` as a data frame.
#' @param kbli_range Integer vector. The targeted 3-digit KBLI code range. Defaults to `301:305`.
#'
#' @return A data frame with `Kode` (Code) and `Nama` (Name) columns containing the 
#'   filtered Final Demand sectors, ordered numerically by code. Returns `NULL` if 
#'   the registry is missing, columns cannot be mapped, or no matching rows are found.
#'
#' @keywords internal
#' @noRd
get_final_demand_kbli <- function(baseline, kbli_range = 301:305) {
  cr <- baseline$code_registry
  if (is.null(cr) || !is.data.frame(cr) || nrow(cr) == 0) {
    warning("[get_final_demand_kbli] code_registry kosong.")
    return(NULL)
  }
  
  names_cr <- trimws(names(cr))
  
  # --- Deteksi kolom dengan fallback eksplisit ---
  # Kolom kode: prioritas "Code" (sesuai struktur Anda)
  col_code <- names_cr[grep("^Code$|^Kode$|^KBLI$|^Kode_KBLI$",
                            names_cr, ignore.case = TRUE)][1]
  # Kolom nama: prioritas "Label" (sesuai struktur Anda)
  col_name <- names_cr[grep("^Label$|^Nama$|^Name$|^Description$|^Sektor$|^Deskripsi$",
                            names_cr, ignore.case = TRUE)][1]
  # Kolom kategori: "Type" (sesuai struktur Anda)
  col_type <- names_cr[grep("^Type$|^Kategori$|^Category$|^Tipe$",
                            names_cr, ignore.case = TRUE)][1]
  
  # Validasi: kolom kode & nama wajib ada
  if (is.na(col_code) || is.na(col_name)) {
    warning("[get_final_demand_kbli] Kolom 'Code' / 'Label' tidak ditemukan. ",
            "Kolom tersedia: ", paste(names_cr, collapse = ", "))
    return(NULL)
  }
  
  # --- Ekstrak kode 3 digit ---
  code_str  <- as.character(cr[[col_code]])
  code_num  <- suppressWarnings(as.numeric(gsub("[^0-9]", "", code_str)))
  code_3dig <- floor(code_num / 10^(nchar(code_num) - 3))
  
  # --- Filter: kode dalam range DAN Type == "Final_Demand" ---
  hit <- code_3dig %in% kbli_range
  
  if (!is.na(col_type)) {
    hit <- hit & grepl("final.?demand", cr[[col_type]], ignore.case = TRUE)
  }
  
  if (sum(hit) == 0) {
    warning("[get_final_demand_kbli] Tidak ada baris dengan kode ",
            paste(range(kbli_range), collapse = "-"),
            " dan Type = 'Final_Demand'.")
    return(NULL)
  }
  
  # --- Bangun output ---
  out <- data.frame(
    Code  = code_str[hit],
    Label = as.character(cr[[col_name]][hit]),
    Type  = if (!is.na(col_type)) as.character(cr[[col_type]][hit]) else "Final_Demand",
    stringsAsFactors = FALSE
  )
  
  # Urutkan berdasarkan kode numerik
  out <- out[order(as.numeric(gsub("[^0-9]", "", out$Code))), ]
  rownames(out) <- NULL
  out
}

#' Find row alias in matrix or data frame rownames
#'
#' Searches for the first row name that matches one of the provided aliases,
#' tolerating differences in capitalization and leading/trailing spaces.
#'
#' @param data A matrix or data frame with row names.
#' @param aliases Character vector. Candidate row names.
#'
#' @return The first matching row name, or `NULL` if none is found.
#'
#' @keywords internal
find_row_alias <- function(data, aliases) {
  available_rows <- trimws(tolower(rownames(data)))
  aliases_clean  <- trimws(tolower(aliases))
  idx <- match(aliases_clean, available_rows)
  pos <- which(!is.na(idx))
  if (length(pos) == 0) return(NULL)
  aliases[pos[1]]
}

#' Validate Input-Output data with comprehensive exploded report
#'
#' Checks dimensions, sector names, data types, missing values, non‑negativity
#' (for IC and labour only), land proportions, land use table consistency,
#' growth rates, and the fundamental IO identity (warning only).
#' Prints a detailed validation report; stops only on critical failures.
#'
#' @param sector A data frame or tibble with at least two columns:
#'   sector name and category.
#' @param intermediate_consumption A numeric matrix of intermediate
#'   consumption (Sector x Sector).
#' @param final_demand A numeric matrix of final demand
#'   (Sector x Final Demand component).
#' @param added_value A numeric matrix of added value
#'   (Component x Sector).
#' @param labour A vector, one-column matrix, or one-column data frame/tibble
#'   containing labour per sector.
#' @param land_proportion A numeric matrix of land proportion
#'   (Sector x Land Cover Class).
#' @param landuse_table Optional data frame or tibble with at least columns
#'   "LC" (land cover name) and "area" (hectares). Number of rows must
#'   equal the number of columns of `land_proportion`. If `NULL` (default),
#'   the land use checks are reported as `SKIP` and not run.
#' @param growth_rate Optional numeric vector of length `n_sec` containing
#'   sectoral growth rates (in decimal, e.g., 0.02 for 2%). If `NULL`
#'   (default), the growth rate checks are reported as `SKIP` and not run.
#' @param tolerance_io Numeric; maximum allowed absolute relative difference
#'   for the IO identity. Default 0.01 (1%).
#' @param stop_on_fail Logical; if `TRUE` (default), stops on any `FAIL`.
#'
#' @return A tibble with validation results (invisibly if all pass).
#' @export
validate_io_data <- function(sector,
                             intermediate_consumption,
                             final_demand,
                             added_value,
                             labour,
                             land_proportion,
                             landuse_table = NULL,
                             growth_rate = NULL,
                             tolerance_io = 0.01,
                             stop_on_fail = TRUE) {
  
  # Helper functions 
  are_auto_names <- function(nms) {
    if (is.null(nms)) return(TRUE)
    default_pattern <- grepl("^(?:\\.\\.[0-9]+|\\.\\.\\.[0-9]+|[A-Za-z]+\\.?[0-9]+)$", nms)
    if (all(default_pattern)) return(TRUE)
    suppressWarnings({
      nums <- as.numeric(nms)
      if (!anyNA(nums)) return(TRUE)
    })
    FALSE
  }
  
  align_dimnames <- function(mat, expected_names, dim = c("row", "col")) {
    dim <- match.arg(dim)
    current_names <- if (dim == "row") rownames(mat) else colnames(mat)
    
    if (is.null(current_names) || are_auto_names(current_names)) {
      if (dim == "row") rownames(mat) <- expected_names
      else colnames(mat) <- expected_names
    } else {
      if (!identical(sort(current_names), sort(expected_names))) {
        stop(sprintf(
          "Dimension names on %s do not match sector list. Current names: %s",
          dim, paste(current_names, collapse = ", ")
        ))
      }
      if (dim == "row") {
        mat <- mat[expected_names, , drop = FALSE]
      } else {
        mat <- mat[, expected_names, drop = FALSE]
      }
    }
    mat
  }
  
  # Reporting framework
  report <- list()
  
  add_check <- function(component, check, status, details = NA_character_) {
    report <<- c(report, list(tibble::tibble(
      Component = component,
      Check = check,
      Status = status,
      Details = details
    )))
  }
  
  # Matrix validation helper
  validate_and_report_matrix <- function(mat, nrow_expected, ncol_expected,
                                         mat_name, check_negative) {
    # 1. Is matrix
    if (!is.matrix(mat)) {
      add_check(mat_name, "Is a matrix", "FAIL", "Object is not a matrix.")
      add_check(mat_name, "Rows match expected", "FAIL", "Skipped (not a matrix)")
      if (!is.null(ncol_expected)) {
        add_check(mat_name, "Columns match expected", "FAIL", "Skipped (not a matrix)")
      }
      add_check(mat_name, "Is numeric", "FAIL", "Skipped (not a matrix)")
      add_check(mat_name, "No missing (NA) values", "FAIL", "Skipped (not a matrix)")
      if (check_negative) {
        add_check(mat_name, "No negative values", "FAIL", "Skipped (not a matrix)")
      }
      return(invisible(FALSE))
    }
    add_check(mat_name, "Is a matrix", "PASS", NA)
    
    # 2. Rows
    if (nrow(mat) != nrow_expected) {
      add_check(mat_name, sprintf("Rows match expected (%d)", nrow_expected),
                "FAIL", sprintf("Has %d rows.", nrow(mat)))
    } else {
      add_check(mat_name, sprintf("Rows match expected (%d)", nrow_expected),
                "PASS", NA)
    }
    
    # 3. Columns 
    if (!is.null(ncol_expected)) {
      if (ncol(mat) != ncol_expected) {
        add_check(mat_name, sprintf("Columns match expected (%d)", ncol_expected),
                  "FAIL", sprintf("Has %d columns.", ncol(mat)))
      } else {
        add_check(mat_name, sprintf("Columns match expected (%d)", ncol_expected),
                  "PASS", NA)
      }
    }
    
    # 4. Numeric
    if (!is.numeric(mat)) {
      add_check(mat_name, "Is numeric", "FAIL",
                sprintf("Is type: %s", paste(class(mat), collapse = ", ")))
      add_check(mat_name, "No missing (NA) values", "FAIL", "Skipped (not numeric)")
      if (check_negative) {
        add_check(mat_name, "No negative values", "FAIL", "Skipped (not numeric)")
      }
      return(invisible(FALSE))
    }
    add_check(mat_name, "Is numeric", "PASS", NA)
    
    # 5. NA
    if (any(is.na(mat))) {
      add_check(mat_name, "No missing (NA) values", "FAIL",
                sprintf("Has %d NA(s).", sum(is.na(mat))))
    } else {
      add_check(mat_name, "No missing (NA) values", "PASS", NA)
    }
    
    # 6. Negative 
    if (check_negative) {
      if (any(mat < 0, na.rm = TRUE)) {
        add_check(mat_name, "No negative values", "FAIL",
                  sprintf("Has %d negative value(s).", sum(mat < 0, na.rm = TRUE)))
      } else {
        add_check(mat_name, "No negative values", "PASS", NA)
      }
    }
    
    invisible(TRUE)
  }
  
  
  # A. Sector ---------------------------------------------------------------
  if (!is.data.frame(sector) || ncol(sector) < 2) {
    add_check("sector", "Is a data frame with ≥2 columns", "FAIL",
              "Must be a data frame or tibble with at least 2 columns.")
  } else {
    add_check("sector", "Is a data frame with ≥2 columns", "PASS")
  }
  
  sector_names <- as.character(sector[[1]])
  n_sec <- length(sector_names)
  
  # Unique sector names
  if (any(duplicated(sector_names))) {
    dup <- paste(sector_names[duplicated(sector_names)], collapse = ", ")
    add_check("sector", "Unique sector names", "FAIL",
              paste("Duplicates found:", dup))
  } else {
    add_check("sector", "Unique sector names", "PASS")
  }
  
  # Non-empty and non-NA sector names
  if (any(is.na(sector_names) | sector_names == "")) {
    add_check("sector", "Sector names are non‑empty and non‑NA", "FAIL",
              "Empty or NA names found.")
  } else {
    add_check("sector", "Sector names are non‑empty and non‑NA", "PASS")
  }
  
  
  # B. Intermediate consumption ---------------------------------------------
  intermediate_consumption <- align_dimnames(intermediate_consumption, sector_names, "row")
  intermediate_consumption <- align_dimnames(intermediate_consumption, sector_names, "col")
  validate_and_report_matrix(intermediate_consumption, n_sec, n_sec,
                             "intermediate_consumption", check_negative = TRUE)
  
  
  # C. Final demand ---------------------------------------------------------
  n_fd <- ncol(final_demand)
  if (n_fd < 1) {
    add_check("final_demand", "At least one column", "FAIL",
              "Must have at least one column.")
  } else {
    add_check("final_demand", "At least one column", "PASS")
  }
  
  final_demand <- align_dimnames(final_demand, sector_names, "row")
  validate_and_report_matrix(final_demand, n_sec, n_fd,
                             "final_demand", check_negative = FALSE)
  
  
  # D. Added value ----------------------------------------------------------
  n_av <- nrow(added_value)
  if (n_av < 1) {
    add_check("added_value", "At least one row", "FAIL",
              "Must have at least one row.")
  } else {
    add_check("added_value", "At least one row", "PASS")
  }
  
  added_value <- align_dimnames(added_value, sector_names, "col")
  validate_and_report_matrix(added_value, n_av, n_sec,
                             "added_value", check_negative = FALSE)
  
  
  # E. Labour ---------------------------------------------------------------
  labour_vec <- NULL
  coercion_error <- NULL
  
  if (is.matrix(labour)) {
    if (ncol(labour) == 1) {
      labour_vec <- as.numeric(labour[, 1])
    } else {
      coercion_error <- "Matrix has more than one column"
    }
  } else if (is.data.frame(labour)) {
    if (ncol(labour) == 1) {
      labour_vec <- as.numeric(labour[[1]])
    } else {
      coercion_error <- "Data frame has more than one column"
    }
  } else if (is.vector(labour)) {
    labour_vec <- as.numeric(labour)
  } else {
    coercion_error <- paste("Unsupported type:", class(labour)[1])
  }
  
  if (!is.null(coercion_error)) {
    add_check("labour", sprintf("Length matches number of sectors (%d)", n_sec),
              "FAIL", paste("Coercion failed:", coercion_error))
    add_check("labour", "No missing (NA) values",
              "FAIL", paste("Coercion failed:", coercion_error))
    add_check("labour", "No negative values",
              "FAIL", paste("Coercion failed:", coercion_error))
  } else {
    # Length 
    if (length(labour_vec) != n_sec) {
      add_check("labour", sprintf("Length matches number of sectors (%d)", n_sec),
                "FAIL", sprintf("Length: %d", length(labour_vec)))
    } else {
      add_check("labour", sprintf("Length matches number of sectors (%d)", n_sec), "PASS")
    }
    
    # Missing values 
    if (any(is.na(labour_vec))) {
      na_count <- sum(is.na(labour_vec))
      add_check("labour", "No missing (NA) values", "FAIL",
                sprintf("Contains %d NA(s).", na_count))
    } else {
      add_check("labour", "No missing (NA) values", "PASS")
    }
    
    # Negative values 
    if (any(labour_vec < 0, na.rm = TRUE)) {
      neg_count <- sum(labour_vec < 0, na.rm = TRUE)
      add_check("labour", "No negative values", "FAIL",
                sprintf("Contains %d negative value(s).", neg_count))
    } else {
      add_check("labour", "No negative values", "PASS")
    }
  }
  
  # F. Land proportion ------------------------------------------------------
  land_proportion <- align_dimnames(land_proportion, sector_names, "row")
  validate_and_report_matrix(land_proportion, n_sec, NULL,
                             "land_proportion", check_negative = FALSE)
  
  # Column sums = 1
  if (is.matrix(land_proportion) && is.numeric(land_proportion) &&
      nrow(land_proportion) == n_sec) {
    col_sums <- colSums(land_proportion)
    if (any(abs(col_sums - 1) > 1e-6)) {
      bad <- paste(which(abs(col_sums - 1) > 1e-6), collapse = ", ")
      add_check("land_proportion", "Column sums equal 1", "FAIL",
                paste("Problem columns:", bad))
    } else {
      add_check("land_proportion", "Column sums equal 1", "PASS")
    }
    
    # Values in [0,1]
    if (any(land_proportion < 0 | land_proportion > 1, na.rm = TRUE)) {
      add_check("land_proportion", "All values in [0,1]", "FAIL",
                "Values outside range found.")
    } else {
      add_check("land_proportion", "All values in [0,1]", "PASS")
    }
  } else {
    add_check("land_proportion", "Column sums equal 1", "FAIL",
              "Skipped due to prior errors.")
    add_check("land_proportion", "All values in [0,1]", "FAIL",
              "Skipped due to prior errors.")
  }
  
  
  # G. Landuse table --------------------------------------------------------
  n_lc <- ncol(land_proportion) 
  
  if (is.null(landuse_table)) {
    add_check("landuse_table", "Supplied", "SKIP",
              "Not supplied; land use checks skipped.")
  } else if (!is.data.frame(landuse_table)) {
    add_check("landuse_table", "Is a data frame", "FAIL", "Not a data frame/tibble.")
  } else if (ncol(landuse_table) < 2) {
    add_check("landuse_table", "Has at least 2 columns (LC, area)", "FAIL",
              "Only ", ncol(landuse_table), " columns found.")
  } else {
    add_check("landuse_table", "Is a data frame", "PASS")
    add_check("landuse_table", "Has at least 2 columns (LC, area)", "PASS")
    
    # Check required columns exist
    required_cols <- c("LC", "area")
    missing <- required_cols[!required_cols %in% colnames(landuse_table)]
    if (length(missing) > 0) {
      add_check("landuse_table", "Contains columns 'LC' and 'area'", "FAIL",
                paste("Missing:", paste(missing, collapse = ", ")))
    } else {
      add_check("landuse_table", "Contains columns 'LC' and 'area'", "PASS")
    }
    
    # Rows match land cover columns
    if (nrow(landuse_table) != n_lc) {
      add_check("landuse_table", sprintf("Rows match land cover count (%d)", n_lc),
                "FAIL", sprintf("Has %d rows.", nrow(landuse_table)))
    } else {
      add_check("landuse_table", sprintf("Rows match land cover count (%d)", n_lc),
                "PASS")
    }
    
    # Landuse name: unique, non-NA, non-empty
    lc_vals <- as.character(landuse_table[["LC"]])
    if (any(is.na(lc_vals) | lc_vals == "")) {
      add_check("landuse_table", "Landuse name are non‑empty and non‑NA", "FAIL",
                "Empty or NA LC found.")
    } else if (any(duplicated(lc_vals))) {
      dup <- paste(lc_vals[duplicated(lc_vals)], collapse = ", ")
      add_check("landuse_table", "Landuse name are unique", "FAIL",
                paste("Duplicates:", dup))
    } else {
      add_check("landuse_table", "Landuse name are unique and non‑NA", "PASS")
    }
    
    # Area: numeric, positive, no NA
    area_vals <- landuse_table[["area"]]
    if (!is.numeric(area_vals)) {
      add_check("landuse_table", "Area is numeric", "FAIL",
                paste("Type:", class(area_vals)[1]))
    } else {
      add_check("landuse_table", "Area is numeric", "PASS")
      if (any(is.na(area_vals))) {
        add_check("landuse_table", "Area has no NA", "FAIL",
                  "Contains NA values.")
      } else {
        add_check("landuse_table", "Area has no NA", "PASS")
        if (any(area_vals <= 0)) {
          add_check("landuse_table", "Area is positive", "FAIL",
                    "Contains zero or negative values.")
        } else {
          add_check("landuse_table", "Area is positive", "PASS")
        }
      }
    }
    
    # Check that land_proportion columns match Landuse name
    lp_colnames <- colnames(land_proportion)
    if (!is.null(lp_colnames) && !are_auto_names(lp_colnames)) {
      if (!identical(sort(lp_colnames), sort(lc_vals))) {
        add_check("landuse_table", "Land cover names match land_proportion columns", "FAIL",
                  "Column names of land_proportion do not match landuse name.")
      } else {
        add_check("landuse_table", "Land cover names match land_proportion columns", "PASS")
      }
    } else {
      add_check("landuse_table", "Land cover names match land_proportion columns", "WARN")
    }
  }
  
  # H. Growth rate ----------------------------------------------------------
  if (is.null(growth_rate)) {
    add_check("growth_rate", "Supplied", "SKIP",
              "Not supplied; growth rate checks skipped.")
  } else if (!is.numeric(growth_rate)) {
    add_check("growth_rate", "Is numeric", "FAIL",
              paste("Type:", class(growth_rate)[1]))
  } else if (length(growth_rate) != n_sec) {
    add_check("growth_rate", sprintf("Length matches sectors (%d)", n_sec),
              "FAIL", sprintf("Length: %d", length(growth_rate)))
  } else {
    add_check("growth_rate", "Is numeric", "PASS")
    add_check("growth_rate", sprintf("Length matches sectors (%d)", n_sec),
              "PASS")
    if (any(is.na(growth_rate))) {
      add_check("growth_rate", "No NA values", "FAIL", "Contains NA values.")
    } else {
      add_check("growth_rate", "No NA values", "PASS")
    }
    if (any(growth_rate < 0)) {
      neg_idx <- which(growth_rate < 0)
      add_check("growth_rate", "Non‑negative values", "WARN",
                sprintf("%d sektor dengan growth rate negatif (wajar untuk analisis deskriptif): %s",
                        length(neg_idx),
                        paste(sector_names[neg_idx][1:min(5, length(neg_idx))], collapse = ", ")))
    } else {
      add_check("growth_rate", "Non‑negative values", "PASS")
    }
    if (any(growth_rate > 1)) {
      add_check("growth_rate", "Plausible range (≤1)", "WARN",
                "Some growth rates exceed 100%.")
    } else {
      add_check("growth_rate", "Plausible range (≤1)", "PASS")
    }
  }
  
  # I. Fundamental IO identity ----------------------------------------------
  if (is.matrix(intermediate_consumption) && is.numeric(intermediate_consumption) &&
      is.matrix(final_demand) && is.numeric(final_demand) &&
      is.matrix(added_value) && is.numeric(added_value) &&
      nrow(intermediate_consumption) == n_sec &&
      nrow(final_demand) == n_sec &&
      ncol(added_value) == n_sec) {
    
    row_ic <- rowSums(intermediate_consumption)
    row_fd <- rowSums(final_demand)
    row_output <- row_ic + row_fd
    
    col_ic <- colSums(intermediate_consumption)
    col_av <- colSums(added_value)
    col_input <- col_ic + col_av
    
    denom <- pmax(abs(row_output), abs(col_input), 1e-9)
    rel_diff <- abs(row_output - col_input) / denom
    
    if (any(rel_diff > tolerance_io)) {
      bad <- which(rel_diff > tolerance_io)
      details <- sprintf(
        "Sectors exceeding %s%% tolerance: %s; Relative differences: %s",
        round(tolerance_io * 100, 2),
        paste(sector_names[bad], collapse = ", "),
        paste(signif(rel_diff[bad], 4), collapse = ", ")
      )
      add_check("Global", "IO identity (row output = column input)", "WARN", details)
    } else {
      add_check("Global", "IO identity (row output = column input)", "PASS")
    }
  } else {
    add_check("Global", "IO identity (row output = column input)", "FAIL",
              "Skipped due to earlier matrix errors.")
  }
  
  
  # J. Land‑based consistency -----------------------------------------------
  if ("Berbasis_Lahan" %in% colnames(sector)) {
    land_based <- sector$Berbasis_Lahan == "Ya"
    if (is.matrix(land_proportion) && nrow(land_proportion) == n_sec) {
      row_sums_land <- rowSums(land_proportion)
      
      zero_land <- which(land_based & row_sums_land == 0)
      if (length(zero_land) > 0) {
        details <- sprintf("Sectors: %s", paste(sector_names[zero_land], collapse = ", "))
        add_check("sector/land", "Land‑based sectors have positive land", "WARN", details)
      }
      
      pos_land <- which(!land_based & row_sums_land > 0)
      if (length(pos_land) > 0) {
        details <- sprintf("Sectors: %s", paste(sector_names[pos_land], collapse = ", "))
        add_check("sector/land", "Non‑land‑based sectors have zero land", "WARN", details)
      }
    }
  }
  
  
  # Prepare report ----------------------------------------------------------
  report_tbl <- dplyr::bind_rows(report)
  has_fail <- any(report_tbl$Status == "FAIL")
  
  if (has_fail && stop_on_fail) {
    fail_detail <- report_tbl %>%
      dplyr::filter(Status == "FAIL") %>%
      dplyr::mutate(msg = sprintf("  [%s] %s: %s", Component, Check, Details)) %>%
      dplyr::pull(msg)
    stop(
      paste(
        "Validation FAILED:",
        paste(fail_detail, collapse = "\n"),
        sep = "\n"
      ),
      call. = FALSE
    )
  }
  if (!has_fail) {
    message("All critical checks passed. ", n_sec, " sectors confirmed consistent.")
  } else {
    message("Validation completed with failures (stop_on_fail = FALSE).")
  }
  invisible(report_tbl)
}

#' Extract metadata from Input-Output components
#'
#' For each component (sector, intermediate_consumption, final_demand,
#' added_value, labour, land_proportion, landuse_table, growth_rate),
#' this function returns a tidy tibble with descriptive metadata:
#' - class, dimensions, missing values, min/max, names, hardcoded descriptions,
#'   and user‑provided units.
#'
#' @param sector A data frame/tibble with sector names in first column.
#' @param intermediate_consumption Numeric matrix.
#' @param final_demand Numeric matrix.
#' @param added_value Numeric matrix.
#' @param labour Vector, 1-column matrix, or 1-column data frame.
#' @param land_proportion Numeric matrix.
#' @param landuse_table Data frame/tibble with "LC" and "area".
#' @param growth_rate Numeric vector.
#' @param sector_units Character string for sector units (default NA).
#' @param ic_units Character string for intermediate consumption units (default NA).
#' @param fd_units Character string for final demand units (default NA).
#' @param av_units Character string for added value units (default NA).
#' @param labour_units Character string for labour units (default NA).
#' @param lp_units Character string for land proportion units (default NA).
#' @param lu_units Character string for landuse table units (default NA).
#' @param gr_units Character string for growth rate units (default NA).
#'
#' @return A list with two elements:
#'   \item{metadata}{A tibble with one row per component and columns for key attributes including Description and Units.}
#'   \item{details}{A list containing more detailed metadata for each component (e.g., names, per‑column summaries).}
#' @export
get_io_metadata <- function(sector,
                            intermediate_consumption,
                            final_demand,
                            added_value,
                            labour,
                            land_proportion,
                            landuse_table,
                            growth_rate,
                            sector_units = NA_character_,
                            ic_units = NA_character_,
                            fd_units = NA_character_,
                            av_units = NA_character_,
                            labour_units = NA_character_,
                            lp_units = NA_character_,
                            lu_units = NA_character_,
                            gr_units = NA_character_) {
  
  # Helper
  safe_attr <- function(obj, attr, default = NA) {
    tryCatch({
      val <- attr(obj, attr)
      if (is.null(val)) default else val
    }, error = function(e) default)
  }
  
  name_summary <- function(nms, max_show = 5) {
    if (is.null(nms) || length(nms) == 0) return("No names")
    n <- length(nms)
    if (n <= max_show) {
      paste(nms, collapse = ", ")
    } else {
      paste(paste(head(nms, max_show), collapse = ", "), "... and", n - max_show, "more")
    }
  }
  details <- list()
  
  # 1. Sector
  sector_meta <- list(
    class = class(sector)[1],
    nrow = if (is.data.frame(sector)) nrow(sector) else NA,
    ncol = if (is.data.frame(sector)) ncol(sector) else NA,
    sector_names = if (is.data.frame(sector) && ncol(sector) >= 1) name_summary(as.character(sector[[1]])) else NA,
    n_sectors = if (is.data.frame(sector) && ncol(sector) >= 1) length(unique(sector[[1]])) else NA,
    description = "Master sector list with categories and land-use flags",
    units = sector_units
  )
  details$sector <- sector_meta
  
  # 2. Intermediate consumption
  ic_meta <- list(
    class = class(intermediate_consumption)[1],
    is_matrix = is.matrix(intermediate_consumption),
    dim = if (is.matrix(intermediate_consumption)) dim(intermediate_consumption) else NA,
    rownames = if (is.matrix(intermediate_consumption)) name_summary(rownames(intermediate_consumption)) else NA,
    colnames = if (is.matrix(intermediate_consumption)) name_summary(colnames(intermediate_consumption)) else NA,
    n_na = if (is.matrix(intermediate_consumption) && is.numeric(intermediate_consumption)) sum(is.na(intermediate_consumption)) else NA,
    min = if (is.matrix(intermediate_consumption) && is.numeric(intermediate_consumption)) min(intermediate_consumption, na.rm = TRUE) else NA,
    max = if (is.matrix(intermediate_consumption) && is.numeric(intermediate_consumption)) max(intermediate_consumption, na.rm = TRUE) else NA,
    mean = if (is.matrix(intermediate_consumption) && is.numeric(intermediate_consumption)) mean(intermediate_consumption, na.rm = TRUE) else NA,
    description = "Intermediate consumption matrix (Sector × Sector)",
    units = ic_units
  )
  details$intermediate_consumption <- ic_meta
  
  # 3. Final demand
  fd_meta <- list(
    class = class(final_demand)[1],
    is_matrix = is.matrix(final_demand),
    dim = if (is.matrix(final_demand)) dim(final_demand) else NA,
    rownames = if (is.matrix(final_demand)) name_summary(rownames(final_demand)) else NA,
    colnames = if (is.matrix(final_demand)) name_summary(colnames(final_demand)) else NA,
    n_na = if (is.matrix(final_demand) && is.numeric(final_demand)) sum(is.na(final_demand)) else NA,
    min = if (is.matrix(final_demand) && is.numeric(final_demand)) min(final_demand, na.rm = TRUE) else NA,
    max = if (is.matrix(final_demand) && is.numeric(final_demand)) max(final_demand, na.rm = TRUE) else NA,
    mean = if (is.matrix(final_demand) && is.numeric(final_demand)) mean(final_demand, na.rm = TRUE) else NA,
    description = "Final demand matrix (Sector × Final Demand Components)",
    units = fd_units
  )
  details$final_demand <- fd_meta
  
  # 4. Added value
  av_meta <- list(
    class = class(added_value)[1],
    is_matrix = is.matrix(added_value),
    dim = if (is.matrix(added_value)) dim(added_value) else NA,
    rownames = if (is.matrix(added_value)) name_summary(rownames(added_value)) else NA,
    colnames = if (is.matrix(added_value)) name_summary(colnames(added_value)) else NA,
    n_na = if (is.matrix(added_value) && is.numeric(added_value)) sum(is.na(added_value)) else NA,
    min = if (is.matrix(added_value) && is.numeric(added_value)) min(added_value, na.rm = TRUE) else NA,
    max = if (is.matrix(added_value) && is.numeric(added_value)) max(added_value, na.rm = TRUE) else NA,
    mean = if (is.matrix(added_value) && is.numeric(added_value)) mean(added_value, na.rm = TRUE) else NA,
    description = "Value added matrix (Components × Sector)",
    units = av_units
  )
  details$added_value <- av_meta
  
  # 5. Labour
  labour_vec <- NULL
  if (is.matrix(labour) && ncol(labour) == 1) {
    labour_vec <- as.numeric(labour[, 1])
  } else if (is.data.frame(labour) && ncol(labour) == 1) {
    labour_vec <- as.numeric(labour[[1]])
  } else if (is.vector(labour)) {
    labour_vec <- as.numeric(labour)
  }
  labour_meta <- list(
    class = class(labour)[1],
    length = length(labour),
    is_numeric = is.numeric(labour_vec),
    n_na = if (!is.null(labour_vec)) sum(is.na(labour_vec)) else NA,
    min = if (!is.null(labour_vec)) min(labour_vec, na.rm = TRUE) else NA,
    max = if (!is.null(labour_vec)) max(labour_vec, na.rm = TRUE) else NA,
    mean = if (!is.null(labour_vec)) mean(labour_vec, na.rm = TRUE) else NA,
    sum = if (!is.null(labour_vec)) sum(labour_vec, na.rm = TRUE) else NA,
    description = "Labour employment per sector",
    units = labour_units
  )
  details$labour <- labour_meta
  
  # 6. Land proportion
  lp_meta <- list(
    class = class(land_proportion)[1],
    is_matrix = is.matrix(land_proportion),
    dim = if (is.matrix(land_proportion)) dim(land_proportion) else NA,
    rownames = if (is.matrix(land_proportion)) name_summary(rownames(land_proportion)) else NA,
    colnames = if (is.matrix(land_proportion)) name_summary(colnames(land_proportion)) else NA,
    n_na = if (is.matrix(land_proportion) && is.numeric(land_proportion)) sum(is.na(land_proportion)) else NA,
    min = if (is.matrix(land_proportion) && is.numeric(land_proportion)) min(land_proportion, na.rm = TRUE) else NA,
    max = if (is.matrix(land_proportion) && is.numeric(land_proportion)) max(land_proportion, na.rm = TRUE) else NA,
    mean = if (is.matrix(land_proportion) && is.numeric(land_proportion)) mean(land_proportion, na.rm = TRUE) else NA,
    description = "Land proportion matrix (Sector × Land Cover Class)",
    units = lp_units
  )
  details$land_proportion <- lp_meta
  
  # 7. Landuse table
  if (is.data.frame(landuse_table)) {
    landuse_meta <- list(
      class = class(landuse_table)[1],
      nrow = nrow(landuse_table),
      ncol = ncol(landuse_table),
      has_LC = "LC" %in% colnames(landuse_table),
      has_area = "area" %in% colnames(landuse_table),
      LC_summary = if ("LC" %in% colnames(landuse_table)) name_summary(as.character(landuse_table$LC)) else NA,
      area_min = if ("area" %in% colnames(landuse_table) && is.numeric(landuse_table$area)) min(landuse_table$area, na.rm = TRUE) else NA,
      area_max = if ("area" %in% colnames(landuse_table) && is.numeric(landuse_table$area)) max(landuse_table$area, na.rm = TRUE) else NA,
      area_sum = if ("area" %in% colnames(landuse_table) && is.numeric(landuse_table$area)) sum(landuse_table$area, na.rm = TRUE) else NA,
      n_na_area = if ("area" %in% colnames(landuse_table)) sum(is.na(landuse_table$area)) else NA,
      description = "Land use table (Land Cover Class × Area)",
      units = lu_units
    )
  } else {
    landuse_meta <- list(
      class = class(landuse_table)[1],
      error = "Not a data frame",
      description = "Land use table (Land Cover Class × Area)",
      units = lu_units
    )
  }
  details$landuse_table <- landuse_meta
  
  # 8. Growth rate
  growth_meta <- list(
    class = class(growth_rate)[1],
    length = length(growth_rate),
    is_numeric = is.numeric(growth_rate),
    n_na = if (is.numeric(growth_rate)) sum(is.na(growth_rate)) else NA,
    min = if (is.numeric(growth_rate)) min(growth_rate, na.rm = TRUE) else NA,
    max = if (is.numeric(growth_rate)) max(growth_rate, na.rm = TRUE) else NA,
    mean = if (is.numeric(growth_rate)) mean(growth_rate, na.rm = TRUE) else NA,
    sum = if (is.numeric(growth_rate)) sum(growth_rate, na.rm = TRUE) else NA,
    description = "Sectoral growth rates (annual, decimal)",
    units = gr_units
  )
  details$growth_rate <- growth_meta
  
  # Build summary table
  metadata_tbl <- tibble::tibble(
    Component = names(details),
    Class = sapply(details, function(x) if ("class" %in% names(x)) x$class else NA),
    Description = sapply(details, function(x) if ("description" %in% names(x)) x$description else NA),
    Units = sapply(details, function(x) if ("units" %in% names(x)) x$units else NA),
    Rows = sapply(details, function(x) {
      if ("dim" %in% names(x) && length(x$dim) == 2) x$dim[1]
      else if ("nrow" %in% names(x)) x$nrow
      else if ("length" %in% names(x)) x$length
      else NA
    }),
    Cols = sapply(details, function(x) {
      if ("dim" %in% names(x) && length(x$dim) == 2) x$dim[2]
      else if ("ncol" %in% names(x)) x$ncol
      else NA
    }),
    N_NA = sapply(details, function(x) if ("n_na" %in% names(x)) x$n_na else NA),
    Min = sapply(details, function(x) if ("min" %in% names(x)) x$min else NA),
    Max = sapply(details, function(x) if ("max" %in% names(x)) x$max else NA),
    Mean = sapply(details, function(x) if ("mean" %in% names(x)) x$mean else NA),
    Names_Summary = sapply(details, function(x) {
      if ("sector_names" %in% names(x)) x$sector_names
      else if ("rownames" %in% names(x)) x$rownames
      else if ("colnames" %in% names(x)) x$colnames
      else if ("LC_summary" %in% names(x)) x$LC_summary
      else NA
    })
  )
  
  list(
    metadata = metadata_tbl,
    details = details
  )
}

#' Save preprocessing data to RDS
#'
#' Saves the input and validation results into an RDS file so that the
#' preprocessing stage can be reloaded before running the core analysis.
#'
#' @param io_preprocessing List containing preprocessed input data.
#' @param output_dir Character. Directory to save the RDS file.
#'   Default is `"inst/extdata/output"`.
#'
#' @return Invisibly returns the output directory.
#' @export
save_preprocessing_data <- function(io_preprocessing,
                                    output_dir = "inst/extdata/output") {
  dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
  saveRDS(io_preprocessing,
          file = file.path(output_dir, "descriptive_input_preprocessing.rds"))
  invisible(output_dir)
}

#' Check Input-Output balance
#'
#' Computes total input and total output per sector, the difference, and
#' balance status based on a given tolerance.
#'
#' @param intermediate_consumption_m Numeric matrix of intermediate consumption.
#' @param final_demand_m Numeric matrix of final demand.
#' @param added_value_m Numeric matrix of added value.
#' @param sector_names Character vector of sector names. Optional; if `NULL`,
#'   column names of `intermediate_consumption_m` are used.
#' @param tolerance_percent Numeric. Threshold for balance check in percent
#'   (default = 1).
#' @param tolerance_value Numeric. Not used; kept for backward compatibility.
#'
#' @return A list with aggregate values (`status`, `total_input`, `total_output`,
#'   `gap`, `gap_percent`) and per-sector details (`balance_detail`,
#'   `total_input_per_sector`, `total_output_per_sector`, `gap_per_sector`,
#'   `gap_percent_per_sector`).
#'
#' @examples
#' \dontrun{
#' bal <- check_io_balance(ic, fd, av, sector_names = sector$name)
#' }
#'
#' @export
check_io_balance <- function(intermediate_consumption_m,
                             final_demand_m,
                             added_value_m,
                             sector_names = NULL,
                             tolerance_percent = 1,
                             tolerance_value = 1) {
  if (!is.matrix(intermediate_consumption_m)) stop("intermediate_consumption_m must be a matrix")
  if (!is.matrix(final_demand_m)) stop("final_demand_m must be a matrix")
  if (!is.matrix(added_value_m)) stop("added_value_m must be a matrix")
  
  total_output <- rowSums(intermediate_consumption_m, na.rm = TRUE) +
    rowSums(final_demand_m, na.rm = TRUE)
  component <- get_added_value_components(intermediate_consumption_m, added_value_m)
  total_input <- component$total_input
  
  gap_per_sector <- total_input - total_output
  gap_percent_per_sector <- ifelse(total_output == 0, 0,
                                   abs(gap_per_sector / total_output) * 100)
  sector_status <- ifelse(gap_percent_per_sector <= tolerance_percent,
                          "BALANCED", "NOT BALANCED")
  
  if (is.null(sector_names)) {
    sector_names <- colnames(intermediate_consumption_m)
    if (is.null(sector_names))
      sector_names <- paste0("Sector ", seq_len(ncol(intermediate_consumption_m)))
  }
  
  balance_detail <- tibble::tibble(
    Sector = sector_names,
    Total_Input = total_input,
    Total_Output = total_output,
    Difference = gap_per_sector,
    Difference_Percent = gap_percent_per_sector,
    Status = sector_status
  )
  
  overall_input <- sum(total_input, na.rm = TRUE)
  overall_output <- sum(total_output, na.rm = TRUE)
  overall_gap <- overall_input - overall_output
  overall_gap_percent <- ifelse(overall_output == 0, 0,
                                round(abs(overall_gap / overall_output) * 100, 2))
  status <- if (overall_gap_percent <= tolerance_percent) "BALANCED" else "NOT BALANCED"
  
  list(status = status,
       total_input = overall_input,
       total_output = overall_output,
       gap = overall_gap,
       gap_percent = overall_gap_percent,
       tolerance_value = tolerance_value,
       tolerance_percent = tolerance_percent,
       balance_detail = balance_detail,
       total_input_per_sector = total_input,
       total_output_per_sector = total_output,
       gap_per_sector = gap_per_sector,
       gap_percent_per_sector = gap_percent_per_sector)
}

#' Compute technical coefficient matrix and Leontief inverse
#'
#' Computes the technical coefficient matrix (A) and the Leontief inverse
#' \eqn{(I - A)^{-1}} using validated added value components rather than
#' raw column sums.
#'
#' @param intermediate_consumption_m Numeric matrix of intermediate
#'   consumption (Sector x Sector).
#' @param added_value_m Numeric matrix of added value (Component x Sector).
#'
#' @return A list with elements:
#'   \item{A}{Technical coefficient matrix}
#'   \item{Leontief}{Leontief inverse matrix}
#'   \item{inverse_total_input}{Vector of inverse total input per sector}
#'
#' @details
#' Total input is computed using [get_added_value_components()], which
#' identifies only the relevant primary-input rows (compensation, surplus,
#' taxes, imports) instead of summing all rows of the added value matrix.
#'
#' @references
#' Miller, R.E. & Blair, P.D. (2009). *Input-Output Analysis: Foundations and
#' Extensions*. Eurostat (2008). *Manual of Supply, Use and Input-Output Tables*.
#'
#' @examples
#' \dontrun{
#' leontief_result <- compute_leontief(ic, av)
#' }
#'
#' @export
compute_leontief <- function(intermediate_consumption_m, added_value_m) {
  
  if (!is.matrix(intermediate_consumption_m)) stop("intermediate_consumption_m must be a matrix.")
  if (!is.matrix(added_value_m)) stop("added_value_m must be a matrix.")
  
  # Total input from validated added value components
  comp <- get_added_value_components(intermediate_consumption_m, added_value_m)
  total_input <- comp$total_input
  
  inverse_total_input <- 1 / total_input
  inverse_total_input[is.infinite(inverse_total_input)] <- 0
  
  t_input_inverse <- diag(inverse_total_input)
  A <- intermediate_consumption_m %*% t_input_inverse
  I <- diag(ncol(intermediate_consumption_m))
  Leontief <- solve(I - A)
  
  list(
    A = A,
    Leontief = Leontief,
    inverse_total_input = inverse_total_input
  )
}

#' Compute linkage indices and Leontief inverse
#'
#' Computes technical coefficient matrix (A), Leontief inverse, and
#' backward/forward linkage indices (direct, total, and index).
#'
#' @param intermediate_consumption_m Numeric matrix of intermediate consumption.
#' @param added_value_m Numeric matrix of added value.
#'
#' @param final_demand_m Optional sector-by-component matrix to check zero sales.
#' @return A list with elements: `A`, `Leontief`, `DFL`, `TFL`, `ITFL`,
#'   `DBL`, `TBL`, `ITBL`, `DIF_TFL_DFL`, `DIF_TBL_DBL`, and
#'   `inverse_total_input`.
#'
#' @details
#' This function calls [compute_leontief()] to obtain A and Leontief,
#' then computes direct and total backward/forward linkage.
#'
#' @references
#' Miller, R.E. & Blair, P.D. (2009). *Input-Output Analysis: Foundations and
#' Extensions*. Rasmussen, P.N. (1956). *Studies in Inter-sectoral Relations*.
#'
#' @examples
#' \dontrun{
#' linkage <- compute_linkage(ic, av)
#' }
#'
#' @export
compute_linkage <- function(intermediate_consumption_m, added_value_m, final_demand_m = NULL) {
  z <- intermediate_consumption_m
  inputs <- get_added_value_components(z, added_value_m)$total_input
  sales <- if (is.null(final_demand_m)) inputs else rowSums(z) + rowSums(final_demand_m)
  if (any(!is.finite(c(inputs, sales))) || any(c(inputs, sales) < 0)) {
    stop("Periksa nilai input dan output sektor yang hilang atau negatif.")
  }
  # Inspect individual flows because positive and negative entries can cancel.
  active <- inputs > 0 & sales > 0
  flows <- rowSums(abs(z)) + colSums(abs(z)) + colSums(abs(added_value_m))
  if (!is.null(final_demand_m)) flows <- flows + rowSums(abs(final_demand_m))
  invalid <- which(!active & flows > 0)
  if (length(invalid)) {
    stop("Input atau output nol dengan transaksi tercatat pada sektor ", paste(invalid, collapse = ", "))
  }
  if (!any(active)) stop("Tidak ada sektor aktif untuk menghitung indeks keterkaitan.")
  leontief_result <- compute_leontief(intermediate_consumption_m, added_value_m)
  
  A <- leontief_result$A
  Leontief <- leontief_result$Leontief
  inverse_total_input <- leontief_result$inverse_total_input

  dfl_value <- rowSums(A)
  tfl_value <- rowSums(Leontief)
  dbl_value <- colSums(A)
  tbl_value <- colSums(Leontief)

  # The inverse has a unit diagonal even for empty sectors. Keep its shape
  # for projection, but exclude those identity entries from both benchmarks.
  dfl_value[!active] <- tfl_value[!active] <- NA_real_
  dbl_value[!active] <- tbl_value[!active] <- NA_real_
  itfl_value <- tfl_value / mean(tfl_value[active])
  itbl_value <- tbl_value / mean(tbl_value[active])

  list(
    A = A,
    Leontief = Leontief,
    DFL = dfl_value,
    TFL = tfl_value,
    ITFL = itfl_value,
    DIF_TFL_DFL = abs(tfl_value - dfl_value),
    DBL = dbl_value,
    TBL = tbl_value,
    ITBL = itbl_value,
    DIF_TBL_DBL = abs(tbl_value - dbl_value),
    inverse_total_input = inverse_total_input
  )
}

#' Create linkage table
#'
#' Creates a tibble containing direct, total, and index linkage values for
#' each sector.
#'
#' @param sector A data frame or tibble with at least two columns:
#'   sector name and category.
#' @param linkage_result A list returned by [compute_linkage()].
#'
#' @return A tibble with columns: ID, SECTOR, CATEGORY, DFL, TFL, ITFL,
#'   DBL, TBL, ITBL, |TFL-DFL|, |TBL-DBL|.
#'
#' @export
create_linkages_table <- function(sector, linkage_result) {
  tibble::tibble(
    ID = seq_len(nrow(sector)),
    SECTOR = sector[[1]],
    CATEGORY = sector[[2]],
    DFL = linkage_result$DFL,
    TFL = linkage_result$TFL,
    ITFL = linkage_result$ITFL,
    DBL = linkage_result$DBL,
    TBL = linkage_result$TBL,
    ITBL = linkage_result$ITBL,
    `|TFL-DFL|` = linkage_result$DIF_TFL_DFL,
    `|TBL-DBL|` = linkage_result$DIF_TBL_DBL
  )
}

#' Select key sectors (sektor unggulan)
#'
#' Selects sectors with `ITBL > 1` **and** `ITFL > 1`, following BPS practice:
#' "Suatu industri dikategorikan sebagai Industri Unggulan jika memiliki IBL
#' dan IFL lebih dari 1 (satu)."
#'
#' @param linkages_table A tibble produced by [create_linkages_table()].
#'
#' @return A tibble containing key sectors.
#'
#' @details
#' The threshold of 1 belongs to the **normalised** indices ITBL and ITFL
#' (BPS: Indeks Daya Penyebaran and Indeks Derajat Kepekaan), which are
#' constructed so their mean is exactly 1. The direct linkages DBL and DFL
#' must not be tested against 1: `DBL = colSums(A)` is the intermediate input
#' share of total input, so it is strictly below 1 whenever value added is
#' non-negative, which makes the test unsatisfiable.
#'
#' @references
#' BPS, *Publikasi Tabel Input-Output 2016* (provincial series).
#' Rasmussen, P.N. (1956). *Studies in Inter-sectoral Relations*.
#'
#' @export
select_primary_sectors <- function(linkages_table) {
  classified <- classify_quadrant(linkages_table)
  primary_sector <- classified[classified$Quadrant == "Kuadran I", names(linkages_table), drop = FALSE]
  rownames(primary_sector) <- NULL
  primary_sector
}

#' Classify sectors into quadrants
#'
#' Classifies sectors into quadrants I-IV from the normalised linkage indices
#' ITBL (BPS: Indeks Daya Penyebaran) and ITFL (Indeks Derajat Kepekaan),
#' following the quadrant scheme published by BPS.
#'
#' @param linkages_table A tibble produced by [create_linkages_table()].
#'
#' @return A tibble with an additional `Quadrant` column.
#'
#' @details
#' Inactive sectors have no indices. Values at the mean lie on the boundary.
#' @export
classify_quadrant <- function(linkages_table) {
  # BPS requires both indices strictly above one for a key sector.
  # Treat floating-point noise around the mean as a boundary before rounding.
  tol <- sqrt(.Machine$double.eps)
  linkages_table$Quadrant <- dplyr::case_when(
    is.na(linkages_table$ITBL) | is.na(linkages_table$ITFL) ~ "Tidak aktif",
    abs(linkages_table$ITBL - 1) <= tol | abs(linkages_table$ITFL - 1) <= tol ~ "Setara dengan rata-rata",
    linkages_table$ITBL > 1 & linkages_table$ITFL > 1 ~ "Kuadran I",
    linkages_table$ITBL > 1 & linkages_table$ITFL < 1 ~ "Kuadran II",
    linkages_table$ITBL < 1 & linkages_table$ITFL > 1 ~ "Kuadran III",
    linkages_table$ITBL < 1 & linkages_table$ITFL < 1 ~ "Kuadran IV",
    TRUE ~ "Undefined"
  )
  linkages_table
}

#' Calculate GDP per sector with land productivity and land requirement coefficients
#'
#' Computes GDP, output, land requirement, Land Requirement Coefficient (LRC),
#' and Land Productivity Coefficient (LPC) for each sector.
#'
#' @param added_value_m Numeric matrix of added value.
#' @param intermediate_consumption_m Numeric matrix of intermediate consumption.
#' @param final_demand_m Numeric matrix of final demand.
#' @param sector A data frame or tibble with at least two columns:
#'   sector name and category.
#' @param land_proportion Numeric matrix of land proportions (Sector x Land Cover).
#' @param landuse_table Data frame or tibble with an `area` column
#'   representing land area in hectares.
#' @param leontief Numeric Leontief inverse matrix.
#'
#' @return A tibble with columns: SECTOR, CATEGORY, GDP, OUTPUT,
#'   Land_Requirement, LRC, LPC, GDP_PROP, FD, Prop_FD, Total_OUTPUT.
#'
#' @details
#' Land Requirement Coefficient (LRC) and Land Productivity Coefficient (LPC)
#' follow Hubacek & Sun (2001):
#'
#' \deqn{LRC_i = \frac{Land_i}{X_i}}
#' \deqn{LPC_i = \frac{1}{LRC_i} = \frac{X_i}{Land_i}}
#'
#' where \eqn{X_i} is total sectoral output and \eqn{Land_i} is total land
#' requirement of sector i.
#'
#' @references
#' Hubacek, K., & Sun, L. (2001). A scenario analysis of China's land use and
#' land cover change: incorporating biophysical information into input-output
#' modeling. Structural Change and Economic Dynamics, 12(4), 367–397.
#'
#' @export
calculate_gdp <- function(added_value_m,
                          intermediate_consumption_m,
                          final_demand_m,
                          sector,
                          land_proportion,
                          landuse_table,
                          leontief) {
  
  # Land requirement matrix
  landuse_area <- as.numeric(landuse_table$area)
  landuse_area_diag <- diag(landuse_area)
  land_requirement <- land_proportion %*% landuse_area_diag
  
  # Total output per sector
  output_val <- rowSums(final_demand_m) + rowSums(intermediate_consumption_m)
  
  # Added value / GDP
  component <- get_added_value_components(intermediate_consumption_m, added_value_m)
  gdp_val <- component$gdp_val
  
  # Land Requirement Coefficient (ha per unit of output)
  land_req_total <- rowSums(land_requirement)
  LRC <- ifelse(output_val == 0, 0, land_req_total / output_val)
  
  # Land Productivity Coefficient (output per ha)
  LPC <- ifelse(LRC == 0, 0, 1 / LRC)
  
  GDP <- tibble::tibble(
    SECTOR = sector[[1]],
    CATEGORY = sector[[2]],
    GDP = as.numeric(gdp_val),
    OUTPUT = as.numeric(output_val),
    Land_Requirement = land_req_total,
    LRC = LRC,
    LPC = LPC
  )
  
  GDP$GDP_PROP <- ifelse(GDP$OUTPUT == 0, 0, GDP$GDP / GDP$OUTPUT)
  GDP$FD <- rowSums(final_demand_m)
  GDP$Prop_FD <- ifelse(GDP$OUTPUT == 0, 0, GDP$FD / GDP$OUTPUT)
  GDP$Total_OUTPUT <- as.numeric(leontief %*% GDP$FD)
  
  GDP
}

validate_multiplier_inputs <- function(sector, labour, output, av, active) {
  keys <- tolower(trimws(as.character(sector[[1]])))
  if (anyNA(keys) || any(!nzchar(keys)) || anyDuplicated(keys)) {
    stop("Nama sektor harus unik dan terisi. Periksa spasi dan huruf kapital.")
  }
  labour <- as.numeric(unlist(labour))
  if (length(labour) != length(keys) || any(!is.finite(labour)) ||
      any(labour < 0) || any(labour[!active] != 0)) {
    stop("Periksa data tenaga kerja tiap sektor, termasuk sektor tanpa produksi.")
  }
  if (any(!is.finite(av)) || any(!is.finite(output)) || any(output[active] <= 0)) {
    stop("Data input primer dan output sektor aktif harus lengkap.")
  }
}

# Derive one illustrative shock in full currency units, independent of storage scale.
report_shock <- function(output, multiplier) {
  target <- stats::median(output[output > 0]) * multiplier / 1000
  10^round(log10(target))
}

#' Output multiplier
#'
#' Output multiplier = column sums of Leontief inverse. Measures total output
#' generated in the economy per unit increase in final demand of a sector.
#'
#' @param Leontief Numeric Leontief inverse matrix.
#' @param sector A data frame or tibble with at least two columns:
#'   sector name and category.
#' @param top_n Integer. Number of top sectors to include in the plot.
#'
#' @return A list with elements: `table`, `top`, `plot`.
#'
#' @export
calc_output_multiplier <- function(Leontief, sector, top_n = 20, active = rep(TRUE, nrow(sector))) {
  sector_name <- sector[[1]]
  sector_category <- sector[[2]]
  Out.multiplier <- colSums(Leontief)
  Out.multiplier[!active] <- NA_real_
  Out.multiplier <- tibble::tibble(
    SECTOR = sector_name,
    CATEGORY = sector_category,
    Out.multiplier = Out.multiplier
  )
  order_Out.multiplier <- Out.multiplier[order(-Out.multiplier$Out.multiplier, na.last = NA), ]
  OMPL_graph <- ggplot(order_Out.multiplier,
                       aes(x = SECTOR, y = Out.multiplier, fill = CATEGORY)) +
    geom_bar(stat = "identity", colour = "black") +
    coord_flip() +
    xlab("Sectors") +
    ylab("Output multiplier")
  list(table = Out.multiplier, top = order_Out.multiplier, plot = OMPL_graph)
}

#' Income multiplier
#'
#' Income multiplier = `colSums(diag(income_coeff) %*% Leontief)`.
#' Measures total labour income generated economy-wide per unit increase
#' in final demand of a sector.
#'
#' @param Leontief Numeric Leontief inverse matrix.
#' @param total_output Numeric vector of total output per sector.
#' @param added_value Numeric matrix of added value.
#' @param sector A data frame or tibble with at least two columns:
#'   sector name and category.
#' @param top_n Integer. Number of top sectors to include in the plot.
#'
#' @return A list with elements: `income`, `income_coeff`,
#'   `multiplier_matrix`, `table`, `top`, `plot`.
#'
#' @export
calc_income_multiplier <- function(Leontief, total_output, added_value, sector, top_n = 20, active = rep(TRUE, nrow(sector))) {
  sector_name <- sector[[1]]
  sector_category <- sector[[2]]
  if (!"Kompensasi Tenaga Kerja" %in% rownames(added_value))
    stop("Row 'Kompensasi Tenaga Kerja' not found in added_value matrix.")
  
  income_value <- as.numeric(added_value["Kompensasi Tenaga Kerja", ])
  total_output <- as.numeric(total_output)
  income_coeff <- ifelse(total_output == 0, 0, income_value / total_output)
  
  income_multiplier_matrix <- diag(income_coeff) %*% Leontief
  income_multiplier <- colSums(income_multiplier_matrix)
  
  if (any(!is.finite(income_multiplier))) stop("Koefisien pengganda tidak valid.")
  income_multiplier[!active] <- NA_real_
  Inc.multiplier <- tibble::tibble(
    SECTOR = sector_name,
    CATEGORY = sector_category,
    Inc.multiplier = income_multiplier
  )
  order_Inc.multiplier <- head(Inc.multiplier[order(-Inc.multiplier$Inc.multiplier, na.last = NA), ], top_n)
  IMPL_graph <- ggplot(order_Inc.multiplier,
                       aes(x = reorder(SECTOR, Inc.multiplier),
                           y = Inc.multiplier, fill = CATEGORY)) +
    geom_bar(stat = "identity", colour = "black") +
    coord_flip() +
    xlab("Sector") +
    ylab("Income Multiplier") +
    theme_minimal()
  
  list(income = income_value,
       income_coeff = income_coeff,
       multiplier_matrix = income_multiplier_matrix,
       table = Inc.multiplier,
       top = order_Inc.multiplier,
       plot = IMPL_graph)
}

#' Labour multiplier
#'
#' Labour multiplier = `colSums(diag(labour_coeff) %*% Leontief)`.
#' Measures total employment generated economy-wide per unit increase
#' in final demand of a sector.
#'
#' @param Leontief Numeric Leontief inverse matrix.
#' @param labour Numeric vector of labour per sector.
#' @param total_output Numeric vector of total output per sector.
#' @param sector A data frame or tibble with at least two columns:
#'   sector name and category.
#' @param top_n Integer. Number of top sectors to include in the plot.
#'
#' @return A list with elements: `labour`, `labour_coeff`,
#'   `multiplier_matrix`, `table`, `top`, `plot`.
#'
#' @export
calc_labour_multiplier <- function(Leontief, labour, total_output, sector, top_n = 20, active = rep(TRUE, nrow(sector))) {
  sector_name <- sector[[1]]
  sector_category <- sector[[2]]
  labour <- as.numeric(unlist(labour))
  total_output <- as.numeric(total_output)
  labour_coeff <- ifelse(total_output == 0, 0, labour / total_output)
  
  labour_multiplier_matrix <- diag(labour_coeff) %*% Leontief
  labour_multiplier <- colSums(labour_multiplier_matrix)
  
  if (any(!is.finite(labour_multiplier))) stop("Koefisien pengganda tidak valid.")
  labour_multiplier[!active] <- NA_real_
  Lab.multiplier <- tibble::tibble(
    SECTOR = sector_name,
    CATEGORY = sector_category,
    Lab.multiplier = labour_multiplier
  )
  order_Lab.multiplier <- head(Lab.multiplier[order(-Lab.multiplier$Lab.multiplier, na.last = NA), ], top_n)
  LMPL_graph <- ggplot(order_Lab.multiplier,
                       aes(x = reorder(SECTOR, Lab.multiplier),
                           y = Lab.multiplier, fill = CATEGORY)) +
    geom_bar(stat = "identity", colour = "black") +
    coord_flip() +
    xlab("Sector") +
    ylab("Labour Multiplier") +
    theme_minimal()
  
  list(labour = labour,
       labour_coeff = labour_coeff,
       multiplier_matrix = labour_multiplier_matrix,
       table = Lab.multiplier,
       top = order_Lab.multiplier,
       plot = LMPL_graph)
}

#' Surplus Usaha Bruto (SUB) multiplier
#'
#' Computes the gross operating surplus multiplier using sectoral output
#' as the denominator, consistent with standard Input-Output multiplier
#' formulas.
#'
#' @param Leontief Numeric Leontief inverse matrix.
#' @param total_output Numeric vector of total output per sector.
#' @param added_value_m Numeric matrix of added value.
#' @param intermediate_consumption_m Numeric matrix of intermediate consumption.
#' @param sector A data frame or tibble with at least two columns:
#'   sector name and category.
#' @param top_n Integer. Number of top sectors to include in the plot.
#'
#' @return A list with elements: `coefficient`, `total_output`, `surplus`,
#'   `table`, `top`, `plot`, `compensation`.
#'
#' @details
#' The surplus coefficient is calculated as:
#' \deqn{sub\_coeff_i = \frac{S_i}{X_i}}
#' where \eqn{S_i} is gross operating surplus and \eqn{X_i} is total output.
#'
#' @references
#' Miller, R.E. & Blair, P.D. (2009). *Input-Output Analysis: Foundations and
#' Extensions*, Chapter 6.
#'
#' @export
calc_sub_multiplier <- function(Leontief,
                                total_output,
                                added_value_m,
                                intermediate_consumption_m,
                                sector,
                                top_n = 20, active = rep(TRUE, nrow(sector))) {
  
  sector_name <- sector[[1]]
  sector_category <- sector[[2]]
  
  comp <- get_added_value_components(intermediate_consumption_m, added_value_m)
  surplus <- comp$surplus
  compensation <- comp$compensation
  
  total_output <- as.numeric(total_output)
  sub_coeff <- ifelse(total_output == 0, 0, surplus / total_output)
  
  sub_multiplier_matrix <- diag(sub_coeff) %*% Leontief
  sub_multiplier <- colSums(sub_multiplier_matrix)
  
  if (any(!is.finite(sub_multiplier))) stop("Koefisien pengganda tidak valid.")
  sub_multiplier[!active] <- NA_real_
  SUB.multiplier <- tibble::tibble(
    SECTOR = sector_name,
    CATEGORY = sector_category,
    SUB.multiplier = sub_multiplier
  )
  
  top_SUB <- head(SUB.multiplier[order(-SUB.multiplier$SUB.multiplier, na.last = NA), ], top_n)
  SUB_graph <- ggplot(top_SUB,
                      aes(x = reorder(SECTOR, SUB.multiplier),
                          y = SUB.multiplier, fill = CATEGORY)) +
    geom_col(colour = "black") +
    coord_flip() +
    xlab("Sector") +
    ylab("SUB Multiplier") +
    theme_minimal()
  
  list(coefficient = sub_coeff,
       total_output = total_output,
       surplus = surplus,
       table = SUB.multiplier,
       top = top_SUB,
       plot = SUB_graph,
       compensation = compensation)
}

#' Combine multiplier tables
#'
#' Combines output, income, labour, and SUB multiplier tables into a single
#' tibble.
#'
#' @param OM Output from [calc_output_multiplier()].
#' @param IM Output from [calc_income_multiplier()].
#' @param LM Output from [calc_labour_multiplier()].
#' @param SUBM Output from [calc_sub_multiplier()].
#'
#' @return A tibble with columns: SECTOR, CATEGORY, Out.multiplier,
#'   Inc.multiplier, Lab.multiplier, SUB.multiplier.
#'
#' @export
combine_multipliers <- function(OM, IM, LM, SUBM) {
  multiplier <- OM$table |>
    dplyr::left_join(IM$table[, c("SECTOR", "Inc.multiplier")], by = "SECTOR") |>
    dplyr::left_join(LM$table[, c("SECTOR", "Lab.multiplier")], by = "SECTOR") |>
    dplyr::left_join(SUBM$table[, c("SECTOR", "SUB.multiplier")], by = "SECTOR")
  multiplier
}

#' Extract Added Value components from Input-Output table
#'
#' Identifies and calculates added value components (import, compensation,
#' surplus, taxes) from the added value matrix. Also computes total input
#' and GDP per sector.
#'
#' @param intermediate_consumption_m Numeric matrix of intermediate
#'   consumption (Sector x Sector).
#' @param added_value_m Numeric matrix of added value (Component x Sector).
#'
#' @return A list containing:
#'   \item{total_input}{Total input per sector}
#'   \item{intermediate_input}{Intermediate input per sector}
#'   \item{import_input}{Import input per sector}
#'   \item{compensation}{Compensation of employees per sector}
#'   \item{surplus}{Gross operating surplus per sector}
#'   \item{other_tax}{Other taxes less subsidies on production}
#'   \item{tax_product}{Taxes less subsidies on products}
#'   \item{primary_input}{Primary input (compensation + surplus + other taxes)}
#'   \item{gdp_val}{GDP per sector (same as primary input)}
#'   and row indices for each component.
#'
#' @details
#' GDP = Compensation of employees + Gross operating surplus + Other taxes
#' less subsidies on production. Total input = intermediate input + import +
#' taxes on products + primary input.
#'
#' @examples
#' \dontrun{
#' comp <- get_added_value_components(ic, av)
#' }
#'
#' @export
get_added_value_components <- function(intermediate_consumption_m, added_value_m) {
  row_mapping <- list(
    import_input   = c(
      "Total Konsumsi Antara Impor",
      "Input Antara (Impor)",
      "Total Konsumsi Impor",   
      "Konsumsi Antara Impor",
      "Impor"                      
    ),
    compensation   = c("Kompensasi Tenaga Kerja"),
    surplus        = c("Surplus Usaha Bruto"),
    other_tax      = c("Pajak Dikurang Subsidi Lainnya Atas Produksi", "Pajak Neto Subsidi Atas Produksi"),
    tax_product    = c("Pajak Dikurang Subsidi Atas Produk", "Pajak Neto Subsidi Atas Produk")
  )
  
  import_row       <- find_row_alias(added_value_m, row_mapping$import_input)
  compensation_row <- find_row_alias(added_value_m, row_mapping$compensation)
  surplus_row      <- find_row_alias(added_value_m, row_mapping$surplus)
  other_tax_row    <- find_row_alias(added_value_m, row_mapping$other_tax)
  tax_product_row  <- find_row_alias(added_value_m, row_mapping$tax_product)
  
  # Komponen WAJIB (untuk GDP)
  missing_rows <- c()
  if (is.null(import_row))       missing_rows <- c(missing_rows, "200 - Impor / Total Konsumsi Antara Impor")
  if (is.null(compensation_row)) missing_rows <- c(missing_rows, "201 - Kompensasi Tenaga Kerja")
  if (is.null(surplus_row))      missing_rows <- c(missing_rows, "202 - Surplus Usaha Bruto")
  if (is.null(other_tax_row))    missing_rows <- c(missing_rows, "203 - Pajak Dikurang Subsidi Lainnya Atas Produksi / Pajak Neto Subsidi Atas Produksi")
  if (length(missing_rows) > 0) {
    stop(paste("The following components were not found:\n", paste(missing_rows, collapse = "\n")),
         call. = FALSE)
  }
  
  # Komponen OPSIONAL: tax_product (195)
  if (is.null(tax_product_row)) {
    warning("Row 'Pajak Dikurang Subsidi Atas Produk' (195) not found. ",
            "Total input dihitung tanpa pajak atas produk. ",
            "Ini normal untuk template yang menggunakan pendekatan supply-use (mis. Sulsel).",
            call. = FALSE)
    tax_product <- rep(0, ncol(added_value_m))
  } else {
    tax_product <- as.numeric(added_value_m[tax_product_row, ])
  }
  
  intermediate_input <- colSums(intermediate_consumption_m, na.rm = TRUE)
  import_input    <- as.numeric(added_value_m[import_row, ])
  compensation    <- as.numeric(added_value_m[compensation_row, ])
  surplus         <- as.numeric(added_value_m[surplus_row, ])
  other_tax       <- as.numeric(added_value_m[other_tax_row, ])
  
  gdp_val       <- compensation + surplus + other_tax
  primary_input <- gdp_val
  total_input   <- intermediate_input + import_input + tax_product + primary_input
  
  list(
    total_input        = total_input,
    intermediate_input = intermediate_input,
    import_input       = import_input,
    compensation       = compensation,
    surplus            = surplus,
    other_tax          = other_tax,
    tax_product        = tax_product,
    primary_input      = primary_input,
    gdp_val            = gdp_val,
    import_row         = import_row,
    compensation_row   = compensation_row,
    surplus_row        = surplus_row,
    other_tax_row      = other_tax_row,
    tax_product_row    = tax_product_row
  )
}

#' Set Excel Worksheet Tab Color
#'
#' Sets the tab color of a worksheet within an `openxlsx` workbook object by
#' directly manipulating the internal XML structure of the sheet. This is a
#' workaround for `openxlsx`, which does not expose a public function to set
#' the tab color directly.
#'
#' @param wb An `openxlsx` Workbook object (created via
#'   \code{\link[openxlsx]{createWorkbook}}).
#' @param sheet Character. The name of the worksheet whose tab color should be
#'   set. Must match an existing sheet in `wb`.
#' @param color Character. A hex color code (with or without leading `"#"`),
#'   e.g. `"#C00000"` or `"C00000"`.
#'
#' @return The modified `openxlsx` Workbook object (invisibly returned for
#'   piping convenience).
#'
#' @details
#' The function inserts a `<sheetPr><tabColor .../></sheetPr>` node into the
#' sheet's XML metadata. The alpha channel is fixed to `"FF"` (fully opaque).
#' If the given `sheet` name is not found in `wb`, the workbook is returned
#' unchanged.
#'
#' @keywords internal
#' @noRd
set_tab_color <- function(wb, sheet, color) {
  # Hapus tanda '#' jika ada di awal hex color
  hex_color <- gsub("^#", "", color)
  
  # Akses objek internal workbook
  sheet_index <- which(names(wb) == sheet)
  if (length(sheet_index) > 0) {
    # Manipulasi XML internal workbook
    wb$worksheets[[sheet_index]]$sheetPr <- sprintf(
      '<sheetPr><tabColor rgb="FF%s"/></sheetPr>',
      toupper(hex_color)
    )
  }
  wb
}

#' Export Input-Output Descriptive Analysis Results to Excel
#'
#' Generates a multi-tabbed Excel workbook (`.xlsx`) containing both the 
#' baseline analysis output (descriptive statistics, multipliers, linkages, 
#' and balance details) and protected raw input tables for data integrity tracking.
#'
#' @param sector Data frame or NULL. Economic sector definitions/categories.
#' @param profile List or NULL. Metadata containing location, base year, currency, and IO source.
#' @param gdp_baseline Data frame. Baseline GDP and sectoral economic indicators.
#' @param linkage_result List. Contains Leontief inverse matrix and linkage indices.
#' @param growth_rate Numeric vector or data frame. Baseline Final Demand growth rates.
#' @param labour Numeric vector, list, or data frame. Sectoral labor data.
#' @param OM List. Output Multiplier calculation results and table.
#' @param IM List. Income Multiplier calculation results and table.
#' @param LM List. Labor Multiplier calculation results and table.
#' @param SUBM List. Gross Operating Surplus (SUB) Multiplier results and details.
#' @param land_proportion Matrix or data frame. Baseline land proportion matrix (P).
#' @param landuse_table Data frame or NULL. Historical/baseline land cover matrix.
#' @param linkage_table Data frame. Summarized Backward and Forward Linkage table.
#' @param full_io_table Matrix or data frame. Complete baseline Input-Output table.
#' @param code_registry Data frame. Registry of sector codes and classifications.
#' @param balance_detail Data frame or NULL. Detailed sector-by-sector IO balance checks.
#' @param output_path Character. The destination file path for the exported Excel file.
#'   Defaults to `"data/Hasil_Analisis_Modul_Deskriptif.xlsx"`.
#'
#' @return Invisibly returns the `output_path` string upon successful file creation.
#'
#' @details
#' The exported workbook uses distinct tab colors for clarity:
#' \itemize{
#'   \item \strong{Blue Tab}: Readme / File Guide.
#'   \item \strong{Green Tabs}: Editable output sheets (Descriptive analysis, multipliers, linkages).
#'   \item \strong{Red Tabs}: Read-only protected input sheets (Raw IO table, land use, parameters).
#' }
#'
#' @export

export_io_analysis <- function(sector,
                               profile,
                               gdp_baseline,
                               linkage_result,
                               growth_rate,
                               labour,
                               OM, IM, LM, SUBM,
                               land_proportion,
                               landuse_table,
                               linkage_table,
                               full_io_table,
                               code_registry,
                               balance_detail,
                               output_path = "data/Hasil_Analisis_Modul_Deskriptif.xlsx") {
  
  if (!requireNamespace("openxlsx", quietly = TRUE)) {
    stop("Package 'openxlsx' is required to export Excel files.")
  }
  
  dir.create(dirname(output_path), showWarnings = FALSE, recursive = TRUE)
  
  wb <- openxlsx::createWorkbook()
  
  # Helper internal untuk set warna tab
  set_tab_color <- function(wb, sheet, color) {
    hex_color <- gsub("^#", "", color)
    sheet_index <- which(names(wb) == sheet)
    if (length(sheet_index) > 0) {
      wb$worksheets[[sheet_index]]$sheetPr <- sprintf(
        '<sheetPr><tabColor rgb="FF%s"/></sheetPr>',
        toupper(hex_color)
      )
    }
    wb
  }
  
  # =========================================================================
  # DEFINISI WARNA & STYLE
  # =========================================================================
  tab_input_color  <- "#C00000" 
  tab_output_color <- "#00B050" 
  
  style_input_cells <- openxlsx::createStyle(
    fgFill = "#F8CBAD", 
    border = "TopBottomLeftRight",
    borderColour = "#FFFFFF"
  )
  
  # =========================================================================
  # DAFTAR SHEET
  # =========================================================================
  output_sheets <- c(
    "Analisis Deskriptif", "Leontief_Matrix", "Multiplier_Output",
    "Multiplier_Income", "Multiplier_Labour", "Multiplier_SUB",
    "Linkage", "Balance_Detail"
  )
  
  input_sheets <- c(
    "Sector", "Growth_Rate", "Land_Cover", "Land_Proportion",
    "Full_IO_Table", "Code_Registry"
  )
  
  # -------------------------------------------------------------------------
  # SHEET 1: README
  # -------------------------------------------------------------------------
  openxlsx::addWorksheet(wb, "Readme")
  readme_text <- data.frame(
    Info = c(
      "PETUNJUK PENGGUNAAN FILE",
      "",
      "File ini berisi hasil analisis deskriptif ekonomi regional.",
      "",
      "PEMBEDAAN WARNA TAB:",
      "1. Tab Hijau: Lembar OUTPUT/HASIL ANALISIS (dapat diedit).",
      "2. Tab Merah: Lembar INPUT (data asli yang diunggah, TIDAK DAPAT DIEDIT).",
      "",
      "DAFTAR SHEET:",
      "- Readme: Penjelasan mengenai file ini.",
      "- Analisis Deskriptif: NTB dan indikator per sektor. Lihat mata uang dan faktor pengali pada Profile Data.",
      "- Leontief_Matrix: Matriks Leontief inverse.",
      "- Multiplier_*: koefisien per satuan input. Income mengukur kompensasi tenaga kerja. Labour dalam orang.",
      sprintf("- Linkage: indeks relatif terhadap rata-rata %d dari %d sektor. Sektor tidak aktif dikecualikan.",
              sum(!is.na(linkage_table$ITBL)), nrow(linkage_table)),
      "- Balance_Detail: Status keseimbangan Input-Output per sektor.",
      "- Sector: Data sektor ekonomi (Input).",
      "- Growth_Rate: Laju pertumbuhan (Input).",
      "- Land_Cover: Luas tutupan lahan (Input).",
      "- Land_Proportion: Matriks proporsi lahan (Input).",
      "- Full_IO_Table: Tabel Input-Output lengkap (Input).",
      "- Code_Registry: Registrasi kode (Input).",
      "",
      "CATATAN:",
      "Seluruh sheet yang berwarna merah (Input) tidak dapat diedit",
      "untuk menjaga integritas data."
    )
  )
  
  openxlsx::writeData(wb, sheet = "Readme", x = readme_text, colNames = FALSE)
  
  # -------------------------------------------------------------------------
  # SHEET: PROFILE DATA
  # -------------------------------------------------------------------------
  if (!is.null(profile)) {
    # Ubah list profile menjadi data frame 2 kolom (Parameter & Keterangan)
    profile_df <- data.frame(
      Parameter = c("Lokasi / Area", "Tahun IO", "Mata Uang", "Sumber IO", "Faktor Pengali Nilai Moneter", "Asal faktor"),
      Keterangan = c(
        as.character(profile$area_name),
        as.numeric(profile$year),
        as.character(profile$currency),
        as.character(profile$io_source),
        format(profile$currency_multiplier, scientific = FALSE),
        if (profile$scale_assumed) scale_warning else "Profil data"
      ),
      stringsAsFactors = FALSE
    )
    
    openxlsx::addWorksheet(wb, "Profile Data")
    openxlsx::writeData(wb, sheet = "Profile Data", x = profile_df)
    
    # Opsional: Beri style bold pada header (baris 1)
    header_style <- openxlsx::createStyle(textDecoration = "bold", fgFill = "#D9D9D9")
    openxlsx::addStyle(wb, sheet = "Profile Data", style = header_style, rows = 1, cols = 1:2, gridExpand = TRUE)
  }
  
  # -------------------------------------------------------------------------
  # SHEET OUTPUT
  # -------------------------------------------------------------------------
  # Sheet "Analisis Deskriptif" (sebelumnya "GDP")
  openxlsx::addWorksheet(wb, "Analisis Deskriptif")
  display_gdp <- land_report(gdp_baseline, sector, !is.na(linkage_result$ITBL))
  openxlsx::writeData(wb, sheet = "Analisis Deskriptif", x = dplyr::rename(display_gdp, NTB = GDP, NTB_PROP = GDP_PROP))
  openxlsx::setColWidths(wb, "Analisis Deskriptif", cols = ncol(display_gdp), widths = 56)
  
  openxlsx::addWorksheet(wb, "Leontief_Matrix")
  openxlsx::writeData(wb, sheet = "Leontief_Matrix",
                      x = as.data.frame(linkage_result$Leontief),
                      rowNames = FALSE, colNames = FALSE)
  
  openxlsx::addWorksheet(wb, "Multiplier_Output")
  openxlsx::writeData(wb, sheet = "Multiplier_Output", x = OM$table, keepNA = TRUE, na.string = "Tidak tersedia")
  
  openxlsx::addWorksheet(wb, "Multiplier_Income")
  openxlsx::writeData(wb, sheet = "Multiplier_Income", x = IM$table, keepNA = TRUE, na.string = "Tidak tersedia")
  
  labour_table <- LM$table |>
    dplyr::mutate(
      Labour_Compensation = SUBM$compensation,
      Labour = as.numeric(unlist(labour))
    )
  openxlsx::addWorksheet(wb, "Multiplier_Labour")
  openxlsx::writeData(wb, sheet = "Multiplier_Labour", x = labour_table, keepNA = TRUE, na.string = "Tidak tersedia")
  
  sub_table <- SUBM$table |>
    dplyr::mutate(Surplus = SUBM$surplus)
  openxlsx::addWorksheet(wb, "Multiplier_SUB")
  openxlsx::writeData(wb, sheet = "Multiplier_SUB", x = sub_table, keepNA = TRUE, na.string = "Tidak tersedia")
  
  openxlsx::addWorksheet(wb, "Linkage")
  linkage_export <- dplyr::select(linkage_table, ID, SECTOR, CATEGORY,
    DBL, TBL, `IDP (ITBL)` = ITBL, DFL, TFL, `IDK (ITFL)` = ITFL, Quadrant)
  openxlsx::writeData(wb, sheet = "Linkage", x = linkage_export,
                      keepNA = TRUE, na.string = "Tidak tersedia")
  openxlsx::setColWidths(wb, "Linkage", cols = 1:10, widths = "auto")
  
  if (!missing(balance_detail) && !is.null(balance_detail)) {
    openxlsx::addWorksheet(wb, "Balance_Detail")
    openxlsx::writeData(wb, sheet = "Balance_Detail", x = balance_detail)
  }
  
  # -------------------------------------------------------------------------
  # SHEET INPUT
  # -------------------------------------------------------------------------
  if (!is.null(sector)) {
    openxlsx::addWorksheet(wb, "Sector")
    openxlsx::writeData(wb, sheet = "Sector", x = sector)
  } else {
    sector_fallback <- gdp_baseline[, c("SECTOR", "CATEGORY")]
    openxlsx::addWorksheet(wb, "Sector")
    openxlsx::writeData(wb, sheet = "Sector", x = sector_fallback)
  }
  
  openxlsx::addWorksheet(wb, "Growth_Rate")
  openxlsx::writeData(wb, sheet = "Growth_Rate", x = as.data.frame(growth_rate))
  
  if (!missing(landuse_table) && !is.null(landuse_table)) {
    openxlsx::addWorksheet(wb, "Land_Cover")
    openxlsx::writeData(wb, sheet = "Land_Cover", x = landuse_table)
  }
  
  openxlsx::addWorksheet(wb, "Land_Proportion")
  openxlsx::writeData(wb, sheet = "Land_Proportion",
                      x = land_proportion,
                      rowNames = TRUE, colNames = TRUE)
  
  openxlsx::addWorksheet(wb, "Full_IO_Table")
  openxlsx::writeData(wb, sheet = "Full_IO_Table",
                      x = full_io_table,
                      rowNames = TRUE, colNames = TRUE)
  
  openxlsx::addWorksheet(wb, "Code_Registry")
  openxlsx::writeData(wb, sheet = "Code_Registry", x = code_registry)
  
  # =========================================================================
  # PEWARNAAN & PROTEKSI
  # =========================================================================
  wb <- set_tab_color(wb, sheet = "Readme", color = "#4472C4")
  
  for (s in output_sheets) {
    if (s %in% names(wb)) {
      wb <- set_tab_color(wb, sheet = s, color = tab_output_color)
    }
  }
  
  for (s in input_sheets) {
    if (s %in% names(wb)) {
      wb <- set_tab_color(wb, sheet = s, color = tab_input_color)
    }
  }
  
  # Warnai Sel Input dengan Oranye & Proteksi
  for (s in input_sheets) {
    if (s %in% names(wb)) {
      openxlsx::addStyle(wb, sheet = s, style = style_input_cells,
                         rows = 1:1000, cols = 1:50,
                         gridExpand = TRUE, stack = TRUE)
      
      openxlsx::protectWorksheet(wb, sheet = s, protect = TRUE,
                                 lockFormattingCells = TRUE)
    }
  }
  
  # =========================================================================
  # AUTO WIDTH
  # =========================================================================
  for (s in names(wb)) {
    tryCatch({
      openxlsx::setColWidths(wb, sheet = s, cols = 1:100, widths = "auto")
    }, error = function(e) {})
  }
  
  # openxlsx 4.2.7 creates drawing relationships even on empty sheets.
  # Leave real drawings and comment VML intact.
  for (i in seq_along(wb$worksheets_rels)) {
    rel <- wb$worksheets_rels[[i]]
    if (!length(wb$drawings[[i]])) rel <- rel[!grepl('/drawing"', rel, fixed = TRUE)]
    if (!length(wb$vml[[i]]) && !length(wb$comments[[i]])) {
      rel <- rel[!grepl('/vmlDrawing"', rel, fixed = TRUE)]
    }
    wb$worksheets_rels[[i]] <- rel
  }
  openxlsx::saveWorkbook(wb, file = output_path, overwrite = TRUE)
  invisible(output_path)
}

#' Save final descriptive analysis data to RDS or RData
#'
#' Saves a single combined object containing all inputs and results of the
#' descriptive Input-Output analysis. This file is intended to be loaded by
#' the projection module or other downstream modules.
#'
#' @param sector Tibble of sectors.
#' @param intermediate_consumption_m Numeric matrix of intermediate consumption.
#' @param final_demand_m Numeric matrix of final demand.
#' @param added_value_m Numeric matrix of added value.
#' @param labour Labour vector or one-column matrix/tibble.
#' @param land_proportion Numeric matrix of land proportions.
#' @param growth_rate Tibble or data frame of growth rates.
#' @param landuse_table Tibble with columns `id`, `lc`, `area`.
#' @param gdp_baseline Tibble returned by [calculate_gdp()].
#' @param linkage_result List returned by [compute_linkage()].
#' @param OM Output from [calc_output_multiplier()].
#' @param IM Output from [calc_income_multiplier()].
#' @param LM Output from [calc_labour_multiplier()].
#' @param SUBM Output from [calc_sub_multiplier()].
#' @param full_io_table Numeric matrix from [build_full_io_table()].
#' @param code_registry Tibble from [build_full_io_table()].
#' @param output_dir Character. Directory to save the RDS file.
#'   Default is `"inst/extdata/output"`.
#' @param combined_file Character. Filename for the combined object.
#'   Default is `"descriptive_analysis_module.rds"`.
#' @param format Character. Either `"rds"` (default) or `"rdata"`.
#'
#' @return Invisibly returns the output directory.
#'
#' @examples
#' \dontrun{
#' save_analysis_data(
#'   sector                   = sector,
#'   intermediate_consumption_m = intermediate_consumption.m,
#'   final_demand_m           = final_demand.m,
#'   added_value_m            = added_value.m,
#'   labour                   = labour,
#'   land_proportion          = land_proportion,
#'   growth_rate              = growth_rate,
#'   landuse_table            = landuse_table,
#'   gdp_baseline             = gdp_baseline,
#'   linkage_result           = linkage_result,
#'   OM = OM, IM = IM, LM = LM, SUBM = SUBM,
#'   full_io_table            = full_io_table,
#'   code_registry            = code_registry,
#'   output_dir               = "inst/extdata/output"
#' )
#' }
#'
#' @export
save_analysis_data <- function(profile,
                               sector,
                               intermediate_consumption_m,
                               final_demand_m,
                               added_value_m,
                               labour,
                               land_proportion,
                               growth_rate,
                               landuse_table,
                               gdp_baseline,
                               linkage_result,
                               OM, IM, LM, SUBM,
                               full_io_table,
                               code_registry,
                               output_dir = "inst/extdata/output",
                               combined_file = "descriptive_analysis_module_output.rds",
                               format = c("rds", "rdata")) {
  
  format <- match.arg(format)
  
  # -----------------------------------------------
  # Derive sector index
  # -----------------------------------------------
  berbasis_lahan <- tolower(trimws(as.character(sector$Berbasis_Lahan)))
  constrained    <- as.numeric(berbasis_lahan %in% c("ya", "yes", "true", "1"))
  unconstrained  <- 1 - constrained
  
  # -----------------------------------------------
  # Full combined list
  # -----------------------------------------------
  io <- list(
    profile                  = profile,
    sector                   = sector,
    constrained              = constrained,
    unconstrained            = unconstrained,
    intermediate_consumption = intermediate_consumption_m,
    final_demand             = final_demand_m,
    final_demand_component   = if (exists("final_demand_component")) final_demand_component else NULL,
    added_value              = added_value_m,
    added_value_lookup       = if (exists("added_value_lookup")) added_value_lookup else NULL,
    labour                   = labour,
    land_proportion          = land_proportion,
    P_default                = if (exists("P_default")) P_default else NULL,
    landuse_table            = landuse_table,
    growth_rate              = growth_rate,
    gdp_baseline             = gdp_baseline,
    linkage                  = linkage_result,
    multipliers = list(
      output = OM$table,
      income = IM$table,
      labour = LM$table  |> 
        dplyr::mutate(
          Labour_Compensation = SUBM$compensation,
          Labour = as.numeric(unlist(labour))
        ),
      sub    = SUBM$table |> 
        dplyr::mutate(Surplus = SUBM$surplus)
    ),
    full_io_table            = full_io_table,
    code_registry            = code_registry
  )
  
  # -----------------------------------------------
  # Create output directory
  # -----------------------------------------------
  dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
  
  # -----------------------------------------------
  # Save combined object
  # -----------------------------------------------
  if (format == "rds") {
    saveRDS(io, file = file.path(output_dir, combined_file))
  } else {
    save(io, file = file.path(output_dir, sub("\\.rds$", ".RData", combined_file)))
  }
  
  invisible(output_dir)
}

#' Generate linkage bubble plot by sector category
#'
#' Scatter plot of ITBL (Indeks Daya Penyebaran) against ITFL (Indeks Derajat
#' Kepekaan), with bubble size showing combined linkage strength and colour
#' showing sector category. Quadrant reference lines are drawn at 1.
#'
#' Use [generate_quadrant_plot()] for the companion view coloured by BPS
#' quadrant instead of category.
#'
#' @param linkages_table A tibble produced by [create_linkages_table()].
#' @param show_labels Logical. If `TRUE`, sector IDs are displayed.
#' @param base_size Numeric. Base font size for ggplot.
#'
#' @return A `ggplot` object.
#'
#' @export
generate_prs_plot <- function(linkages_table,
                              point_size = 5,
                              label_size = 3,
                              label_alpha = 0.6) {
  linkages_table <- linkages_table %>%
    dplyr::filter(!is.na(ITBL), !is.na(ITFL)) %>%
    mutate(
      CATEGORY = coalesce(na_if(as.character(CATEGORY), ""), "Tidak tercatat"),
      ID = as.character(ID)
    )
  extra_categories <- setdiff(sort(unique(linkages_table$CATEGORY)), names(category_colors))
  plot_colors <- c(
    category_colors,
    setNames(grDevices::hcl.colors(length(extra_categories), "Dark 3"), extra_categories)
  )
  
  p <- ggplot(
    linkages_table,
    aes(
      x = ITBL,
      y = ITFL,
      color = CATEGORY,
      text = paste0(
        "<b>", SECTOR, "</b><br>",
        "Kategori: ", CATEGORY, "<br>",
        "IDP (ITBL): ", round(ITBL, 3), "<br>",
        "IDK (ITFL): ", round(ITFL, 3), "<br>",
        if_else(Quadrant == "Undefined", "Pada garis acuan", as.character(Quadrant))
      )
    )
  ) +
    # Garis pembatas kuadran
    geom_hline(yintercept = 1, linetype = "dashed", color = "grey40", alpha = 0.7) +
    geom_vline(xintercept = 1, linetype = "dashed", color = "grey40", alpha = 0.7) +
    geom_point(size = point_size, alpha = 0.6) +
    # Angka ID di tengah bubble, warna transparan
    geom_text(
      aes(label = ID),
      color = "white",
      alpha = label_alpha,
      size = label_size,
      fontface = "bold",
      show.legend = FALSE
    ) +
    scale_color_manual(values = plot_colors, name = NULL) +
    labs(
      title = "Peta keterkaitan antarsektor",
      subtitle = "Garis putus-putus menunjukkan nilai rata-rata (indeks = 1)",
      x = "Indeks Daya Penyebaran (IDP)",
      y = "Indeks Derajat Kepekaan (IDK)"
    ) +
    theme_minimal(base_size = 12) +
    theme(
      legend.position = "bottom",
      panel.grid.minor = element_blank(),
      plot.title = element_text(face = "bold")
    )
  
  return(p)
}

#' Color code kategori sektor
#' @export
category_colors <- c(
  # --- English labels ---
  "Agriculture"      = "#66BB6A",
  "Plantation"       = "#2E7D32",
  "Livestock"        = "#9CCC65",
  "Forestry"         = "#1B5E20",
  "Fishery"          = "#26C6DA",
  "Mining"           = "#795548",
  "Industry"         = "#EF5350",
  "Utilities"        = "#FFA726",
  "Construction"     = "#8E24AA",
  "Trade"            = "#FB8C00",
  "Transportation"   = "#3949AB",
  "Services"         = "#29B6F6",
  "Public Services"  = "#546E7A",
  "Others"           = "#BDBDBD",
  
  # --- Indonesian labels ---
  "Pertanian"        = "#66BB6A",
  "Perkebunan"       = "#2E7D32",
  "Peternakan"       = "#9CCC65",
  "Kehutanan"        = "#1B5E20",
  "Perikanan"        = "#26C6DA",
  "Pertambangan"     = "#795548",
  "Industri"         = "#EF5350",
  "Utilitas"         = "#FFA726",
  "Konstruksi"       = "#8E24AA",
  "Perdagangan"      = "#FB8C00",
  "Transportasi"     = "#3949AB",
  "Jasa Pertanian"   = "#B83280",
  "Jasa & Layanan"   = "#29B6F6",
  "Pelayanan Umum"   = "#546E7A",
  "Lainnya"          = "#BDBDBD"
)

#' Generate top-N multiplier bar chart (warna per kategori sektor)
#'
#' Horizontal bar chart of the N sectors with the highest value of one
#' multiplier. Bar colour follows the sector category via `category_colors`.
#'
#' @param multiplier_table A tibble produced by [combine_multipliers()].
#' @param sector A tibble of sector metadata with columns `Nama_Sektor` and
#'   `Kategori`.
#' @param column Character. Column to plot, e.g. `"Out.multiplier"`.
#' @param title Character. Plot title.
#' @param x_label Character. Axis label for the multiplier value.
#' @param top_n Integer. Number of sectors to show (default 15).
#' @param digits Integer. Rounding for the printed value.
#'
#' @return A `ggplot` object.
#'
#' @export
generate_multiplier_bar_chart <- function(multiplier_table,
                                          sector,
                                          column,
                                          title,
                                          x_label = "Multiplier",
                                          top_n = 15,
                                          digits = 4,
                                          label_width = 30) {
  if (!column %in% names(multiplier_table))
    stop(sprintf("Column '%s' not found in multiplier_table.", column), call. = FALSE)
  
  # Fungsi truncate: pakai stringr kalau ada, fallback ke base R
  truncate_label <- function(x, width) {
    if (requireNamespace("stringr", quietly = TRUE)) {
      stringr::str_trunc(x, width = width, side = "right")
    } else {
      ifelse(
        nchar(x) > width,
        paste0(substr(x, 1, width - 3), "..."),
        x
      )
    }
  }
  
  df <- multiplier_table %>%
    left_join(
      sector %>% dplyr::select(SECTOR = Nama_Sektor, Category = Kategori),
      by = "SECTOR"
    ) %>%
    mutate(VALUE = as.numeric(.data[[column]])) %>%
    filter(!is.na(VALUE)) %>%
    arrange(desc(VALUE)) %>%
    slice_head(n = top_n) %>%
    mutate(
      LABEL = format(signif(VALUE, max(4, digits)), trim = TRUE),
      # Potong label sumbu Y, simpan nama asli untuk tooltip
      SECTOR_SHORT = truncate_label(SECTOR, label_width),
      SECTOR_SHORT = factor(SECTOR_SHORT, levels = rev(SECTOR_SHORT))
    )
  
  ggplot(
    df,
    aes(
      x = SECTOR_SHORT,
      y = VALUE,
      fill = Category,
      text = paste0(
        "<b>", SECTOR, "</b><br>",       # tooltip pakai nama asli
        "Kategori: ", Category, "<br>",
        x_label, ": ", LABEL
      )
    )
  ) +
    geom_col(alpha = 0.9) +
    geom_text(aes(label = LABEL), hjust = -0.15, size = 3.2) +
    coord_flip() +
    scale_fill_manual(
      values = category_colors,
      name = "Kategori",
      na.value = "grey80"
    ) +
    scale_y_continuous(expand = expansion(mult = c(0, 0.18))) +
    labs(title = title, x = NULL, y = x_label) +
    theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(face = "bold", hjust = 0.5),
      panel.grid.major.y = element_blank(),
      panel.grid.minor = element_blank(),
      legend.position = "right"
    )
}
#' Generate GDP bar chart
#'
#' Creates a horizontal bar chart for the top sectors by GDP.
#'
#' @param gdp_sector A tibble produced by [calculate_gdp()].
#' @param sector_info A tibble with sector names and categories.
#' @param top_n Integer. Number of top sectors to display.
#'
#' @return A list with elements `plot` (ggplot) and `data` (tibble).
#'
#' @export
generate_gdp_bar_chart <- function(gdp_sector, sector_info, top_n = 10) {
  plot_df <- merge(gdp_sector, sector_info,
                   by.x = "SECTOR", by.y = colnames(sector_info)[1], all.x = TRUE)
  total_gdp <- sum(plot_df$GDP, na.rm = TRUE)
  plot_df$PERCENTAGE <- round(100 * plot_df$GDP / total_gdp, 2)
  plot_df <- head(plot_df[order(-plot_df$GDP), ], top_n)
  category_col <- colnames(sector_info)[2]
  
  p <- ggplot(plot_df, aes(x = reorder(SECTOR, GDP), y = GDP,
                           fill = .data[[category_col]],
                           text = paste0("<b>Sector:</b> ", SECTOR,
                                         "<br><b>GDP:</b> ",
                                         format(round(GDP,0), big.mark = ","),
                                         " Million IDR",
                                         "<br><b>Contribution:</b> ", PERCENTAGE, "%"))) +
    geom_col() +
    coord_flip() +
    labs(x = NULL, y = "GDP (Million IDR)", fill = "Category") +
    theme_minimal()
  
  list(plot = p, data = plot_df)
}

#' Generate GDP donut chart
#'
#' Creates an interactive donut chart showing the share of top sectors in
#' total GDP, with an "Others" category for the remainder.
#'
#' @param gdp_baseline A tibble produced by [calculate_gdp()].
#' @param sector A tibble with sector names and categories.
#' @param top_n Integer. Number of top sectors to display before grouping the
#'   rest into "Lainnya" (default 15).
#' @param currency Currency code.
#' @param currency_multiplier Currency units per stored monetary unit.
#'
#' @return The plot, plotted data with formatted GDP labels, and number of named sectors.
#'
#' @export
generate_gdp_donut_chart <- function(gdp_baseline, sector, top_n = 15, currency = "IDR", currency_multiplier = 1e6) {
  total_gdp <- sum(gdp_baseline$GDP, na.rm = TRUE)
  
  gdp_sorted <- gdp_baseline %>%
    mutate(GDP = as.numeric(GDP)) %>%
    arrange(desc(GDP))
  
  # Ambil Top N sektor
  top_sectors <- gdp_sorted %>% slice_head(n = top_n) %>% select(SECTOR, GDP)
  top_count <- nrow(top_sectors)
  cols <- scales::hue_pal()(top_count)

  donut_data <- top_sectors
  if (top_count < nrow(gdp_sorted)) {
    others_gdp <- total_gdp - sum(top_sectors$GDP)
    donut_data <- bind_rows(donut_data, tibble(SECTOR = "Lainnya", GDP = others_gdp))
    cols <- c(cols, "#C8CDD2")
  }
  donut_data <- donut_data %>% mutate(CONTRIBUTION = GDP / total_gdp * 100)

  currency_prefix <- if (identical(currency, "IDR")) "Rp" else paste0(currency, " ")
  donut_data$GDP_LABEL <- paste0(currency_prefix, format_money_amount(donut_data$GDP, currency_multiplier))

  p <- plot_ly(
    donut_data,
    labels = ~SECTOR,
    values = ~GDP,
    customdata = ~GDP_LABEL,
    type = "pie",
    sort = FALSE,
    hole = 0.5,  # <- ini yang bikin bolong
    textposition = "inside",
    textinfo = "percent",
    hovertemplate = paste0(
      "<b>%{label}</b><br>",
      "NTB: %{customdata}<br>",
      "Kontribusi: %{percent}<extra></extra>"
    ),
    marker = list(
      colors = cols,
      line = list(color = "white", width = 2)
    )
  ) %>%
    layout(
      title = paste("Kontribusi NTB", top_count, "Sektor Terbesar"),
      showlegend = TRUE,
      legend = list(
        orientation = "v", 
        traceorder = "normal",
        x = 1, 
        y = 0.5,
        # Memperkecil ukuran font legend
        font = list(size = 10),
        itemwidth = 30  # Memperkecil lebar kotak warna legend agar lebih ringkas
      )
    )
  
  list(plot = p, data = donut_data, top_count = top_count)
}

#' Export Input-Output Metadata to a TXT file
#'
#' @param io_metadata List returned by [get_io_metadata()].
#' @param output_path Character. Path to save the TXT file.
#'
#' @return Invisibly returns the output path.
#' @export
export_metadata_txt <- function(io_metadata, output_path) {
  # Pastikan direktori ada
  dir.create(dirname(output_path), showWarnings = FALSE, recursive = TRUE)
  
  # Buka koneksi file
  con <- file(output_path, open = "w")
  on.exit(close(con), add = TRUE)
  
  # Tulis header
  writeLines("================================================================================", con)
  writeLines("METADATA DATA INPUT - REGIONAL ECONOMIC DESCRIPTIVE ANALYSIS", con)
  writeLines(paste0("Waktu Dibuat: ", Sys.time()), con)
  writeLines("================================================================================", con)
  writeLines("", con)
  
  # Tulis tabel ringkasan
  if (!is.null(io_metadata$metadata)) {
    writeLines("--- RINGKASAN METADATA ---", con)
    # Tangkap output print dari data.frame agar rapi di file teks
    capture.output(
      print(as.data.frame(io_metadata$metadata), row.names = FALSE),
      file = con
    )
    writeLines("", con)
  }
  
  # Tulis detail per komponen (jika ada)
  if (!is.null(io_metadata$details)) {
    writeLines("--- DETAIL KOMPONEN ---", con)
    for (comp_name in names(io_metadata$details)) {
      writeLines(paste0("\n[", toupper(comp_name), "]"), con)
      detail <- io_metadata$details[[comp_name]]
      
      # Cetak setiap elemen dalam list detail
      for (item in names(detail)) {
        val <- detail[[item]]
        # Jika val adalah vektor dengan panjang > 1, gabungkan dengan koma
        if (length(val) > 1) {
          val <- paste(val, collapse = ", ")
        }
        writeLines(paste0("  ", item, ": ", val), con)
      }
    }
  }
  
  writeLines("", con)
  writeLines("================================================================================", con)
  writeLines("AKHIR DOKUMEN", con)
  
  invisible(output_path)
}


# ==============================================================================
# UI HELP DICTIONARY & HELPER FUNCTIONS
# ==============================================================================

#' Regional Economic Descriptive UI Help Text Dictionary
#'
#' Named list of help dialog content (title + HTML body) for each input in the
#' Regional Economic Descriptive Analysis Shiny module.
#'
#' @format A named list of lists with \code{title} and \code{body}.
#' @export
regeco_help_texts <- list(
  io_file = list(
    title = "Tabel Input/Output",
    body = "<p>Berkas spreadsheet Excel (.xlsx) multi-sheet yang memuat tabel Input-Output regional serta data pendukung analisis.</p>
            <p>Pada profil data, isi Faktor Pengali Nilai Moneter dengan 1 untuk satuan penuh, 1000 untuk ribuan, atau 1000000 untuk jutaan. Gunakan skala yang sama untuk seluruh tabel. Jika baris ini tidak ada, LUMENS mengasumsikan jutaan.</p>
            <p>Gunakan lembar berikut.</p>
            <ul>
              <li><code>0. Profil Data</code>: Wilayah, tahun acuan, satuan mata uang, dan sumber data IO.</li>
              <li><code>1. Sektor Ekonomi</code>: Daftar nama sektor, kategori agregasi, dan status sektor berbasis lahan.</li>
              <li><code>2. Tabel IO</code> memuat transaksi antara, permintaan akhir, pajak, impor, dan input primer.</li>
              <li><code>3. Tenaga Kerja</code> memuat jumlah pekerja per sektor.</li>
              <li><code>4. Proposi Lahan</code> memuat proporsi luas tiap kelas penutup lahan per sektor.</li>
              <li><code>5. Laju Pertumbuhan PDRB</code> memuat laju pertumbuhan per sektor.</li>
            </ul>"
  ),
  landuse_table_file = list(
    title = "Tabel Luas Tutupan Lahan (ha)",
    body = "<p>Berkas spreadsheet Excel (.xlsx) yang memuat data luas tutupan/penggunaan lahan (hektar) di wilayah studi.</p>
            <p>Isi tahun acuan luas pada sel C2 dan sumber data pada sel G2 sesuai label di templat. Pertahankan judul kolom data di baris 3.</p>
            <p>Tabel ini menghubungkan kelas-kelas tutupan lahan dengan sektor ekonomi berbasis lahan untuk menganalisis produktivitas lahan dan koefisien kebutuhan lahan.</p>"
  ),
  landuse_table_file_rds = list(
    title = "Tabel Luas Tutupan Lahan (ha)",
    body = "<p>Berkas spreadsheet Excel (.xlsx) yang memuat data luas tutupan/penggunaan lahan (hektar) di wilayah studi.</p>
            <p>Isi tahun acuan luas pada sel C2 dan sumber data pada sel G2 sesuai label di templat. Pertahankan judul kolom data di baris 3.</p>
            <p>Tabel ini menghubungkan kelas-kelas tutupan lahan dengan sektor ekonomi berbasis lahan untuk menganalisis produktivitas lahan dan koefisien kebutuhan lahan.</p>"
  ),
  preprocessing_rds_file = list(
    title = "Preprocessing RDS",
    body = "<p>Berkas <code>descriptive_input_preprocessing.rds</code> yang dihasilkan secara otomatis dari analisis deskriptif sebelumnya.</p>
            <p>Menyimpan seluruh struktur tabel Input-Output, parameter profil, dan data pendukung yang sudah divalidasi ke dalam format R Data Serialized (RDS). Menggunakan berkas ini mempercepat proses karena data tidak perlu dibaca ulang dari Excel.</p>"
  ),
  new_lc_area = list(
    title = "Pembaharuan Luas Tutupan Lahan",
    body = "<p>Opsi untuk memperbarui data luas tutupan lahan dari berkas Excel baru saat menjalankan analisis menggunakan data praproses (RDS).</p>
            <p>Aktifkan opsi ini apabila Anda memiliki data luas tutupan lahan tahun yang berbeda/terbaru, namun ingin tetap mempertahankan struktur tabel Input-Output dari berkas RDS.</p>"
  ),
  wd = list(
    title = "Folder Output",
    body = "<p>Direktori tempat seluruh hasil analisis akan disimpan, meliputi:</p>
            <ul>
              <li>Laporan analisis interaktif (<code>ta-regeco1_report_*.html</code>)</li>
              <li>Buku kerja Excel hasil analisis (<code>Input-Output_Descriptive_Analysis.xlsx</code>)</li>
              <li>Berkas data praproses (<code>descriptive_input_preprocessing.rds</code>) dan berkas siap modul proyeksi (<code>descriptive_analysis_module_output.rds</code>)</li>
              <li>Ringkasan metadata masukan (<code>metadata_data_input.txt</code>)</li>
            </ul>"
  )
)

#' Clickable Help Icon for Regional Economic Descriptive UI
#'
#' @param id Help topic ID (matches a key in [regeco_help_texts]).
#' @return A `shiny.tag` containing an `actionLink` with a circle-question icon.
#' @export
regeco_help_icon <- function(id) {
  tags$span(
    class = "alloc-help-icon",
    actionLink(
      inputId = paste0("regeco_help_", id),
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
    regeco_help_icon(help_id)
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
      regeco_help_icon(help_id)
    )
  )
}
