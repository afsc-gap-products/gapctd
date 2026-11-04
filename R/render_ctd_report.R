#' Generate AFSC CTD Cruise Summary Document
#'
#' Opens a netCDF CTD file, dynamically detects all 2D 
#' and 3D oceanographic variables, and compiles a Microsoft Word document using R Markdown.
#'
#' @param fpath File path for the netCDF (.nc) file as a character vector.
#' @param year Survey year (e.g., 2026).
#' @param region Survey region abbreviation ("EBS", "GOA", or "AI").
#' @param output_dir Character. Directory where the document will be saved. Defaults to working directory.
#' @param output_file Character. Filename for the generated Word document.
#' @param quiet Logical. Whether to suppress rendering output. Defaults to FALSE.
#'
#' @return The normalized file path of the generated Word document.
#' @export
#'
#' @importFrom rmarkdown render
#' @importFrom tools file_path_as_absolute
#' @import akgfmaps

render_ctd_report <- function(fpath,
                              year,
                              region,
                              output_dir = getwd(),
                              output_file = paste0("GAPCTD_", year, "_", region, "_Report.docx"),
                              quiet = FALSE) {
  
  if (!file.exists(fpath)) {
    stop(sprintf("netCDF file not found at: %s", fpath), call. = FALSE)
  }
  
  abs_fpath <- tools::file_path_as_absolute(fpath)
  
  # Locate template inside the installed package
  template_path <- system.file("rmarkdown", "ctd_report.Rmd", package = "gapctd")
  
  if (template_path == "") {
    stop("Report template 'ctd_report.Rmd' not found in package 'inst/rmarkdown/'.", call. = FALSE)
  }
  
  # Copy template to tempdir so rendering doesn't write scratch files to read-only package library
  temp_rmd <- file.path(tempdir(), basename(template_path))
  file.copy(template_path, temp_rmd, overwrite = TRUE)
  
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
  }
  
  message(sprintf("Generating CTD report for %s %s...", year, region))
  
  out <- rmarkdown::render(
    input = temp_rmd,
    output_file = output_file,
    output_dir = output_dir,
    params = list(
      fpath = abs_fpath,
      year = year,
      region = region
    ),
    quiet = quiet,
    envir = new.env(parent = globalenv())
  )
  
  message(sprintf("Report created: %s", out))
  return(invisible(out))
}