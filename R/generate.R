#' Generate a risk assessment report
#'
#' Renders a parameterized R Markdown template into PDF or HTML output.
#'
#' @param template Character. Name of the template to use. One of
#'   \code{"daily_summary"}, \code{"entity_profile"}, \code{"trend_analysis"},
#'   or \code{"audit_report"}.
#' @param params Named list of parameters passed to the R Markdown template.
#' @param format Character. Output format: \code{"pdf"} or \code{"html"}.
#'   Defaults to \code{"pdf"}.
#' @param output_dir Character. Directory for the rendered output file.
#'   Defaults to the current working directory.
#' @param output_file Character or NULL. Custom output filename. If NULL, a
#'   default name is constructed from the template name and current timestamp.
#' @return The path to the rendered output file (invisibly).
#' @export
generate_report <- function(template,
                            params     = list(),
                            format     = c("pdf", "html"),
                            output_dir = ".",
                            output_file = NULL) {

  format <- match.arg(format)


  # Resolve template path
  template_path <- resolve_template(template)
  if (!file.exists(template_path)) {
    stop("Template not found: ", template, call. = FALSE)
  }

  # Ensure output directory exists
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
  }

  # Build output filename
  if (is.null(output_file)) {
    timestamp   <- format(Sys.time(), "%Y%m%d_%H%M%S")
    extension   <- if (format == "pdf") ".pdf" else ".html"
    output_file <- paste0(template, "_", timestamp, extension)
  }

  # Map format to rmarkdown output function
  output_format <- switch(
    format,
    pdf  = rmarkdown::pdf_document(),
    html = rmarkdown::html_document()
  )

  # Render
  rendered <- rmarkdown::render(
    input         = template_path,
    output_format = output_format,
    output_file   = output_file,
    output_dir    = output_dir,
    params        = params,
    envir         = new.env(parent = globalenv()),
    quiet         = TRUE
  )

  message("Report generated: ", rendered)
  invisible(rendered)
}


#' Resolve a template name to its file path
#'
#' Looks for the template inside \code{inst/templates/} when running from
#' source, or in the installed package location.
#'
#' @param template Character. Template name without the \code{.Rmd} extension.
#' @return Absolute path to the \code{.Rmd} file.
#' @export
resolve_template <- function(template) {
  # Try installed package path first
  pkg_path <- system.file("templates", paste0(template, ".Rmd"),
                          package = "riskreport")
  if (nzchar(pkg_path)) {
    return(pkg_path)
  }

  # Fall back to source tree
  src_path <- file.path("inst", "templates", paste0(template, ".Rmd"))
  if (file.exists(src_path)) {
    return(normalizePath(src_path))
  }

  # Return the expected path so the caller can produce a clear error

  src_path
}


#' List available report templates
#'
#' @return Character vector of template names (without extension).
#' @export
list_templates <- function() {
  # Installed location
  pkg_dir <- system.file("templates", package = "riskreport")
  if (nzchar(pkg_dir) && dir.exists(pkg_dir)) {
    files <- list.files(pkg_dir, pattern = "\\.Rmd$")
    return(tools::file_path_sans_ext(files))
  }

  # Source tree
  src_dir <- file.path("inst", "templates")
  if (dir.exists(src_dir)) {
    files <- list.files(src_dir, pattern = "\\.Rmd$")
    return(tools::file_path_sans_ext(files))
  }

  character(0)
}


#' Validate report parameters against a template's expected inputs
#'
#' @param template Character. Template name.
#' @param params Named list of parameters.
#' @return TRUE invisibly if valid; stops with an error otherwise.
#' @export
validate_params <- function(template, params) {
  if (!is.list(params)) {
    stop("`params` must be a named list.", call. = FALSE)
  }

  required <- template_required_params(template)
  missing  <- setdiff(required, names(params))

  if (length(missing) > 0) {
    stop("Missing required parameters for '", template, "': ",
         paste(missing, collapse = ", "), call. = FALSE)
  }

  invisible(TRUE)
}


#' Return required parameter names for a given template
#'
#' @param template Character. Template name.
#' @return Character vector of required parameter names.
#' @keywords internal
template_required_params <- function(template) {
  switch(
    template,
    daily_summary  = c("date", "risk_threshold"),
    entity_profile = c("entity_id"),
    trend_analysis = c("start_date", "end_date"),
    audit_report   = c("entity_id", "audit_date"),
    character(0)
  )
}
