\name{ocai_outputs}
\alias{ocai_plots}
\alias{ocai_tables}
\alias{ocai_export}
\title{Create and export OCAI charts and tables}
\usage{
ocai_plots(result)
ocai_tables(result)
ocai_export(result, directory, figures = TRUE, tables = TRUE)
}
\arguments{
  \item{result}{Object returned by \code{ocai_analyze()}.}
  \item{directory}{Destination directory. It will be created if necessary.}
  \item{figures}{Whether to export charts in PNG and SVG.}
  \item{tables}{Whether to export the formatted HTML tables and their XLSX data.}
}
\description{Builds charts and publication tables from an existing analysis.
The exporter always writes respondent workbooks, SPSS-ready XLSX and CSV
profiles, the validation CSV, and \code{please cite me.txt}.}
\value{\code{ocai_plots()} returns named ggplot objects.
\code{ocai_tables()} returns named gt tables.
\code{ocai_export()} returns the destination path invisibly.}
