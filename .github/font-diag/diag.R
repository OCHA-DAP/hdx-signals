# Temporary diagnostic: which font setup renders text on this runner.
# Usage: Rscript .github/font-diag/diag.R <case>
case <- commandArgs(trailingOnly = TRUE)[1]
out_dir <- "font-diag-out"
dir.create(out_dir, showWarnings = FALSE)
out <- function(ext = "png") file.path(out_dir, paste0(case, ".", ext))

extra_lib <- Sys.getenv("DIAG_EXTRA_LIB")
if (grepl("^(latest|ragg)", case) && nzchar(extra_lib)) {
  .libPaths(c(extra_lib, .libPaths()))
}

library(ggplot2)

make_plot <- function(family) {
  ggplot(mtcars, aes(wt, mpg)) +
    geom_point() +
    geom_text(aes(label = cyl), family = family, nudge_y = 1) +
    labs(
      title = "1,234 internal displacements since 27 October",
      subtitle = "Subtitle text", caption = "Source: test"
    ) +
    theme(text = element_text(family = family, size = 12))
}

use_showtext <- function(dpi) {
  sysfonts::font_add_google("Roboto", "Roboto")
  sysfonts::font_add_google("Merriweather", "Merriweather")
  showtext::showtext_auto()
  showtext::showtext_opts(dpi = dpi)
  cat("showtext", as.character(packageVersion("showtext")),
      "sysfonts", as.character(packageVersion("sysfonts")), "\n")
}

switch(
  case,
  plain_png = ggsave(out(), make_plot("sans"), width = 6, height = 4, dpi = 300),
  showtext_dpi300 = {
    use_showtext(300)
    ggsave(out(), make_plot("Roboto"), width = 6, height = 4, dpi = 300)
  },
  showtext_dpi96 = {
    use_showtext(96)
    ggsave(out(), make_plot("Roboto"), width = 6, height = 4, dpi = 96)
  },
  showtext_builtin_font = {
    showtext::showtext_auto()
    showtext::showtext_opts(dpi = 300)
    ggsave(out(), make_plot("wqy-microhei"), width = 6, height = 4, dpi = 300)
  },
  showtext_pdf = {
    use_showtext(300)
    ggsave(out("pdf"), make_plot("Roboto"), width = 6, height = 4)
  },
  showtext_fontinfo = {
    use_showtext(300)
    print(sysfonts::font_families())
    files <- list.files(tempdir(), pattern = "[.](ttf|otf|woff2?)$", recursive = TRUE, full.names = TRUE)
    print(data.frame(file = basename(files), size = file.size(files)))
    for (f in utils::head(files, 3)) print(readBin(f, "raw", 8))
  },
  real_theme = {
    box::use(src/images/plots/theme_signals)
    p <- make_plot("Roboto") + theme_signals$theme_signals()
    ggsave(out(), p, width = 6, height = 4, dpi = 300)
  },
  latest_showtext_dpi300 = {
    use_showtext(300)
    ggsave(out(), make_plot("Roboto"), width = 6, height = 4, dpi = 300)
  },
  ragg_systemfonts = {
    cat("systemfonts", as.character(packageVersion("systemfonts")),
        "ragg", as.character(packageVersion("ragg")), "\n")
    for (fam in c("Roboto", "Merriweather")) systemfonts::require_font(fam)
    ggsave(out(), make_plot("Roboto"), width = 6, height = 4, dpi = 300, device = ragg::agg_png)
  },
  stop("unknown case: ", case)
)
cat("CASE_OK", case, "\n")
