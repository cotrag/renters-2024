# theme_site.R
# ggplot2 theme and palette matching cotrag.github.io: ET Book text, cream
# background, navy / brick / gray accents. Values mirror the design tokens in
# ~/cotrag.github.io/assets/css/main.scss.
#
# Usage in a post:
#   source(here::here("R", "theme_site.R"))
#   ggplot(df, aes(x, y, color = group)) +
#     geom_line() +
#     scale_color_site() +
#     labs(title = "Title", subtitle = "Subtitle", caption = "Source: ...") +
#     theme_site()
#
# Save for the web:
#   save_site(p, "figures/figure.png", width = 7, height = 4.5)

suppressPackageStartupMessages({
  library(ggplot2)
  library(sysfonts)
  library(showtext)
})

# ---- Palette ---------------------------------------------------------------
site_colors <- c(
  navy  = "#1f3a5f",  # --link: main series
  brick = "#a63d2f",  # --accent: highlight series
  gray  = "#8a8a80",  # context series
  ochre = "#b08d57",  # fourth series
  ink   = "#222222",  # --ink: text
  muted = "#6b6b63",  # --muted: secondary text, captions
  rule  = "#ddd9c8",  # --rule: grid lines, reference lines
  cream = "#fffff8"   # --bg: background
)

site_palette <- unname(site_colors[c("navy", "brick", "gray", "ochre")])

# Light fills for shaded areas (navy tinted toward the cream background)
site_fills <- c(navy_light = "#c7ced2", navy_pale = "#e4e7e6")

# ---- Fonts -----------------------------------------------------------------
# ET Book is read from the site's own font files, so figures and body text use
# the identical typeface. showtext embeds the glyphs, so the PNGs look the same
# on any machine.
site_font_dir <- path.expand("~/cotrag.github.io/assets/fonts/et-book")

if (!"et-book" %in% sysfonts::font_families()) {
  if (dir.exists(site_font_dir)) {
    sysfonts::font_add(
      "et-book",
      regular = file.path(site_font_dir, "et-book-roman-line-figures.woff"),
      bold    = file.path(site_font_dir, "et-book-bold-line-figures.woff"),
      italic  = file.path(site_font_dir, "et-book-display-italic-old-style-figures.woff")
    )
  } else {
    warning("Site fonts not found at ", site_font_dir, "; using EB Garamond instead.")
    sysfonts::font_add_google("EB Garamond", "et-book")
  }
}
showtext::showtext_auto()
showtext::showtext_opts(dpi = 300)

# ---- Theme -----------------------------------------------------------------
theme_site <- function(base_size = 14, base_family = "et-book") {
  theme_minimal(base_size = base_size, base_family = base_family) %+replace%
    theme(
      text             = element_text(family = base_family, color = site_colors[["ink"]]),
      plot.background  = element_rect(fill = site_colors[["cream"]], color = NA),
      panel.background = element_rect(fill = site_colors[["cream"]], color = NA),
      panel.grid.major = element_line(color = site_colors[["rule"]], linewidth = 0.3),
      panel.grid.minor = element_blank(),
      axis.ticks       = element_blank(),
      axis.title       = element_text(size = rel(0.9), color = site_colors[["muted"]]),
      axis.title.x     = element_text(size = rel(0.9), color = site_colors[["muted"]],
                                      margin = margin(t = 6)),
      axis.title.y     = element_text(size = rel(0.9), color = site_colors[["muted"]],
                                      angle = 90, margin = margin(r = 6)),
      axis.text        = element_text(size = rel(0.85), color = site_colors[["muted"]]),
      plot.title.position   = "plot",
      plot.caption.position = "plot",
      plot.title    = element_text(face = "italic", size = rel(1.3), hjust = 0,
                                   margin = margin(b = 4)),
      plot.subtitle = element_text(color = site_colors[["muted"]], hjust = 0,
                                   margin = margin(b = 10)),
      plot.caption  = element_text(color = site_colors[["muted"]], size = rel(0.75),
                                   hjust = 0, lineheight = 1.1, margin = margin(t = 10)),
      legend.position      = "top",
      legend.justification = "left",
      legend.title    = element_blank(),
      legend.key      = element_blank(),
      strip.text      = element_text(face = "italic", hjust = 0),
      plot.margin     = margin(12, 14, 10, 12)
    )
}

# ---- Scales ----------------------------------------------------------------
scale_color_site <- function(...) scale_color_manual(values = site_palette, ...)
scale_fill_site  <- function(...) scale_fill_manual(values = site_palette, ...)

# geom_text() and annotate() take size in mm; this converts points to mm so
# labels can be sized against base_size.
pts_to_mm <- function(points) points / ggplot2::.pt

# ---- Export ----------------------------------------------------------------
save_site <- function(plot, filename, width = 7, height = 4.5, dpi = 300) {
  ggsave(filename, plot, width = width, height = height, dpi = dpi,
         bg = site_colors[["cream"]])
}
