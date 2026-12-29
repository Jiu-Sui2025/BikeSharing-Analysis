xiamen_figure <- function(files, key, title, description) {
  file <- paste0("xiamen_", key, ".png")
  url <- paste0("xiamen-figures/", file)
  tags$figure(
    class = "analysis-figure",
    if (file %in% files) {
      tags$a(href = url, target = "_blank", rel = "noopener",
             `aria-label` = paste("在新标签页查看原图", title),
             tags$img(src = url, alt = title, loading = "lazy"))
    } else {
      p(class = "analysis-muted", "图表文件暂未找到。请检查 results/figures 目录。")
    },
    tags$figcaption(strong(title), p(description, class = "mb-0"))
  )
}
