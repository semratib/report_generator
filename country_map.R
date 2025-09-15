#' Make country maps
#'

plot_country_map <- function(data, fill_var, subtitle_name, low_color = "#009ADE", high_color = "#80BC00") {
#, brewer_name
  max <- plyr::round_any(max(data[[fill_var]]), 10, f = ceiling)
  min <- plyr::round_any(min(data[[fill_var]]), 10, f = floor)
  
  gradient_breaks <- c(min, max)
  gradient_labs <- round(gradient_breaks)
  
  # gradient_breaks <- c(round(min(data[[fill_var]]), digits = 1), round(max(data[[fill_var]]), digits = 1))
  # gradient_labs <- round(gradient_breaks)
  
  if(country_iso=="BEN"){
    l = 1
  } else{
    l = 0
  }
  
  p <- ggplot(data) +
    geom_sf(aes_string(fill = fill_var)) +
    ggrepel::geom_label_repel(aes(label = region_, geometry = geometry), alpha = 0.75, size = 2.5, 
                              stat = "sf_coordinates", min.segment.length = 0, family = "calibri") +
    # theme_minimal(base_size = 16) +
    # scale_fill_distiller(palette = brewer_name, 
    #                      limits = gradient_breaks,
    #                      breaks = gradient_breaks, 
    #                      labels = gradient_labs, 
    #                      direction = 1,
    #                      guide = guide_colorbar()) +
    scale_fill_gradient(
      low = low_color,
      high = high_color,
      aesthetics = "fill"
      ) +
    labs(subtitle = subtitle_name) +
    theme(
      legend.position = "top",
      legend.title = element_blank(),
      legend.text = element_text(size = 9, family="calibri"),
      # legend.margin=margin(0,0,0,0),
      axis.text.x = element_blank(),
      axis.text.y = element_blank(),
      axis.ticks = element_blank(),
      axis.title.x = element_blank(),
      axis.title.y = element_blank(),
      # plot.margin = unit(c(0, 0, 0, 0), "cm"),
      plot.margin = unit(c(0, l, 0, l), "cm"),
      # text = element_text(size = 10),
      rect = element_blank(),
      # legend.margin = unit(c(0,0,0,0), "cm"),
      plot.subtitle = element_text(hjust = 0.5, size = 10, family="calibri"),
      panel.grid.major = element_line(color = "white")
    )
  
  # if(country_iso=="BEN"){
  #   p <- P
  # } else {
  #   p <- theme(plot.margin = unit(c(0, 0, 0, 0), "cm"))
  # }
  
  return(p)
}


