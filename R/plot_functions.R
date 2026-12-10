#1. Custom Themes ----
#ak_plot_theme
ak_plot_theme <- function(..., base_size = 12) {
  theme(
    text = element_text(size = base_size),
    axis.ticks = element_blank(),
    axis.title = element_text(color = "black",
                              face = "bold"),
    axis.text = element_text(color = "black",
                             face = "bold"),
    axis.text.x = element_text(angle = 40, hjust =0.6, vjust = 0.8),
    plot.title.position = "plot",
    plot.title = element_text(size = 16,
                              #face = "bold",
                              color = "black",
                              vjust = 5),
    plot.subtitle = element_text(color = "black",
                                 hjust = 0.5),
    plot.caption = element_text(size = 8,
                                face = "italic",
                                color = "black"),
    panel.grid.minor = element_blank(),
    panel.grid.major =  element_line(color = "#e0e0e0"),
    panel.grid.major.x = element_blank(), #maybe..
    panel.background = element_rect(fill = "#ffffff"),
    plot.background = element_blank(),
    panel.border = element_blank())
}



#2. Stat Summary Functions ----
#this is a function for the stat_summary pointrange geom
mean_peak <- function(x) {
  data.frame(y = (mean(x) + 0.0001),
             ymax = max(x),
             ymin = mean(x))
}

#95%CI calculation.. calculating t-value because of small sample sizes
#t-value*(sd/sqrt(n))
mean_95CI <- function (x) {
  data.frame(y = (mean(x) + 0.001),
  ymax = mean(x) + qt(p = .05/2, df=length(x)-1, lower.tail = FALSE) *(sd(x)/sqrt(length(x))),
  ymin= mean(x) - qt(p = .05/2, df=length(x)-1, lower.tail = FALSE) *(sd(x)/sqrt(length(x))))
}
###



#3a. stat_summary_plot ----
#plot change in mean across n most recent dates + visualize all jumps, with max value highlighted, plus track real changes using TEM
stat_summary_plot <- function (nm_data, y, colour1, tt_helper, title) { #clunky but need the tt_helper for a weird tooltip bug
 
  TEM_df <- nm_data %>%
    group_by(date_ddmmyear) %>%
    dplyr::summarise(mean = mean({{y}})) %>%
    mutate(diff = c(0,diff(mean)))

  TEM <- sqrt((sum(TEM_df$diff)^2) / (2 * nrow(TEM_df)))
  
  TEM_df <- TEM_df %>%
    mutate(real = ifelse(abs(diff) > TEM, "*", NA))
  
  p <- ggplot(nm_data, aes(x = factor(date_ddmmyear, ordered = T), text = date_ddmmyear2)) +
    geom_hline(aes(yintercept = mean({{y}})), alpha = 0.3, linetype = 2, linewidth = 1.5) + #prob want this to plot the all time average
    stat_summary(aes(y = {{y}}), fun.data=mean_peak, geom="pointrange", size = 4, color = colour1) +
    stat_summary(aes(y = {{y}}), fun = "mean", geom = "point", size = 4, color = colour1) +
    stat_summary(aes(y = {{y}}), fun = "max", geom = "point", size = 2, color = colour1) +
    stat_summary(aes(y = {{y}}, group = 5), fun = "mean", geom = "line", linewidth = 1, color = colour1) +
    geom_jitter(aes(y = {{y}}), shape = 1, size = 2, alpha = 0.3, width = 0.2) +
    geom_text(data = TEM_df, aes(x = factor(date_ddmmyear, ordered = T), y = mean, label = real), inherit.aes = FALSE, size = 5, vjust = -0.5, nudge_x = 0.1) +
    ak_plot_theme() +
    scale_x_discrete(labels = function(x) format(as.Date(x), "%b %e, %Y")) +
    #theme(axis.text.x = element_text(angle = 40, hjust =0.6, vjust = 0.8)) +
    #axis.text.y = element_text(size = 6)) +
    # annotate(geom = "text",
    #          x = factor(nm_data$date_ddmmyear),
    #          y = 0,
    #          label = nm_data$date_ddmmyear2,
    #          vjust = 3.5) +   #this adds the format that I want but messes with entire chart
    # theme(axis.text.x = element_blank()) +
    labs(
      x = NULL,
      y = NULL,
      title = NULL)
  
  with_options(list(digits = 4), ggplotly(p, tooltip = c("text"))) %>%
    style(hovertemplate = "<b>%{text}</b> <br><i>Mean:</i>  %{y}<extra></extra>",traces = 3) %>%
    style(text = paste(nm_data$x1, "\n",
                       tt_helper), traces = 5) %>%
    style(hoverinfo = "skip", traces = c(1,2,4)) %>%
    config(displaylogo = FALSE) %>%
    config(modeBarButtonsToRemove = c("hoverCompare", "hoverclosest", "zoomIn2d", "zoomOut2d")) %>%
    style(textposition = "top") %>% # For the geom_text to scale properly with all metrics
    layout(margin = list(t = 10, b = 0, l = 0))
    #config(scrollZoom = TRUE)
}
###


#3b. stat_summary_plot2 ----
#edits for secondary objectives
stat_summary_plot2 <- function (nm_data, y, tt_helper, title) { #clunky but need the tt_helper for a weird tooltip bug
  p <- nm_data %>%
    ggplot(aes(x = factor(date_ddmmyear), text = date_ddmmyear2)) +
    geom_hline(aes(yintercept = mean(.data[[y]])), alpha = 0.3, linetype = 2, linewidth = 1.5) + #problem here..?
    stat_summary(aes(y = .data[[y]]), fun.data=mean_peak, geom="pointrange", size = 4, color="#5C5C6B") +
    stat_summary(aes(y = .data[[y]]), fun = "mean", geom = "point", size = 4, color = "#5C5C6B") +
    stat_summary(aes(y = .data[[y]]), fun = "max", geom = "point", size = 2, color="#5C5C6B") +
    stat_summary(aes(y = .data[[y]], group = 5), fun = "mean", geom = "line", linewidth = 1, color="#5C5C6B") +
    geom_jitter(aes(y = .data[[y]]), shape = 1, size = 2, alpha = 0.3, width = 0.2) +
    ak_plot_theme() +
    #theme(axis.text.x = element_text(angle = 40, hjust =0.6, vjust = 0.8)) +
          #axis.text.y = element_text(size = 12)) +
    labs(x = NULL, y = NULL, title = title)
  
  with_options(list(digits = 4), ggplotly(p, tooltip = c("text"))) %>%
    style(hovertemplate = "<b>%{text}</b> <br><i>Mean:</i>  %{y}<extra></extra>",traces = 3) %>%
    style(text = paste(nm_data$x1, "\n",
                       tt_helper), traces = 5) %>%
    style(hoverinfo = "skip", traces = c(2,4)) %>%
    config(displaylogo = FALSE) %>%
    config(modeBarButtonsToRemove = c("hoverCompare", "hoverclosest", "zoomIn2d", "zoomOut2d")) %>%
    layout(margin = list(t = 0, b = 0, l = 0))
}

#3c. stat_summary_plot 3 ----
#Regression Line
stat_summary_plot3 <- function (nm_data, y, colour1, tt_helper, title) { #clunky but need the tt_helper for a weird tooltip bug
  p <- nm_data %>%
    ggplot(aes(x = factor(date_ddmmyear, ordered = T), text = date_ddmmyear2)) +
    geom_line(stat = "smooth", method = "lm", aes(y = {{y}}, group = 1), fullrange = T,  alpha = 0.4, linetype = 2, linewidth = 1.5, color = "#5C5C6B") +
    stat_summary(aes(y = {{y}}), fun.data=mean_peak, geom="pointrange", size = 4, color = colour1) +
    stat_summary(aes(y = {{y}}), fun = "mean", geom = "point", size = 4, color = colour1) +
    stat_summary(aes(y = {{y}}), fun = "max", geom = "point", size = 2, color = colour1) +
    stat_summary(aes(y = {{y}}, group = 5), fun = "mean", geom = "line", linewidth = 1, color = colour1) +
    geom_jitter(aes(y = {{y}}), shape = 1, size = 2, alpha = 0.3, width = 0.2) +
    ak_plot_theme() +
    #theme(axis.text.x = element_text(angle = 40, hjust =0.6, vjust = 0.8)) +
          #axis.text.y = element_text(size = 12)) +
    # annotate(geom = "text",
    #          x = factor(nm_data$date_ddmmyear),
    #          y = 0,
    #          label = nm_data$date_ddmmyear2,
    #          vjust = 3.5) +   #this adds the format that I want but messes with entire chart
    # theme(axis.text.x = element_blank()) +
    labs(
      x = NULL,
      y = NULL,
      title = title)
  
  with_options(list(digits = 4), ggplotly(p, tooltip = c("text"))) %>%
    style(text = paste(nm_data$x1, "\n",
                       tt_helper), traces = 5) %>%
    
    style(
      hovertemplate = "<b>%{text}</b> <br><i>Mean:</i>  %{y}<extra></extra>",
      traces = c(3)
    ) %>%
    style(hoverinfo = "skip", traces = c(1,2,4)) %>%
    config(displaylogo = FALSE) %>%
    config(modeBarButtonsToRemove = c("hoverCompare", "hoverclosest", "zoomIn2d", "zoomOut2d"))  #%>%
  #config(scrollZoom = TRUE)
}


#3d. stat_summary_plot 4 ----
#95%CI i.e. for when we dont care about the max value but more about the spread i.e. TTS
stat_summary_plot4 <- function (nm_data, y, colour1, tt_helper, title) { #clunky but need the tt_helper for a weird tooltip bug
  
  TEM_df <- nm_data %>%
    group_by(date_ddmmyear) %>%
    dplyr::summarise(mean = mean({{y}})) %>%
    mutate(diff = c(0,diff(mean)))
  
  TEM <- sqrt((sum(TEM_df$diff)^2) / (2 * nrow(TEM_df))) # 0.423
  
  TEM_df <- TEM_df %>%
    mutate(real = ifelse(abs(diff) > TEM, "*", NA))
  
  p <- ggplot(nm_data, aes(x = factor(date_ddmmyear, ordered = T), text = date_ddmmyear2)) +
    geom_hline(aes(yintercept = mean({{y}})), alpha = 0.3, linetype = 2, linewidth = 1.5) + #prob want this to plot the all time average
    stat_summary(aes(y = {{y}}), fun.data=mean_95CI, geom="pointrange", size = 4, color = colour1) +
    stat_summary(aes(y = {{y}}), fun = "mean", geom = "point", size = 4, color = colour1) +
    stat_summary(aes(y = {{y}}, group = 5), fun = "mean", geom = "line", linewidth = 1, color = colour1) +
    geom_jitter(aes(y = {{y}}), shape = 1, size = 2, alpha = 0.3, width = 0.2) +
    geom_text(data = TEM_df, aes(x = factor(date_ddmmyear, ordered = T), y = mean, label = real), inherit.aes = FALSE, size = 5, vjust = -0.5, nudge_x = 0.1) +
    scale_x_discrete(labels = function(x) format(as.Date(x), "%b %e, %Y")) +
    ak_plot_theme() +
    #theme(axis.text.x = element_text(angle = 40, hjust =0.6, vjust = 0.8)) +
    labs(
      x = NULL,
      y = NULL,
      title = title)
  
  with_options(list(digits = 4), ggplotly(p, tooltip = c("text"))) %>%
    style(hovertemplate = "<b>%{text}</b> <br><i>Mean:</i>  %{y}<extra></extra>",traces = 3) %>%
    style(text = paste(nm_data$x1, "\n",
                       tt_helper), traces = 4) %>%
    style(hoverinfo = "skip", traces = c(2)) %>%
    config(displaylogo = FALSE) %>%
    config(modeBarButtonsToRemove = c("hoverCompare", "hoverclosest", "zoomIn2d", "zoomOut2d")) %>%
    style(textposition = "top") %>% # For the geom_text to scale properly with all metrics
    layout(margin = list(t = 10, b = 0, l = 0))
}

#3d. Stat_Summary_Highlight ... kind of works
stat_sum_highlight <- function(data, y, colour, var, title){
  TEM_df <- data %>%
    group_by(date_ddmmyear) %>%
    dplyr::summarise(mean = mean(.data[[var]])) %>%
    mutate(diff = c(0,diff(mean)))
  
  TEM <- sqrt((sum(TEM_df$diff)^2) / (2 * nrow(TEM_df))) # 0.423
  
  TEM_df <- TEM_df %>%
    mutate(real = ifelse(abs(diff) > TEM, "*", NA))
  
  d <- highlight_key(data, ~y)
  
  p <- ggplot(d, aes(x = factor(date_ddmmyear, ordered = T), text = date_ddmmyear2)) +
    geom_hline(aes(yintercept = mean(y)), alpha = 0.3, linetype = 2, linewidth = 1.5) + #prob want this to plot the all time average
    stat_summary(aes(y = y), fun.data=mean_peak, geom="pointrange", size = 4, color = colour) +
    stat_summary(aes(y = y), fun = "mean", geom = "point", size = 4, color = colour) +
    stat_summary(aes(y = y), fun = "max", geom = "point", size = 2, color = colour) +
    stat_summary(aes(y = y, group = 5), fun = "mean", geom = "line", linewidth = 1, color = colour) +
    geom_jitter(aes(y = y), shape = 1, size = 2, alpha = 0.3, width = 0.2) +
    geom_text(data = TEM_df, aes(x = factor(date_ddmmyear, ordered = T), y = mean, label = real), inherit.aes = FALSE, size = 5, vjust = -0.5, nudge_x = 0.1) +
    ak_plot_theme() +
    #theme(axis.text.x = element_text(angle = 40, hjust =0.6, vjust = 0.8)) +
    labs(x = NULL, y = NULL, title = title)
  
  ggg <-  with_options(list(digits = 4), ggplotly(p, tooltip = c("text"))) %>%
    style(hovertemplate = "<b>%{text}</b> <br><i>Mean:</i>  %{y}<extra></extra>",traces = 3) %>%
    style(text = paste(data$x1, "\n",
                       y), traces = 5) %>%
    style(hoverinfo = "skip", traces = c(1,2,4)) %>%
    config(displaylogo = FALSE) %>%
    config(modeBarButtonsToRemove = c("hoverCompare", "hoverclosest", "zoomIn2d", "zoomOut2d")) %>%
    style(textposition = "top") %>% # For the geom_text to scale properly with all metrics
    layout(margin = list(t = 10, b = 0, l = 0))
  
  highlight(ggg, on = "plotly_click", off = "plotly_doubleclick")
}


#3c. Symmetry plots  ----
#(percentage asymmetry)
BA_plot_percent <- function (BA_data, y1, y2, colour1, colour2) {
  p1 <- BA_data %>%
  ggplot(aes(x = factor(date_ddmmyear), text = date_ddmmyear2)) +
    geom_hline(yintercept = 0, alpha = 0.2, linetype = 2, linewidth = 1.5, color = "green") +
    geom_hline(yintercept = -15, alpha = 0.2, linetype = 2, linewidth = 1.5, color = "red") +
    geom_hline(yintercept = 15, alpha = 0.2, linetype = 2, linewidth = 1.5, color = "red") +
    annotate(geom = 'text', x = tail(factor(BA_data$date_ddmmyear, ordered = F), 1), y = -26, label = "R", alpha = 0.1, size = 20) +
    annotate(geom = 'text', x = tail(factor(BA_data$date_ddmmyear, ordered = F), 1), y = 21, label = "L", alpha = 0.1, size = 20) +
    stat_summary(aes(y = {{y1}}), fun.data=mean_95CI, geom="pointrange", position = position_nudge(x = -0.05), size = 3, color= colour1, alpha = 0.8) +
    stat_summary(aes(y = {{y1}}, group = 5), fun = "mean", geom = "line", linewidth = 1 , position = position_nudge(x = -0.05),color= colour1, alpha = 0.3) +
    stat_summary(aes(y = {{y2}}), fun.data=mean_95CI, geom="pointrange", position = position_nudge(x = 0.05), size = 3, color= colour2, alpha = 0.8) +
    stat_summary(aes(y = {{y2}}, group = 5), fun = "mean", geom = "line", linewidth = 1, position = position_nudge(x = 0.05), color= colour2, alpha = 0.3) +
    geom_point(aes(y = {{y1}}, color = {{y1}}), shape = 1, size = 2, alpha = 0.5, color = colour1, position = position_jitternudge(nudge.from = "jittered", width = 0.05,  x = -0.15)) +
    geom_jitter(aes(y = {{y2}}, color = {{y2}}), shape = 1, size = 2, alpha = 0.5, color = colour2, position = position_jitternudge(nudge.from = "jittered", width = 0.05,  x = 0.15)) +
    scale_x_discrete(labels = function(x) format(as.Date(x), "%b %e, %Y")) +
    scale_y_continuous(limits = c(-30,30), breaks = seq(-30,30,5), oob = scales::squish) +
    #ylim((0-max(abs(c(BA_data$balng, BA_data$basht)))),(0+max(abs(c(BA_data$balng, BA_data$basht))))) +
    ak_plot_theme() +
    theme(#axis.text.x = element_text(angle = 40, hjust =0.6, vjust = 0.8),
          #axis.text.y = element_text(size = 12),
          title = element_text(size = 16, face = "bold"),
          panel.grid.major =  element_line(color = "#f7f7f7")) +
    labs(
      x = NULL,
      y = NULL)
  
  ggplotly(p1, tooltip = c("text")) %>%
    style(hovertemplate = paste("<b>%{text}</b> <br><i>Mean:</i>  %{y}<extra></extra>", "%", ifelse(mean(BA_data$balng) > 0, "L", "R")),traces = 7) %>%
    style(hovertemplate = paste("<b>%{text}</b> <br><i>Mean:</i>  %{y}<extra></extra>", "%", ifelse(mean(BA_data$basht) > 0, "L", "R")),traces = 9) %>%
    style(text = paste(BA_data$x1, "\n", "ECC: ", BA_data$balng, "%", ifelse(BA_data$balng > 0, "L", "R")), traces = 10) %>%
    style(text = paste(BA_data$x1, "\n", "CON: ", BA_data$basht, "%", ifelse(BA_data$basht > 0, "L", "R")), traces = 11) %>%
    style(hoverinfo = "skip", traces = c(6,8)) %>%
    config(displaylogo = FALSE) %>%
    config(modeBarButtonsToRemove = c("hoverCompare", "hoverclosest", "zoomIn2d", "zoomOut2d"))
}
###


BA_plot_percent_sj <- function (BA_data, y1, y2, colour1, colour2) {
  p1 <- BA_data %>%
    ggplot(aes(x = factor(date_ddmmyear), text = date_ddmmyear2)) +
    geom_hline(yintercept = 0, alpha = 0.2, linetype = 2, linewidth = 1.5, color = "green") +
    geom_hline(yintercept = -15, alpha = 0.2, linetype = 2, linewidth = 1.5, color = "red") +
    geom_hline(yintercept = 15, alpha = 0.2, linetype = 2, linewidth = 1.5, color = "red") +
    stat_summary(aes(y = {{y1}}), fun.data=mean_95CI, geom="pointrange", position = position_nudge(x = -0.05), size = 3, color= colour1, alpha = 0.8) +
    stat_summary(aes(y = {{y1}}, group = 5), fun = "mean", geom = "line", linewidth = 1 , position = position_nudge(x = -0.05),color= colour1, alpha = 0.3) +
    stat_summary(aes(y = {{y2}}), fun.data=mean_95CI, geom="pointrange", position = position_nudge(x = 0.05), size = 3, color= colour2, alpha = 0.8) +
    stat_summary(aes(y = {{y2}}, group = 5), fun = "mean", geom = "line", linewidth = 1, position = position_nudge(x = 0.05), color= colour2, alpha = 0.3) +
    geom_point(aes(y = {{y1}}, color = {{y1}}), shape = 1, size = 2, alpha = 0.5, color = colour1, position = position_jitternudge(nudge.from = "jittered", width = 0.05,  x = -0.15)) +
    geom_jitter(aes(y = {{y2}}, color = {{y2}}), shape = 1, size = 2, alpha = 0.5, color = colour2, position = position_jitternudge(nudge.from = "jittered", width = 0.05,  x = 0.15)) +
    scale_y_continuous(limits = c(-30,30), breaks = seq(-30,30,5), oob = scales::squish) +
    #ylim((0-max(abs(c(BA_data$balng, BA_data$basht)))),(0+max(abs(c(BA_data$balng, BA_data$basht))))) +
    ak_plot_theme() +
    theme(#axis.text.x = element_text(angle = 40, hjust =0.6, vjust = 0.8),
          #axis.text.y = element_text(size = 12),
          title = element_text(size = 16, face = "bold"),
          panel.grid.major =  element_line(color = "#f7f7f7")) +
    labs(
      x = NULL,
      y = NULL)
  
  ggplotly(p1, tooltip = c("text")) %>%
    style(hovertemplate = paste("<b>%{text}</b> <br><i>Mean:</i>  %{y}<extra></extra>", "%", ifelse(mean(BA_data$basht) > 0, "L", "R")),traces = 5) %>%
    style(hovertemplate = paste("<b>%{text}</b> <br><i>Mean:</i>  %{y}<extra></extra>", "%", ifelse(mean(BA_data$baland) > 0, "L", "R")),traces = 7) %>%
    style(text = paste(BA_data$x1, "\n", "CON: ", BA_data$basht, "%", ifelse(BA_data$basht > 0, "L", "R")), traces = 8) %>%
    style(text = paste(BA_data$x1, "\n", "LAND: ", BA_data$baland, "%", ifelse(BA_data$baland > 0, "L", "R")), traces = 9) %>%
    style(hoverinfo = "skip", traces = c(4,6)) %>%
    config(displaylogo = FALSE) %>%
    config(modeBarButtonsToRemove = c("hoverCompare", "hoverclosest", "zoomIn2d", "zoomOut2d"))
}
###


#BALand
BALand_plot_percent <- function (BA_data, y1, title) {
  p2 <- BA_data %>%
    ggplot(aes(x = factor(date_ddmmyear), text = date_ddmmyear2)) +
    geom_hline(yintercept = 0, alpha = 0.3, linetype = 2, linewidth = 1.5, color = "green") +
    geom_hline(yintercept = -15, alpha = 0.3, linetype = 2, linewidth = 1.5, color = "red") +
    geom_hline(yintercept = 15, alpha = 0.3, linetype = 2, linewidth = 1.5, color = "red") +
    stat_summary(aes(y = {{y1}}), fun.data=mean_95CI, geom="pointrange", size = 5, color="#5C5C6B", alpha = 1.0) +
    stat_summary(aes(y = {{y1}}), fun = "mean", geom = "point", size = 4, color = "#5C5C6B") +
    stat_summary(aes(y = {{y1}}, group = 5), fun = "mean", geom = "line", linewidth = 1, color="#5C5C6B", alpha = 0.3) +
    geom_jitter(aes(y = {{y1}}, color = {{y1}}), shape = 1, size = 3, color = "#5C5C6B", alpha = 0.3, width = 0.1) +
    scale_y_continuous(limits = c(-25,25), breaks = seq(-25,25,5)) +
    ak_plot_theme() +
    scale_x_discrete(labels = function(x) format(as.Date(x), "%b %e, %Y")) +
    theme(#axis.text.x = element_text(angle = 40, hjust =0.6, vjust = 0.8),
          #axis.text.y = element_text(size = 12),
          title = element_text(size = 16, face = "bold")) +
    labs(
      x = NULL,
      y = NULL,
      title = title)
  
  ggplotly(p2, tooltip = c("text")) %>%
    style(hovertemplate = paste("<b>%{text}</b> <br><i>Mean:</i>  %{y}<extra></extra>", "%", ifelse(mean(BA_data$baland) > 0, "L", "R")),traces = 5) %>%
    style(text = paste("Landing ", BA_data$x1, "\n", BA_data$baland, "%", ifelse(BA_data$baland > 0, "L", "R")), traces = 6) %>%
    style(hoverinfo = "skip", traces = c(4)) %>%
    config(displaylogo = FALSE) %>%
    config(modeBarButtonsToRemove = c("hoverCompare", "hoverclosest", "zoomIn2d", "zoomOut2d"))
}
###

#3d. Symmetry plots (magnitudes) ----
BA_plot_magnitude <- function (BA_data, y1, y2, color1, color2, tthelper1, tthelper2) {
  y_low <- round(min(c(tthelper1, tthelper2)),-1)
  p1 <- BA_data %>%
    ggplot(aes(x = factor(date_ddmmyear), text = date_ddmmyear2)) +
    stat_summary(aes(y = {{y1}}), fun = "mean", geom = "bar", fill = color1, just = 1, width = 0.4, alpha = 0.7) +
    stat_summary(aes(y = {{y2}}), fun = "mean", geom = "bar", fill = color2, just = 0, width = 0.4, alpha = 0.7) +
    geom_point(aes(y = {{y1}}, color = {{y1}}), shape = 21, size = 2, alpha = 0.5, color = "black", fill = color1, position = position_jitternudge(nudge.from = "jittered", width = 0.15,  x = -0.25)) +
    geom_point(aes(y = {{y2}}, color = {{y2}}), shape = 21, size = 2, alpha = 0.5, color = "black", fill = color2, position = position_jitternudge(nudge.from = "jittered", width = 0.15,  x = 0.25)) +
    ak_plot_theme() +
    scale_x_discrete(labels = function(x) format(as.Date(x), "%b %e, %Y")) +
    theme(#axis.text.x = element_text(angle = 40, hjust =0.6, vjust = 0.8),
          title = element_text(size = 16, face = "bold")) +
    labs(
      x = NULL,
      y = NULL) +
    coord_cartesian(ylim = c(y_low, NA))
  
  with_options(list(digits = 4), ggplotly(p1, tooltip = c("text"))) %>%
    style(hovertemplate = "<b>%{text}</b> <br><i>Mean:</i>  %{y}<extra></extra>",traces = c(1,2)) %>%
    style(text = paste(BA_data$x1, "\n",
                       tthelper1), traces = 3) %>%
    style(text = paste(BA_data$x1, "\n",
                       tthelper2), traces = 4) %>%
    config(displaylogo = FALSE) %>%
    config(modeBarButtonsToRemove = c("hoverCompare", "hoverclosest", "zoomIn2d", "zoomOut2d"))
}

#3e. Barplot for 1 variable ----
imtp_barplot <- function (BA_data, y1, color1, tthelper1, title) {
  y_low <- round(min(c(tthelper1)),-1)
  p1 <- BA_data %>%
    ggplot(aes(x = factor(date_ddmmyear), text = date_ddmmyear2)) +
    stat_summary(aes(y = {{y1}}), fun = "max", geom = "bar", fill = color1, width = 0.5, alpha = 0.7) +
    geom_point(aes(y = {{y1}}, color = {{y1}}), shape = 21, size = 2, alpha = 0.5, color = "black", fill = color1) +
    ak_plot_theme() +
    theme(#axis.text.x = element_text(angle = 40, hjust =0.6, vjust = 0.8),
          title = element_text(size = 16, face = "bold")) +
    labs(
      x = NULL,
      y = NULL,
      title = title) 
  #+ coord_cartesian(ylim = c(y_low, NA))
  
  with_options(list(digits = 4), ggplotly(p1, tooltip = c("text"))) %>%
    style(hovertemplate = "<b>%{text}</b> <br><i>Max:</i>  %{y}<extra></extra>",traces = c(1)) %>%
    style(text = paste(BA_data$x1, "\n",
                       tthelper1), traces = 2) %>%
    config(displaylogo = FALSE) %>%
    config(modeBarButtonsToRemove = c("hoverCompare", "hoverclosest", "zoomIn2d", "zoomOut2d"))
}

#Stat Summary Plot with text showing jump number
stat_summary_plot_text <- function (nm_data, y, colour1, tt_helper, title) { #clunky but need the tt_helper for a weird tooltip bug
  
  TEM_df <- nm_data %>%
    group_by(date_ddmmyear) %>%
    dplyr::summarise(mean = mean({{y}})) %>%
    mutate(diff = c(0,diff(mean)))
  
  TEM <- sqrt((sum(TEM_df$diff)^2) / (2 * nrow(TEM_df)))
  
  TEM_df <- TEM_df %>%
    mutate(real = ifelse(abs(diff) > TEM, "*", NA))
  
  p <- ggplot(nm_data, aes(x = factor(date_ddmmyear, ordered = T), text = date_ddmmyear2)) +
    geom_hline(aes(yintercept = mean({{y}})), alpha = 0.3, linetype = 2, linewidth = 1.5) + #prob want this to plot the all time average
    stat_summary(aes(y = {{y}}), fun.data=mean_peak, geom="pointrange", size = 4, color = colour1) +
    stat_summary(aes(y = {{y}}), fun = "mean", geom = "point", size = 4, color = colour1) +
    stat_summary(aes(y = {{y}}), fun = "max", geom = "point", size = 2, color = colour1) +
    stat_summary(aes(y = {{y}}, group = 5), fun = "mean", geom = "line", linewidth = 1, color = colour1) +
    geom_jitter(aes(y = {{y}}), shape = 1, size = 2, alpha = 0.3, position = position_jitter(seed =1)) +
    geom_text(aes(y = {{y}}, label = Jump), size = 4, alpha = 0.1, position = position_jitter(seed =1)) +
    geom_text(data = TEM_df, aes(x = factor(date_ddmmyear, ordered = T), y = mean, label = real), inherit.aes = FALSE, size = 5, vjust = -0.5, nudge_x = 0.1) +
    ak_plot_theme() +
    labs(
      x = NULL,
      y = NULL,
      title = title)
  
  with_options(list(digits = 4), ggplotly(p, tooltip = c("text"))) %>%
    style(hovertemplate = "<b>%{text}</b> <br><i>Mean:</i>  %{y}<extra></extra>",traces = 3) %>%
    style(text = paste(nm_data$x1, "\n",
                       tt_helper, "cm"), traces = 5) %>%
    style(hoverinfo = "skip", traces = c(1,2,4,6,7)) %>%
    config(displaylogo = FALSE) %>%
    config(modeBarButtonsToRemove = c("hoverCompare", "hoverclosest", "zoomIn2d", "zoomOut2d")) %>%
    style(textposition = "top") %>% # For the geom_text to scale properly with all metrics
    layout(margin = list(t = 10, b = 0, l = 0))
}



#Card Templates ----
plot_card1 <- function(header, output, footer){ #plotly card w/ large header
  card(
    #height = 300,
    class = "border-light",
    full_screen = TRUE,
    card_header(header, class = "h3 bg-transparent border-light"),
    card_body(
      class = "p-0 ",
      plotlyOutput(output)),
    card_footer(footer, class = "bg-transparent border-light")
  )
}

plot_card2 <- function(output){ #plotly card, no header
  card(
    full_screen = TRUE,
    class = "border-light",
    card_body(
      class = "p-0",
    plotlyOutput(output))
  )
}

plot_card3 <- function(header, output){ #plotly card w/ small header
  card(
    full_screen = TRUE,
    class = "border-light",
    card_header(header, class = "h5 bg-transparent border-light"),
    card_body(
      class = "p-0",
      plotlyOutput(output))
  )
}

plot_card4 <- function(header, output){ #plotly card w/ small header, no borders
  card(
    full_screen = TRUE,
    class = "border-primary border-0",
    card_header(header, class = "h6 bg-transparent border-primary border-0"),
    card_body(
      class = "p-0",
      plotlyOutput(output))
  )
}

plot_card5 <- function(output){ #plotly card, no header, no border
  card(
    full_screen = TRUE,
    class = "p-0 border-primary border-0",
    card_body(
      class = "p-0",
      plotlyOutput(output))
  )
}

















#4. 

#Bar plot for when data is collected once
#Includes measures that might have a meaningful outcome score of 0 (i.e passive knee extension)
plot_ind_phase_outcomes_old <- function(phase, outcome){
  
  df <- phase %>%
    dplyr::filter(outcome_measure == outcome)
  
  p <- df %>%
    ggplot(aes(x = as.factor(date), y = value, fill = side, group = side, text = date_ddmmyear2)) +
    geom_col(position = position_dodge(preserve = 'single'), alpha = 0.7) +
    geom_point(data = subset(df, value == 0), aes(fill = side), shape = 15, position = position_nudge(x = 0.1, y = 0.03), alpha = 0.8) +
    ak_plot_theme() +
    #scale_x_date(breaks = "1 day", date_labels = "%b %d") +
    scale_x_discrete(labels = function(x) format(as.Date(x), "%b %e")) +
    labs(y = outcome, x = NULL) +
    scale_fill_manual(
      values = c(
        Left  = if (inj_side == "Left") "red"   else "black",
        Right = if (inj_side == "Right") "red"  else "black"
      ),
      guide = "none")
  
  ggplotly(p, tooltip = c("text")) %>%
    layout(legend = list(orientation = "h", x = 0.3, y = -0.25)) %>%
    style(hovertemplate = paste("<b>%{text}</b> <br><i>Score:</i>  %{y}<extra></extra>"),traces = c(1,2)) %>%
    style(hovertemplate = paste("<b>%{text}</b> <br><i>Score:</i>  0<extra></extra>"),traces = c(3,4,5)) %>%
    config(displaylogo = FALSE) %>%
    config(modeBarButtonsToRemove = c("hoverCompare", "hoverclosest", "zoomIn2d", "zoomOut2d"))
}


#Plot Ind Phase Outcomes When Zero is a potential score
plot_ind_phase_outcomes <- function(phase, outcome){
  
  df <- phase %>%
    dplyr::filter(outcome_measure == outcome) %>%
    dplyr::mutate(
      hover_text = paste0("<b>", date_ddmmyear2, "</b>", "<br><i>Side:</i> ", side, "<br><i>Score:</i> ", value),
      zero_label = ifelse(value == 0, "0", "")
    )
  
  pd <- position_dodge2(width = 0.9, preserve = "single")
  
  side_colors <- c(
    Left  = if (inj_side == "Left") "red"   else "black",
    Right = if (inj_side == "Right") "red"  else "black"
  )
  
  p <- ggplot(df, aes(x = as.factor(date), y = value, fill = side, group = side)) +
    geom_col(aes(text = hover_text), position = pd, alpha = 0.7) +
    geom_text(aes(y = ifelse(value == 0, 0.05, value), label = zero_label, color = side, text = hover_text),
      position = pd, vjust = 0.5,
      size = 4,
      show.legend = FALSE
    ) +
    ak_plot_theme() +
    theme(legend.position = "none") +
    scale_x_discrete(labels = function(x) format(as.Date(x), "%b %e")) +
    labs(y = NULL, x = NULL) +
    scale_fill_manual(values = side_colors, guide = "none") +
    scale_color_manual(values = side_colors, guide = "none")
  
  ggplotly(p, tooltip = "text") %>%
    #layout(legend = list(orientation = "h", x = 0.3, y = -0.25)) %>%
    config(displaylogo = FALSE) %>%
    config(modeBarButtonsToRemove = c("hoverCompare", "hoverclosest", "zoomIn2d", "zoomOut2d"))
}



#Bar plot for magnitude outcomes of max score + geom_point for all outcome scores
plot_iso_magnitude <- function(data, outcome){
  
  
  df <- data %>%
    dplyr::filter(test == outcome)
  
  p <-  df %>%
    ggplot(aes(x = as.factor(date_ddmmyear), fill = limb, group = limb, text = date_ddmmyear2)) +
    stat_summary(aes(y = peak_force_kg), fun = "max", geom = "bar", just = 1, width = 0.4, alpha = 0.7, position = position_dodge(width = 0.4)) +
    geom_point(aes(y = peak_force_kg), shape = 21, size = 2, alpha = 0.5, color = "black", position = position_dodge(width = 0.4)) +
    ak_plot_theme() +
    scale_x_discrete(labels = function(x) format(as.Date(x), "%b %e")) +
    labs(y = "Peak Force (kg)", x = NULL) +
    scale_fill_manual(
      values = c(
        Left  = if (inj_side == "Left") "red"   else "black",
        Right = if (inj_side == "Right") "red"  else "black"
      ),
      guide = "none")
  
  ggplotly(p)
  
  ggplotly(p, tooltip = c("text")) %>%
    layout(legend = list(orientation = "h", x = 0.3, y = -0.2)) %>%
    style(hovertemplate = paste("<b>%{text}</b> <br><i>Max:</i>  %{y}<extra></extra>"),traces = c(1,2)) %>%
    style(hovertemplate = paste("<b>%{text}</b> <br><i>Score:</i>  %{y}<extra></extra>"),traces = c(3,4)) %>%
    config(displaylogo = FALSE) %>%
    config(modeBarButtonsToRemove = c("hoverCompare", "hoverclosest", "zoomIn2d", "zoomOut2d"))
  
}



#Bar plot for magnitude outcomes of max score + geom_point for all outcome scores
plot_iso_magnitude2 <- function(data, outcome){
  
  
  df <- data %>%
    dplyr::filter(outcome_measure == outcome)
  
  p <-  df %>%
    ggplot(aes(x = as.factor(date), fill = side, group = side, text = date_ddmmyear2)) +
    stat_summary(aes(y = value), fun = "max", geom = "bar", just = 1, width = 0.4, alpha = 0.7, position = position_dodge(width = 0.4)) +
    geom_point(aes(y = value), shape = 21, size = 2, alpha = 0.5, color = "black", position = position_dodge(width = 0.4)) +
    ak_plot_theme() +
    scale_x_discrete(labels = function(x) format(as.Date(x), "%b %e, %Y")) +
    labs(y = outcome, x = NULL) +
    scale_fill_manual(
      values = c(
        Left  = if (inj_side == "Left") "red"   else "black",
        Right = if (inj_side == "Right") "red"  else "black"
      ),
      guide = "none")
  
  ggplotly(p)
  
  ggplotly(p, tooltip = c("text")) %>%
    layout(legend = list(orientation = "h", x = 0.3, y = -0.25)) %>%
    style(hovertemplate = paste("<b>%{text}</b> <br><i>Max:</i>  %{y}<extra></extra>"),traces = c(1,2)) %>%
    style(hovertemplate = paste("<b>%{text}</b> <br><i>Score:</i>  %{y}<extra></extra>"),traces = c(3,4)) %>%
    config(displaylogo = FALSE) %>%
    config(modeBarButtonsToRemove = c("hoverCompare", "hoverclosest", "zoomIn2d", "zoomOut2d"))
  
}


#Bar plot for magnitude outcomes of max score + geom_point for all outcome scores
barplot_one_var <- function(data, outcome, unit){
  
  df <- data %>%
    dplyr::filter(outcome_measure == outcome)
  
  p <-  df %>%
    ggplot(aes(x = as.factor(date), text = date_ddmmyear2)) +
    stat_summary(aes(y = value), fun = "max", geom = "bar", just = 1, width = 0.4, alpha = 0.7) +
    #geom_point(aes(y = value), shape = 21, size = 2, alpha = 0.5, color = "black", position = position_dodge(width = 0.4)) +
    ak_plot_theme() +
    scale_x_discrete(labels = function(x) format(as.Date(x), "%b %e, %Y")) +
    labs(y = outcome, x = NULL)
  
  ggplotly(p, tooltip = c("text")) %>%
    #layout(legend = list(orientation = "h", x = 0.3, y = -0.25)) %>%
    style(hovertemplate = paste("<b>%{text}</b> <br><i>Load:</i>  %{y}<extra></extra>", unit),traces = c(1)) %>%
    config(displaylogo = FALSE) %>%
    config(modeBarButtonsToRemove = c("hoverCompare", "hoverclosest", "zoomIn2d", "zoomOut2d"))
  
}



# Individualised wellness flags --------------------------------------------
# For wellness items where a HIGHER score is WORSE (fatigue, stress,
# muscle soreness, knee pain), all on a 0-10 scale.
#
# Each day is compared with the athlete's own baseline: the mean and SD of
# their most recent `window` entries from the previous `max_days` days
# (today is excluded). Using entries rather than calendar days means
# missed days don't stop the baseline from forming.
#   Amber = more than 1 SD above baseline (and at least `min_rise` points)
#   Red   = more than 2 SD above baseline, or at/above `abs_red`
#           (fixed limits only apply once a baseline exists)
# Optional fixed limits (used for knee pain, per Buckthorpe et al. 2024):
#   safe_max: scores at or below this are never flagged
#   min_rise: amber also requires a rise of at least this many points
#   abs_red:  scores at or above this are always red
# Optional fixed-change mode (used for knee circumference, per Jakobsen 2010):
#   amber_rise: amber when the value is more than this many units above
#               baseline (replaces the SD rules); green when more than this below
#   red_rise:   red when the value is more than this many units above baseline
wellness_flags <- function(dates, values,
                           window   = 7,   # entries used for the baseline
                           max_days = 28,  # how far back to look for them
                           min_n    = 5,   # entries needed before flagging starts
                           sd_floor = 1,   # stops tiny SDs from over-flagging
                           safe_max = NA,
                           min_rise = NA,
                           abs_red  = NA,
                           amber_rise = NA,
                           red_rise   = NA) {
  dates <- as.Date(dates)
  n_obs <- length(values)
  base_mean <- rep(NA_real_, n_obs)
  base_sd   <- rep(NA_real_, n_obs)
  
  for (i in seq_len(n_obs)) {
    # Earlier entries within the lookback period, oldest to newest
    idx  <- which(dates < dates[i] & dates >= dates[i] - max_days & !is.na(values))
    idx  <- idx[order(dates[idx])]
    prev <- tail(values[idx], window)   # most recent `window` entries
    if (length(prev) >= min_n) {
      base_mean[i] <- mean(prev)
      base_sd[i]   <- max(sd(prev), sd_floor)
    }
  }
  
  z    <- (values - base_mean) / base_sd
  rise <- values - base_mean
  
  flag <- if (!is.na(amber_rise)) dplyr::case_when(
    is.na(values)                                  ~ NA_character_,
    is.na(base_mean)                               ~ "Baseline",
    !is.na(red_rise) & rise > red_rise             ~ "Red",
    rise > amber_rise                              ~ "Amber",
    rise < -amber_rise                             ~ "Decrease",
    TRUE                                           ~ "Normal"
  ) else dplyr::case_when(
    is.na(base_mean)                               ~ "Baseline",
    !is.na(abs_red) & values >= abs_red            ~ "Red",
    z < -1                                         ~ "Decrease",
    !is.na(safe_max) & values <= safe_max          ~ "Normal",
    z > 2                                          ~ "Red",
    z > 1 & (is.na(min_rise) |
               values - base_mean >= min_rise)       ~ "Amber",
    TRUE                                           ~ "Normal"
  )
  
  colour <- dplyr::case_when(
    flag == "Red"      ~ "#D71920",   # CSI red
    flag == "Amber"    ~ "#E69F00",   # amber
    flag == "Decrease" ~ "#009E73",   # green
    flag == "Baseline" ~ "gray70",    # not enough history yet
    is.na(flag)        ~ NA_character_,
    TRUE               ~ "gray40"
  )
  
  data.frame(
    base_mean = base_mean,
    base_sd   = base_sd,
    upper_1sd = base_mean + base_sd,
    upper_2sd = base_mean + 2 * base_sd,
    lower_1sd = base_mean - base_sd,
    z         = z,
    flag      = flag,
    colour    = colour
  )
}



# Today's wellness flags for the snapshot plot ------------------------------
# Same individualised logic as plot_wellness(), one row per wellness item.
wellness_today <- function(day = lubridate::today(tzone = "America/Vancouver")) {
  
  wellness_vars <- c("fatigue", "stress", "muscle_soreness", "knee_soreness")
  wellness_hist <- daily_mon_raw %>% arrange(date, timestamp)
  
  bind_rows(lapply(wellness_vars, function(v) {
    f <- if (v == "knee_soreness") {
      wellness_flags(wellness_hist$date, wellness_hist[[v]],
                     safe_max = 2, min_rise = 1, abs_red = 5)
    } else {
      wellness_flags(wellness_hist$date, wellness_hist[[v]])
    }
    data.frame(date = as.Date(wellness_hist$date), variable = v,
               value = wellness_hist[[v]]) %>%
      bind_cols(f)
  })) %>%
    filter(date == as.Date(day)) %>%
    transmute(variable, value,
              mean = base_mean, lower = lower_1sd, upper = upper_1sd,
              Flag = flag, Colour = colour) %>%
    mutate(var_label = pretty_var(variable) %>%
             forcats::fct_relevel(c("Fatigue", "Stress", "Muscle Soreness", "Knee Soreness")) %>%
             forcats::fct_rev())
}


# Today's knee circumference flag for the snapshot plot ---------------------
# Same rules as plot_circumference(): amber when more than 1 cm above the
# recent baseline (Jakobsen et al. 2010), green when more than 1 cm below.
# Returns zero rows if circumference wasn't measured on `day`.
circumference_today <- function(day = lubridate::today(tzone = "America/Vancouver")) {
  
  hist <- daily_mon_raw %>%
    arrange(date, timestamp) %>%
    select(date, value = knee_circumference) %>%
    filter(!is.na(value))
  
  if (nrow(hist) == 0) return(data.frame())
  
  bind_cols(hist, wellness_flags(hist$date, hist$value, min_n = 3, amber_rise = 1)) %>%
    mutate(date = as.Date(date)) %>%
    filter(date == as.Date(day)) %>%
    slice_tail(n = 1) %>%
    transmute(var_label = "Circumference", value,
              mean = base_mean, lower = base_mean - 1, upper = base_mean + 1,
              Flag = flag, Colour = colour)
}


# Daily monitoring snapshot ------------------------------------------------
# Today's sleep, wellness and (if measured) knee circumference, stacked as
# one patchwork plot. Used on the home page and the wellness dashboard.
plot_daily_snapshot <- function(day = lubridate::today(tzone = "America/Vancouver")) {
  
  today <- daily_mon_raw %>%
    filter(as.Date(date) == as.Date(day))
  
  has_today <- nrow(today) > 0 &&
    any(is.finite(unlist(select(today, -date, -timestamp))))
  
  if (!has_today) {
    return(htmltools::div(
      style = "display:flex;align-items:center;justify-content:center;width:100%;height:100%;min-height:220px;",
      class = "ak-no-data",
      paste("No Data Yet for", format(as.Date(day), "%b %d, %Y"))
    ))
  }
  
  # Shared look for all three panels
  snapshot_theme <- theme(
    axis.title = element_blank(),
    axis.text.y = element_text(size = 16, face = "bold", margin = margin(r = 6)),
    axis.text.x = element_text(size = 14),
    panel.grid.major.y = element_blank(),
    legend.position = "none"
  )
  
  #1a) Wellness: individualised flags (see wellness_flags())
  today_wellness <- wellness_today(day)
  
  p_well <- ggplot(today_wellness) +
    geom_col(aes(x = var_label, y = value), width = 0.5, fill = today_wellness$Colour) +
    geom_errorbar(aes(x = var_label, ymin = lower, ymax = upper), linewidth = 1, width = 0.5, na.rm = TRUE) +
    geom_point(aes(x = var_label, y = mean), size = 2, shape = 23, fill = "#0072B2", stroke = 1.5, na.rm = TRUE) +
    geom_text(aes(x = var_label, y = value, label = value), position = position_stack(vjust = .5),
              fontface = "bold", color = "white", size = 8) +
    scale_y_continuous(limits = c(0, 10), breaks = seq(0, 10, 2),
                       expand = expansion(mult = c(0, 0.05)), oob = scales::oob_squish) +
    ak_plot_theme() +
    snapshot_theme +
    coord_flip()
  
  #1b) Sleep: compared with the previous 28 days (mean +/- 1 SD)
  sleep_hist <- daily_mon_raw %>%
    filter(as.Date(date) < as.Date(day), as.Date(date) >= as.Date(day) - 28) %>%
    pull(hours_of_sleep)
  sleep_mean <- mean(sleep_hist, na.rm = TRUE)
  sleep_sd   <- sd(sleep_hist, na.rm = TRUE)
  
  today_sleep <- today %>%
    slice_tail(n = 1) %>%
    transmute(var_label = pretty_var("hours_of_sleep"),
              value = hours_of_sleep,
              mean  = sleep_mean,
              lower = sleep_mean - sleep_sd,
              upper = sleep_mean + sleep_sd) %>%
    mutate(Colour = case_when(
      value < lower ~ "#D55E00",   # less sleep than usual
      value > upper ~ "#009E73",   # more sleep than usual
      TRUE          ~ "gray40"
    ))
  
  p_sleep <- ggplot(today_sleep) +
    geom_col(aes(x = var_label, y = value), width = 0.5, fill = today_sleep$Colour) +
    geom_errorbar(aes(x = var_label, ymin = lower, ymax = upper), linewidth = 1, width = 0.5, na.rm = TRUE) +
    geom_point(aes(x = var_label, y = mean), size = 2, shape = 23, fill = "#0072B2", stroke = 1.5, na.rm = TRUE) +
    geom_text(aes(x = var_label, y = value, label = value), position = position_stack(vjust = .5),
              fontface = "bold", color = "white", size = 8) +
    scale_y_continuous(limits = c(0, 12), breaks = 0:12,
                       expand = expansion(mult = c(0, 0.05)), oob = scales::oob_squish) +
    ak_plot_theme() +
    snapshot_theme +
    coord_flip()
  
  #1c) Knee circumference (optional: only shown on days it was measured)
  today_circ <- circumference_today(day)
  
  if (nrow(today_circ) == 0) {
    return(p_sleep / p_well + plot_layout(heights = c(1, 4)))
  }
  
  # Zoom to +/- 4 cm around the baseline so a 1 cm change is visible
  centre   <- if (is.na(today_circ$mean)) today_circ$value else today_circ$mean
  circ_lim <- c(floor(centre - 4), ceiling(centre + 4))
  
  p_circ <- ggplot(today_circ) +
    geom_col(aes(x = var_label, y = value), width = 0.5, fill = today_circ$Colour) +
    { if (!is.na(today_circ$mean)) list(
      geom_errorbar(aes(x = var_label, ymin = lower, ymax = upper), linewidth = 1, width = 0.5),
      geom_point(aes(x = var_label, y = mean), size = 2, shape = 23, fill = "#0072B2", stroke = 1.5)) } +
    geom_text(aes(x = var_label, y = (circ_lim[1] + value) / 2, label = paste0(value, " cm")),
              fontface = "bold", color = "white", size = 8) +
    ak_plot_theme() +
    snapshot_theme +
    theme(axis.text.x = element_blank(),
          panel.grid.major.x = element_blank(),
          panel.grid.minor.x = element_blank(),
          panel.grid.minor.y = element_blank()) +
    coord_flip(ylim = circ_lim)
  
  p_sleep / p_well / p_circ + plot_layout(heights = c(1, 4, 1))
}


#Wellness Plots

plot_wellness <- function(outcome, days = 28, show_dates = FALSE) {
  
  v1 <- daily_mon_raw %>%
    arrange(date, timestamp) %>%
    select(date, value = all_of(outcome))
  
  # Flags use the full history; knee pain adds the fixed limits
  # from Buckthorpe et al. 2024 (safe at <= 2, +1 point rise, red at >= 5)
  if (outcome == "knee_soreness") {
    flags <- wellness_flags(v1$date, v1$value,
                            safe_max = 2, min_rise = 1, abs_red = 5)
  } else {
    flags <- wellness_flags(v1$date, v1$value)
  }
  
  v1 <- bind_cols(v1, flags) %>%
    mutate(date = as.Date(date),
           tooltip = paste0("<b>", format(date, "%b %e, %Y"), "</b><br>Score: ", value))
  
  # Show only the most recent `days` (use days = Inf for the full history)
  if (is.finite(days)) {
    v1 <- filter(v1, date > max(date) - days)
  }
  
  # Only draw the SD band and baseline diamond on days that have a baseline
  # (plotly errors on empty layers, so skip them entirely when there are none)
  v_base <- filter(v1, !is.na(base_mean))
  baseline_layers <- if (nrow(v_base) > 0) list(
    geom_errorbar(data = v_base, aes(ymin = lower_1sd, ymax = upper_1sd),
                  linewidth = 1, width = 0.5),
    geom_point(data = v_base, aes(y = base_mean), size = 2, shape = 23,
               fill = "#0072B2", stroke = .5)
  )
  
  # Month labels on the x-axis for longer views; hidden on the home page
  x_axis <- if (show_dates) {
    scale_x_date(breaks = "1 month", labels = scales::label_date("%b"))
  } else {
    theme(axis.text.x = element_blank())
  }
  
  p_value <- ggplot(v1, aes(x = date, y = value)) +
    geom_col(aes(text = tooltip), fill = v1$colour, alpha = 0.9, width = 0.8) +
    baseline_layers +
    geom_text(aes(label = value), position = position_stack(vjust = .5),
              angle = 90, fontface = "bold", color = "white", size = 3) +
    scale_y_continuous(limits = c(0, 10), breaks = seq(0, 10, 2), oob = oob_squish) +
    ak_plot_theme() +
    theme(axis.title.x = element_blank(),
          axis.title.y = element_blank()) +
    x_axis
  
  p_ly <- ggplotly(p_value, tooltip = "text") %>%
    plotly::config(displayModeBar = FALSE) %>%
    layout(margin = list(t = 10, b = 0, l = 0)) %>%
    plotly_build()
  
  # Tooltips on the bars only: skip the band, diamond and number labels
  p_ly$x$data <- lapply(p_ly$x$data, function(tr) {
    if (!identical(tr$type, "bar")) tr$hoverinfo <- "skip"
    tr
  })
  
  p_ly
}


plot_circumference <- function(days = 28, show_dates = FALSE) {
  
  v1 <- daily_mon_raw %>%
    arrange(date, timestamp) %>%
    select(date, value = knee_circumference) %>%
    filter(!is.na(value))
  
  if (nrow(v1) == 0) {
    return(htmltools::div(class = "ak-no-data",
                          style = "padding:2rem;text-align:center;",
                          "No knee circumference measurements yet"))
  }
  
  # Amber when more than 1 cm above the recent baseline (Jakobsen et al. 2010);
  # green when more than 1 cm below. No red level for circumference.
  flags <- wellness_flags(v1$date, v1$value, min_n = 3, amber_rise = 1)
  
  v1 <- bind_cols(v1, flags) %>%
    mutate(date = as.Date(date),
           tooltip = paste0("<b>", format(date, "%b %e, %Y"), "</b><br>Circumference: ",
                            value, " cm"))
  
  if (is.finite(days)) {
    v1 <- filter(v1, date > max(date) - days)
  }
  
  # Baseline diamond with a +/- 1 cm band, on days that have a baseline
  v_base <- filter(v1, !is.na(base_mean))
  baseline_layers <- if (nrow(v_base) > 0) list(
    geom_errorbar(data = v_base, aes(ymin = base_mean - 1, ymax = base_mean + 1),
                  linewidth = 1, width = 0.5, colour = "gray60"),
    geom_point(data = v_base, aes(y = base_mean), size = 2, shape = 23,
               fill = "#0072B2", stroke = .5)
  )
  
  x_axis <- if (show_dates) {
    scale_x_date(breaks = "1 month", labels = scales::label_date("%b"))
  } else {
    theme(axis.text.x = element_blank())
  }
  
  p_value <- ggplot(v1, aes(x = date, y = value)) +
    geom_line(colour = "gray70", linewidth = 0.6) +
    baseline_layers +
    geom_point(aes(text = tooltip), colour = v1$colour, size = 3.5) +
    scale_y_continuous(expand = expansion(add = 1.5)) +
    ak_plot_theme() +
    theme(axis.title.x = element_blank(),
          axis.title.y = element_blank()) +
    x_axis
  
  p_ly <- ggplotly(p_value, tooltip = "text") %>%
    plotly::config(displayModeBar = FALSE) %>%
    layout(margin = list(t = 10, b = 0, l = 0)) %>%
    plotly_build()
  
  # Tooltips on the measurement points only (the last layer)
  last <- length(p_ly$x$data)
  p_ly$x$data <- lapply(seq_along(p_ly$x$data), function(k) {
    tr <- p_ly$x$data[[k]]
    if (k != last) tr$hoverinfo <- "skip"
    tr
  })
  
  p_ly
}


plot_sleep <- function (outcome){
  
  v1 <- daily_mon_raw %>%
    arrange(date, timestamp) %>%
    select(date, timestamp, value = all_of(outcome)) %>%
    filter(date > daily_mon_most_recent-28) %>%
    mutate(avg = lag(cummean(value)))
  
  n <- seq_along(v1$value) #just creating a sequence, essentially a row number
  m <- cumsum(v1$value) /n #this one plus the one above just does a cummean I guess
  m2 <- cumsum(v1$value * v1$value) / n #
  v <- (m2 - m * m) * (n / (n - 1)) #
  s <- sqrt(v) #st dev
  CoV <- s/m #Cov
  
  v1$CoV <- CoV
  
  v1 <- v1 %>%
    mutate(Upper = round(avg + (avg * CoV),2),
           Lower = round(avg - (avg * CoV),2)) %>%
    mutate(Flag = case_when(
      value < Lower ~ "Decrease",
      value > Upper ~ "Increase",
      TRUE ~ "Normal"
    )) %>%
    mutate(Colour = case_when(
      Flag == "Normal" ~ "gray40",
      Flag == "Decrease" ~ "#D55E00",
      Flag == "Increase" ~ "#009E73"
    ))
  
  p_value <- v1 %>%
    mutate(date = as.Date(date)) %>%          # or as.Date(timestamp)
    ggplot(aes(x = date, y = value)) +
    geom_col(fill = v1$Colour, alpha = 0.9, width = 0.8) +
    geom_errorbar(aes(ymin = Lower, ymax = Upper), size = 1, width = 0.5) +
    geom_point(aes(y = avg), size = 2, shape = 23, fill = "#0072B2", stroke = .5) +
    geom_text(aes(label = value), position = position_stack(vjust = .5), angle = 90, fontface = "bold", color = "white", size = 2) +
    #scale_x_date(breaks = "1 month", labels = label_date("%b")) + 
    #scale_y_continuous(limits = c(0, 5), oob = oob_squish) +
    ak_plot_theme() +
    theme(axis.title.x = element_blank(),
          axis.title.y = element_blank(),
          axis.text.x = element_blank()
    )
  
  ggplotly(p_value) %>%
    plotly::config(displayModeBar = FALSE) %>%
    style(hoverinfo = "skip", traces = c(5)) %>%
    layout(margin = list(t = 10, b = 0, l = 0))
  
}








goals_progress_bar <- function(
    met, total,
    label = "Goals met",
    width = "100%",
    accent = "#D71920",   # table accent (red)
    border = "#A7A9AC",   # table border grey
    track_bg = "#FCFCFC", # header/stripe light bg
    fill_from = "#2E7D32",# green gradient start
    fill_to   = "#4CAF50" # green gradient end
) {
  pct <- if (total > 0) round(100 * met / total) else 0
  
  tagList(
    tags$style(HTML(sprintf("
      .ak-pb-wrap   { margin-top:12px; font-family:'Open Sans',system-ui,-apple-system,Segoe UI,Roboto,Arial,sans-serif; }
      .ak-pb-meta   { display:flex; justify-content:space-between; font-size:0.95rem; margin-bottom:6px; color:#222; }
      .ak-pb-meta strong{ color:%s; font-weight:700; } /* accent like table title */
      .ak-pb       { background:%s; border:1px solid %s; border-radius:10px; height:14px; overflow:hidden; }
      .ak-pb__fill { height:100%%; background:linear-gradient(90deg,%s,%s); transition:width .3s ease; }
    ", accent, track_bg, border, fill_from, fill_to))),
    div(class = "ak-pb-wrap",
        div(class = "ak-pb-meta",
            tags$strong(sprintf("%s: %d/%d", label, met, total)),
            span(sprintf("%d%%", pct))
        ),
        div(
          class = "ak-pb",
          role = "progressbar",
          `aria-valuemin` = "0",
          `aria-valuemax` = "100",
          `aria-valuenow` = pct,
          style = sprintf("width:%s;", width),
          div(class = "ak-pb__fill", style = sprintf("width:%d%%;", pct))
        )
    )
  )
}