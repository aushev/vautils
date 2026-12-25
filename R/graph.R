require(ggplot2)

# reset graphic state
resetPar <- function() {
  dev.new()
  op <- par(no.readonly = TRUE)
  dev.off()
  op
}


gg_nogrids <- theme(panel.grid.minor=element_blank(),panel.grid.major=element_blank())

legJ.BL <- legJ.DL <- theme(legend.justification=c(0,0)); # bottom-left
legJ.TL <- legJ.UL <- theme(legend.justification=c(0,1)); # top-left
legJ.BR <- legJ.DR <- theme(legend.justification=c(1,0)); # bottom-right
legJ.TR <- legJ.UR <- theme(legend.justification=c(1,1)); # upper-right


legP.MM <- theme(legend.position=c(0.5,0.5)); # middle-middle
legP.BL <- legP.DL <- theme(legend.position=c(0,0)) + legJ.BL; # bottom-left
legP.BR <- legP.DR <- theme(legend.position=c(1,0)) + legJ.BR; # bottom-right
legP.TL <- legP.UL <- theme(legend.position=c(0,1)) + legJ.TL; # upper-left
legP.TR <- legP.UR <- theme(legend.position=c(1,1)) + legJ.TR; # upper-right

legP <- function(x,y){return(theme(legend.position=c(x, y)))}

ggX.notitle <- theme(axis.title.x = element_blank())
leg.no <- theme(legend.position="none")
ggH <- geom_hline(yintercept = 0)
ggV <- geom_vline(xintercept = 0)
ggD <- geom_abline(slope = 1)


# Multiple plot function ######################################
# from http://www.cookbook-r.com/Graphs/Multiple_graphs_on_one_page_(ggplot2)/
#
# ggplot objects can be passed in ..., or to plotlist (as a list of ggplot objects)
# - cols:   Number of columns in layout
# - layout: A matrix specifying the layout. If present, 'cols' is ignored.
#
# If the layout is something like matrix(c(1,2,3,3), nrow=2, byrow=TRUE),
# then plot 1 will go in the upper left, 2 will go in the upper right, and
# 3 will go all the way across the bottom.
#
multiplot <- function(..., plotlist=NULL, file, cols=1, layout=NULL, byrow=T) {
  library(grid)

  # Make a list from the ... arguments and plotlist
  plots <- c(list(...), plotlist)

  numPlots = length(plots)

  # If layout is NULL, then use 'cols' to determine layout
  if (is.null(layout)) {
    # Make the panel
    # ncol: Number of columns of plots
    # nrow: Number of rows needed, calculated from # of cols
    layout <- matrix(seq(1, cols * ceiling(numPlots/cols)),
                     ncol = cols, nrow = ceiling(numPlots/cols), byrow=byrow)
  }

  if (numPlots==1) {
    print(plots[[1]])

  } else {
    # Set up the page
    grid.newpage()
    pushViewport(viewport(layout = grid.layout(nrow(layout), ncol(layout))))

    # Make each plot, in the correct location
    for (i in 1:numPlots) {
      # Get the i,j matrix positions of the regions that contain this subplot
      matchidx <- as.data.frame(which(layout == i, arr.ind = TRUE))

      print(plots[[i]], vp = viewport(layout.pos.row = matchidx$row,
                                      layout.pos.col = matchidx$col))
    }
  }
}

# example usage:
# aes.point=aes(fill=Tissue, color=Run.by, shape=Run.by, label=Sample.ID)
# ggplot(data = inpdata, aes_add(aes(x=tmp.id, y=sum.pos),aes.point)) + ...
aes_add <- function(aes1,aes2){
  aesAll <- aes2
  only1 <- setdiff(names(aes1),names(aes2))
  aes1 <- aes1[only1]
  aesAll[only1] <- aes1[only1]
  return(aesAll)
}




gghist_quick <- function(values, breaks=50, to.numeric=T) {
#  browser()
  if (to.numeric==T) values <- as.numeric(values)
  hist_base <- hist(values, plot=FALSE, breaks=breaks)

  dat <- data.frame(xmin=head(hist_base$breaks, -1L),
                    xmax=tail(hist_base$breaks, -1L),
                    ymin=0.0,
                    ymax=hist_base$counts)

  ggplot(dat, aes(xmin=xmin, xmax=xmax, ymin=ymin, ymax=ymax)) +
    geom_rect(size=0.5, colour="grey30", fill="grey80")
}



gghist_slow <- function(values, breaks=50, to.numeric=T) {
#  browser()
  if (to.numeric==T) values <- as.numeric(values)
  dat <- data.frame(values=values)

  ggplot(dat, aes(x=values)) +
    geom_histogram(size=0.5, colour="grey30", fill="grey80")
}

annotation_compass <- function(label,position='N',
                               padding=grid::unit(c(0.5,0.5),"line"), ...){
  #position <- match.arg(position)
  x <- switch (position,
               W=0,NW=0,SW=0,
               N=0.5, S=0.5,
               E=1,NE=1,SE=1)
  y <- switch (position,
               S=0, SE=0,SW=0,
               E=0.5,W=0.5,
               N=1,NE=1,NW=1)
  hjust <- x
  vjust <- y
  f1 <- switch (position,
                E=-1,NE=-1,SE=-1,
                N=0,S=0,
                W=1,NW=1,SW=1 )
  f2 <- switch (position,
                N=-1,NE=-1,NW=-1,
                W=0,E=0,
                S=1, SE=1,SW=1 )
  annotation_custom(grid::textGrob(label,
                                   x=grid::unit(x,"npc") + f1*padding[1] ,
                                   y=grid::unit(y,"npc") + f2*padding[2],
                                   hjust=hjust,vjust=vjust, ...))
}




# Resolve the graphics device. Returns list(fun, bitmap, multipage); fun is NULL when ggsave() should infer it from the extension.
#  - default for PDF: cairo_pdf() (pdf() if cairo is unavailable)
#  - macOS: pdf()/cairo_pdf()/png() fail with system fonts, so use quartz
ggsaveopen_device <- function(device, ext) {
  if (is.character(device)) device <- match.fun(device)

  if (is.null(device)) {
    # Other formats (tiff, jpeg, svg, ...): let ggsave() infer the device from the extension.
    if (nzchar(ext) && !ext %in% c("pdf", "png")) {
      return(list(fun = NULL, bitmap = FALSE, multipage = FALSE))
    }
    if (ext != "png" && ext != "pdf") message("No file extension! Using pdf by default.")
    device <- if (ext == "png") grDevices::png
              else if (isTRUE(capabilities("cairo"))) grDevices::cairo_pdf
              else grDevices::pdf
  }

  is_pdf <- (device %===% grDevices::pdf) || (device %===% grDevices::cairo_pdf)
  is_png <- (device %===% grDevices::png)

  if (Sys.info()[["sysname"]] == "Darwin" && exists("quartz", mode = "function")) {
    if (is_pdf) device <- function(filename, width = 8, height = 8,            ...) {grDevices::quartz(file = filename, width = width, height = height, type = "pdf")}
    if (is_png) device <- function(filename, width = 8, height = 8, res = 300, ...) {grDevices::png(          filename, width = width, height = height, units = "in", res = res, type = "quartz")}
  }
  list(fun = device, bitmap = is_png, multipage = is_pdf)
} # e. ggsaveopen_device()


# Open device, print every plot, optionally add a debug-text page, close device.
ggsaveopen_draw <- function(device, device_args, plots, debug_text = NA, debug_fontsize = 7) {
  do.call(device, device_args)
  id <- grDevices::dev.cur()
  # Closes the device even on error; the file is complete when this function returns.
  on.exit(if (id %in% grDevices::dev.list()) grDevices::dev.off(id))

  # print.ggsurvplot()/print.ggplot() call grid.newpage() by default, which leaves a blank
  # first page on a fresh PDF device: suppress it for the first plot only.
  for (i in seq_along(plots)) {
    one_plot <- plots[[i]]
    if (inherits(one_plot, c("ggplot", "ggsurvplot"))) {
      print(one_plot, newpage = (i > 1))
    } else {
      print(one_plot)
    }
  }

  if (any(!is.na(debug_text))) {
    message("Printing debug_text.")
    grid::grid.newpage()
    grid::grid.text(
      debug_text,
      x    = grid::unit(0.02, "npc"), 
      y    = grid::unit(0.98, "npc"),
      just = c("left", "top"),
      gp   = grid::gpar(fontsize = debug_fontsize, fontfamily = "mono")
    )
  } # e. if (debug_text)
} # e. ggsaveopen_draw()

# Cross-platform ggsaveopen(): save a plot (or list of plots) to PDF/PNG and open it.
# Platform quirks are isolated in ggsaveopen_device(); path and launch use file_*().
ggsaveopen <- function(
    fn,
    inpPlot = last_plot(),
    OUT     = 2,                # 0 = skip, 1 = save only, 2 = save and open
    device  = NULL,          # function, or name such as "pdf", "png", "cairo_pdf"
    dir     = NULL,
    use_print = FALSE,      # draw with print() on an explicit device instead of ggsave()
    width = 8, height = 8, res = 300,
    debug_text = NA,        # extra last page (multipage devices, use_print path only)
    debug_fontsize = 7,
    ...) {

  if (OUT == 0) {
    message("OUT==0. Skipping saving.")
    return(invisible(FALSE))
  }

  fn  %<>% file_safeSavePath(dir, create_dir = TRUE)
  ext <- tolower(tools::file_ext(fn))
  dev <- ggsaveopen_device(device, ext)

  message("Input plot is of class:\t", paste(crayon::bold(class(inpPlot)), collapse = ", "))
  message("Saving as ", crayon::bold(fn))
  message("Working directory is ", crayon::bold(getwd()))

  # A plain list is a list of separate plots; ggplot/ggsurvplot objects are not.
  is_plot_list <- class(inpPlot) %===% "list"

  if (use_print || is_plot_list || inherits(inpPlot, "ggsurvplot")) {
    if (is.null(dev$fun)) {
      stop("Printing a plot list / ggsurvplot / use_print=TRUE to '.", ext, "' requires an explicit `device`.", call. = FALSE)
    }
    message(if (is_plot_list) "Plot is a list. Printing each plot." else "Using print")
    device_args <- c(
      list(fn, width = width, height = height),
      if (dev$bitmap) list(res = res, units = "in"),
      list(...)
    )
    ggsaveopen_draw(
      dev$fun, device_args,
      plots = if (is_plot_list) inpPlot else list(inpPlot),
      debug_text = if (dev$multipage) debug_text,
      debug_fontsize=debug_fontsize
    )
  } else {
    message("Printing with ", crayon::bold("ggsave()"))
    ggplot2::ggsave(fn, inpPlot, device = dev$fun, width = width, height = height, dpi = res, ...)
  }

  if (OUT == 1) {
    message("Saved but won't be open.")
    return(invisible(FALSE))
  }
  file_launch(fn)
  invisible(fn)
}





# https://stackoverflow.com/questions/8197559/emulate-ggplot2-default-color-palette
gg_color_hue <- function(n) {
  hues = seq(15, 375, length = n + 1)
  hcl(h = hues, l = 65, c = 100)[1:n]
}

gg_vec2colors <- function(inpVec, levs=sort(unique(inpVec)), shift=0L, valNA=NA, keepF=F){
  retval <- NULL
  inpF <- inpVec
  if (keepF==F | is.null(levels(inpVec))) inpF <- factors(as.character(inpVec), newlevels=as.character(levs))
#   N0 <- length(start) # number of colors already provided
  N  <- length(levels(inpF)) # total number of levels/colors
  if (is.numeric(shift) & length(shift)==1) retval <- gg_color_hue(N+shift)[as.numeric(inpF)+shift]
  if (is.character(shift) | length(shift)>1) retval <- shift[as.numeric(inpF)]
  if (not.na(valNA)) retval[is.na(retval)] <- valNA

#  retval <- gg_color_hue(N+shift)[as.numeric(inpF)+shift]
  return(retval)
}


gg_replace_geomlabel <- function(inpPlot){
  outPlot <- copy(inpPlot)
  for (this_layer in inpPlot$layers){
    cat('\n', paste0(bold(class(this_layer$geom)),collapse = ', '))
    if ('GeomLabel' %in% class(this_layer$geom)){
      # message('GeomLabel!')
      this_map.fill.str <- as_label(this_layer$computed_mapping$fill)
      if (this_map.fill.str=="NULL") this_map.fill.str <- as_label(this_layer$mapping$fill)
      this_data <- this_layer$data
      new_aes <- this_layer$mapping
      new_aes$fill <- NULL
      new_aes <- aes_add(new_aes, aes_string(color=this_map.fill.str))

#      browser()

      for (this_param in names(this_layer$aes_params)){
        this_param_val <- this_layer$aes_params[[this_param]]
        message(bold(this_param),'=',bold(this_param_val));
        if (this_param_val=='bold') next; # temporary clutch !!!
        if (this_param=='colour') next; # WTF?!?!?! temporary clutch !!!
        tmp <- aes_string(this_param=this_param_val)
        names(tmp) <- this_param
        new_aes <- aes_add(new_aes, tmp)
      }

      outPlot <- outPlot + geom_text(data=this_data, mapping = new_aes)
    } # e. if
  } # e. for
# browser()
  for (i in rev(seq_along(outPlot$layers))){
    this_layer <- outPlot$layers[[i]]
    if ('GeomLabel' %in% class(this_layer$geom)){
      outPlot$layers[[i]] <- NULL
    } # e. if
  } # e. for
  outPlot
}


pmod1 <- function (inp, coefs, lab.x=NA, lab.y=0.4, colors = NULL) 
{
  # browser()
  if (is.na(lab.y)) stop('lab.y argument must be not NA')
  # If colors not provided, use default colors for all labels
  if (is.null(colors)) {
    colors <- rep('black', nrow(coefs))
  } else {
    # Skip reference group (first color) and use remaining colors for labels
    colors <- colors[-1]  # Remove reference group color
    # Recycle colors if needed to match number of comparisons
    colors <- rep(colors, length.out = nrow(coefs))
  }
  
  # Get the strata names from the fit object in inp
  strata_names <- names(inp$plot$data$strata)
  # browser()
  # Process each row of coefs (each comparison group)
  cat('\n', bold(cyan(nrow(coefs))),'\n')

  for (i in seq_len(nrow(coefs))) {
    cat('\n',cyan(i),'\t')
    lab.s <- sprintf("HR = %.1f [%.1f - %.1f]", coefs$`exp(coef)`[i], coefs$CIl[i], coefs$CIh[i])
    lab.s <- lab.s %+% ifelse(coefs$p[i] < 0.0005, sprintf("\np = %.2e", coefs$p[i]), sprintf("\np = %.3f", coefs$p[i]))
    
    n.risk <- inp$plot$data[inp$plot$data$time == 0, ]$n.risk
    lab.n <- "N = " %+% paste(n.risk, collapse = "+") %+% " = " %+% sum(n.risk)
    
    if (is.na(lab.x)) {
        lab.x <- max(inp$data.survplot$time) * 0.4
        if (!is.null(inp$data.survtable)) 
            lab.x <- max(inp$data.survtable$time) * 0.4
    }
    
    # Adjust label y-position for each comparison (stack vertically)
    lab.y_adj <- lab.y - (i - 1) * 0.12
    
    # Add label with color from palette
    inp$plot <- 
      inp$plot + 
      ggplot2::annotate("text", label=lab.s, color = colors[i], x=lab.x, y=lab.y_adj, hjust=0, size=4)
  }# e. for (i)
  
  return(inp)
} # e. pmod1()




gg_labN <- function(inpPlot, yPos=Inf, vjust=1, prefix='N=', ...){
  grpX <- as_label(inpPlot$mapping$x)
  grpY <- as_label(inpPlot$mapping$y)
  if (is.null(yPos)) yPos <- 1.1 * suppressWarnings(ggplot_build(inpPlot)$layout$panel_params[[1]]$y.range[2])
  data1 <- inpPlot$data[, .(lblN=prefix%+%.N), by=c(grpX)]
  #setnames(data1,'get',grpX)
  inpPlot + geom_text(aes(label=lblN,y=yPos, fill='blue', color='blue',vjust=vjust), data = data1, ...)
#  inpPlot + geom_text(aes(label=lblN,y=yPos), data = data1, ...)
}

gg_labNb <- function(inpPlot, yPos=Inf, vjust=0, ...){
  grpX <- as_label(inpPlot$mapping$x)
  grpY <- as_label(inpPlot$mapping$y)
  if (is.null(yPos)) yPos <- 1.1 * suppressWarnings(ggplot_build(inpPlot)$layout$panel_params[[1]]$y.range[2])
  data1 <- inpPlot$data[, .(N=sumI(get(grpY))), by=c(grpX)]
  data1[,lblN := 'N='%+% N]
  #setnames(data1,'get',grpX)
#  inpPlot + geom_text(aes(label=lblN,y=yPos, fill='blue', color='blue',vjust=vjust), data = data1, ...)
  inpPlot + ggplot2::annotate('text',label=data1$lblN, x=data1$yearS, y=data1$N, vjust=vjust)
#  inpPlot + geom_text(aes(label=lblN,y=yPos), data = data1, ...)
}

gg_pie <- function(inp, colTitle='Var', colNum='Count', startAngle=0){
  if (! 'data.frame' %in% class(inp)){
    inp <- tab(inp, inpName=colTitle)
    setnames(inp,'Count',colNum)
#    DT::datatable(inp)
    # inp[[colTitle]] %<>% factor(levels = inp[[colTitle]])
  } else inp <- copy(inp)
#  setnames(inp, c(colNum,colTitle), cs('tmp.Freq tmp.Fill'))
  print(inp)
#  ggplot(inp, aes(x="", y=tmp.Freq, fill=tmp.Fill)) +
  ggplot(inp, aes_string(x="1", y=colNum, fill=colTitle)) +
    geom_bar(stat="identity", width=1, color="white") +
    coord_polar("y", start=startAngle) +
    theme_void()
}

# gg_pie(dt1, colTitle = 'Study.ID')
# gg_pie(dt.qlik.summary$Study.ID) + leg.no


stat_build_barplot <- function(inp, threshold=NA, inp.label=NA, refactor=T, showN=F, show.leg=F, labY=NA){
#  browser()
  dt.stat <- tab(inp)
  dt.stat[, inpS:=inp]
  if (refactor==T) dt.stat[, inpS:=as.character(inp)]
  if (not.na(threshold)) {
    dt.stat[as.numeric(inpS)>=threshold, inpS:=threshold %+% '+']
    dt.stat[,Count:=sum(Count),by=inpS]
    dt.stat$inp <- NULL
    dt.stat$FreqP <- NULL
    dt.stat <- unique(dt.stat)
  }
  if (refactor==T) dt.stat$inpS %<>% factor(ordered=T)

  if (F){
    dt.stat %<>% setnames('inpS', inp.label)
  }

  pRet <-
    dt.stat %>%
    ggplot(aes(x=inpS, y=Count, fill=inpS)) +
    geom_bar(stat = 'identity')

  if (not.na(inp.label)){
    pRet <- pRet + xlab(inp.label) + guides(fill=guide_legend(title=inp.label))
  }

  if (showN==T){
    pRet <- pRet + geom_text(aes(label=Count), vjust=-0.2)
  }

  if (show.leg==F) pRet <- pRet + leg.no
  if (not.na(labY)) pRet <- pRet + ylab(labY)

  pRet
}


layer_if <- function(inpDT, geom,...){
  # browser()
  catch_ret <- tryCatch(
    inpDT,
    error = function(cond) {
      warning(cond);
      return(NULL);
    }
  )

  if (is.null(catch_ret)) return(NULL);
  if (nrow(inpDT)==0) return(NULL);
  return(geom(data=inpDT,...))
}

geom_box_custom <- function(inpDT, byX, colY, q=0.25, barwidth=0.5, ...){
  dt.stat <- inpDT[,.(
    medVal=median(get(colY)),
    avgVal=median(get(colY)),
    qLow=quantile(get(colY), q),
    qHigh=quantile(get(colY), 1-q)
  ),by=c(byX)]
  dt.stat[,IQR:=qHigh-qLow]
  geom_tile(aes_string(x=byX, y='medVal', height='IQR'), data=dt.stat, width=barwidth,...)
}


gghist <- function(inpDT, val.col, col.mean='red',col.med='darkgreen', lg10=NA,col.line='grey30',col.fill='grey80', xlab=val.col, showCI=T, q_ci=0.95,...){
#   browser()
  if (!is.data.frame(inpDT) & is.null(dim(inpDT)) & length(inpDT)>0 ){
    inpDT <- data.table(value=inpDT)
    val.col <- 'value'
  }
  if (! inpDT %hasnames% val.col) stop("Can't find column with values:\t[", bold(val.col),']')

  values     <- (inpDT[[val.col]])
  if (!is.numeric(values) & !('Date' %in% class(values))) values %<>% as.numeric()
  values_num <- as.numeric(values)

  val.median <- median(values,na.rm=T)
  val.mean   <- mean(  values,na.rm=T)
  val.05     <- quantile(values_num,   (1-q_ci)/2, na.rm=T) #
  val.95     <- quantile(values_num, 1-(1-q_ci)/2, na.rm=T) #

  pHist <-
    inpDT %>%
    ggplot(aes(x=values)) +
    geom_histogram(colour=col.line,fill=col.fill,...)+
    xlab(xlab) + ylab('Counts')


  if (showCI==T) pHist <-
    pHist +
    geom_vline(xintercept = c(val.05,val.95), linetype='dashed', col='darkgrey')+
    ggplot2::annotate('text', x=val.05, y=Inf, label=round(val.05,2), col='darkgrey', angle=90, vjust=-0.5, hjust=1.2)+
    ggplot2::annotate('text', x=val.95, y=Inf, label=round(val.95,2), col='darkgrey', angle=90, vjust=-0.5, hjust=1.2)

  if (not.na(col.med)) # show vertical line for median
    pHist <- pHist +
     geom_vline(xintercept = val.median, linetype='dashed', col=col.med)+
     ggplot2::annotate('text', x=val.median, y=0, label=round(val.median,2), col=col.med, angle=90, vjust=-0.5, hjust=-0.2, fontface = 'bold')

  if (not.na(col.mean)) # show vertical line for mean
    pHist <- pHist +
     geom_vline(xintercept =   val.mean, linetype='dashed', col=col.mean)+
     ggplot2::annotate('text', x=val.mean, y=0, label=round(val.mean,2), col=col.mean, angle=90, vjust=-0.5,hjust=-0.2)

  if (lg10 %~~% 'x' | lg10 %==% T) pHist <- pHist+scale_x_log10()
  if (lg10 %~~% 'y')               pHist <- pHist+scale_y_log10()

  pHist
}





gg_va_rescale <- function(inp, base=3, basemin=1,basemax=6){
  # browser()
  if (!is.numeric(inp)) inp <- as.numeric(inp)
  inp[inp<=0] <- NA
  inp <- log10(inp)
  inp.min <- minI(inp)
  inp.max <- maxI(inp)
  inp.delta <- (inp-inp.min)
  inp.scale <- (inp.max-inp.min)
  base.scale <- basemax-basemin
  ret <- basemin + inp.delta*base.scale/inp.scale
  ret[is.na(ret)] <- base
  return(ret)
}


plot4mosaic <- function(
    inpDTmosaic,
    byX=NULL, byY=NULL, 
    xlab=byX,
    del=10,
    colors=NULL,
    colFreq='Count',
    prefix='n=',
    scaleY=F,
    showN='N',
    leg.title=NA,
    compare=NA,
    thr=0,
    na_x=T,
    na_y=T,
    replCRLF=NA){
  if (!is.null(byX) & !is.null(byY)){
#    browser()
    if (na_x==F) inpDTmosaic %<>% filter(not.na(get(byX)))
    if (na_y==F) inpDTmosaic %<>% filter(not.na(get(byY)))
    inpDTmosaic %<>% dt4mosaic(byX, byY)
  }
  if (is.null(byX)) byX <- names(inpDTmosaic)[1]
  if (is.null(byY)) byY <- names(inpDTmosaic)[2]
  inpDTmosaic[, grpSize := grpSize/del]

  # browser()


  #inpDTmosaic[,grpN:=sum(get(colFreq)),by=get(byX)]
  inpDTmosaic[,grpN := sum(get(colFreq)),by=c(byX)]
  inpDTmosaic[, lbl_byX := as.character(get(byX))][, lbl_xN := '']
  if (prefix %~~% '%$') {prefix %<>% chopRight(); showN='%';}
  if (not.na(prefix)) inpDTmosaic[, lbl_xN := '\n' %+% prefix %+% grpN]
  #inpDTmosaic[, xN := sprintf('%s\n%s%s',lbl_byX,prefix,grpN), by=.(xN,grpN)]
  if (not.na(replCRLF)) inpDTmosaic$lbl_byX %<>% gsub(replCRLF,'\n',.)
  inpDTmosaic[, xN := lbl_byX %+% lbl_xN, by=.(lbl_byX,grpN)]



  inpDTmosaic %<>% setorderv(c(byX,byY),na.last=T)
  # dt.stat4mosaic %<>% setorderv(c('Location','Stage'),na.last=T)

  #  inpDTmosaic[, yPrev:=shift(rel, fill=0),by=get(byX)]
  inpDTmosaic[, yPrev:=shift(rel, fill=0),by=c(byX)]
  #inpDTmosaic[, y0:=cumsum(yPrev),by=get(byX)]
  inpDTmosaic[, y0 := cumsum(yPrev),by=c(byX)]
  inpDTmosaic[, y1 := 1-(y0+rel/2)]

  inpDTmosaic[rel>=thr, `:=`(relLabel=percent(rel,ndig=1), CountLabel=Count)]

  # browser()

  #inpDTmosaic$byY.fill <- inpDTmosaic[[byY]]   #
  inpDTmosaic[,byY.fill:=get(byY)]
  if (is.na(leg.title)) leg.title <- byY;
  p <-
    ggplot(inpDTmosaic,
           aes(x=factor(xN),y=rel,fill=byY.fill,width=grpSize)  #aes_string(x='xN',y='rel',fill=byY,width='grpSize')
    ) +
    geom_bar(stat='identity') +
    scale_x_discrete(expand = c(0, 0)) +
    scale_y_continuous(labels = scales::percent_format(scale = 100))+
    theme(axis.text = element_text(face="bold") ) +
    guides(fill=guide_legend(title=leg.title))+
    facet_grid(as.formula('~ ' %+% byX), scales = "free", space = "free")
  if (!is.null(colors)) p <- p + scale_fill_manual(values = colors, name=byY)
  if (scaleY==F) p <- p + theme(axis.text.y = element_blank())
  #  browser()
  if (showN=='N')  p <- p + geom_text(aes(label=CountLabel, y=y1))
  if (showN=='%')  p <- p + geom_text(aes(label=relLabel, y=y1))

  if (not.na(compare)){
    #    browser()
    dt.stat1 <- inpDTmosaic[get(byY)==compare,c(byX,'Count','grpN','nP','relP'),with=F]
    print(dt.stat1)

    dt.stat2 <- inpDTmosaic[,.(byX=get(byX),byY=get(byY),Count)]
    tab2 <- dcast(as.data.table(dt.stat2),byX~byY,value.var = 'Count', fill=0)
    mtx4fisher <- as.matrix(tab2[,],rownames = 'byX')
    # mtx4fisher <- as.matrix(tab2[Test!=valOther,],rownames = 'Test')
    print(fisher.test(mtx4fisher))

  }

  p + xlab(xlab) + ylab(NULL)
}



#' @export
euler_plot <- function(inpList, pal=gg_color_hue(length(inpList)) ){
  reqq(eulerr)
  reqq(splitstackshape)
  if (!is.list(inpList)) stop('Input must be a list!')

  # Deduplicate:
  for (i in seq_along(inpList)){
    this_in <- inpList[[i]]
    if (anyDuplicated(this_in)){
      cat('\n  Element #', bold(i), '(', names(inpList)[i], ') had duplicates. ')
      n_old <- length(this_in)
      this_in %<>% unique()
      n_new <- length(this_in)
      inpList[[i]] <- this_in
      cat(bold(n_old), '->', bold(n_new))
    }
  }# e. deduplicate

  ppv <-
    inpList %>%
    euler(shape='ellipse') %>%
    plot(fills=pal,
         edges=FALSE,
         #labels=list(fontsize=10*2),
         labels=NULL,
         quantities=list(fontsize=18))
  cat('\n\n')
  print(ppv$data$original.values)

  dt.stat1 <- ppv$data$original.values %>% as.data.table(keep.rownames = T)
  names(dt.stat1) <- cs('Group Count')
  dt.stat1$Group %<>% gsub('&',' & ',.,fixed = T)
  ppv$stat1 <- dt.stat1 %>% setorder(-Count)

  dt.stat1[, Component := Group]
  dt.stat1 %<>% cSplit(splitCols='Component', sep='&', direction='long', fixed=T, drop=F, stripWhite=T, type.convert=F)
  dt.stat2 <- dt.stat1[,.(Count=sumI(Count)),by=Component]

  print(dt.stat2)

  ppv$stat2 <- dt.stat2



  ppv
}
