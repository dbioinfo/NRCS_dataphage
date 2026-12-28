# ==============================================================================
# Data Ingestion: Field Data
#
# Every tab uses a sidebar layout, and nothing is computed until that tab's
# Refresh button is clicked.
#
# Anything marked  ##>>> REPLACE  is a placeholder for contingent code that likely
# needs to be modified when adapting to a local system
# ==============================================================================

library(ggfx)
library(ggh4x)
library(shiny)
library(bslib)
library(shinyWidgets)  
library(shinyFiles)     
library(readxl)
library(DT)
library(patchwork)
library(gt)
library(colorspace)
library(ggrepel)
library(ggnewscale)
library(tidyverse)


#select <- dplyr::select

###########
# CONFIG

WDIR <<- "."
#setwd(WDIR)
ID_COL <<- "PlotID"
NCORES <<- min(max(1,parallel::detectCores()-1), 8)

##>>> REPLACE: where raw / aggregated output lives
RAW_FREQ_PATH <<- paste(WDIR,"data/surface_hit_frequency_summary_2026-04-13.csv", sep = '/', collapse='/')
RAW_COLS_PATH <<- paste(WDIR,"data/col_names_refined2.csv", sep = '/', collapse='/')
NMDS_PATH <<- paste(WDIR,"data/nmds/", sep = '/', collapse='/')
# plot types for the Exploration tab. Names are the labels under each button;
# values are the IDs used in the server code; icons live in www/icons/.
PLOT_TYPES <<- list(
  feat_map      = list(label = "Feature Map",      icon = "boxplot.svg"),
  feat_dist = list(label = "Feature Distribution", icon = "distribution.svg"),
  nmds      = list(label = "NMDS",      icon = "scatter.svg")
)
FACET_VARS <<- c("Substrate"="Substrate", "Desert"="Desert","State"="State") 
VAR_COLS <<- c("FGR","GR","IC","S","PG1","PHACE","FC","YUEL","LCC","AG1","CB",
               "BY","LCC.PC","EPTR","DCC","IC.PC","MUPO2","ECDA","ZIAC","PAIN2",
               "LATR2","YUBA","GUTIE","OPMA8","PC","D","PTERY2","ST","PRGL2","PLMU3",
               "DCC.PC","LCCBF.PC","SPORO","DCCBF.PC","CLAV","CHL","PELTU","COLLE2",
               "DCC.CC","EL","SPNE","LCC.CC","IC.CC","HEPPI","ATCA2","SPAI","PLAC","PELTU.CC",
               "SUAED","COLLE2.CC","CC","PSCR2.CC","DCC.BR","TIHI","CLAV.CC","BR","SAM","SCBR2",
               "CLAV.PC","COLLE2.PC","PELTU.PC","HEPPI.PC","EPHED","DCCBF.CC","PLAC.PC","BRAR71",
               "LCCBF.CC","PTERY2.PC","AF3","IC.BR","HEPPI.CC","SAM.PC","NACA","PSDE60.CC","BOBR",
               "BRAR71.CC","ALRI2.CC","JUPI","CAHAF2","FC.CC","SM.CC","ARBI3","SAM.CC","GRCL","CHL.CC",
               "AMDU2","ERCO23","YUSC2","SCHIS","YUBR","ARPU9","PLRI3","SAME","CORA","SADO4","HYSA",
               "MESP2","DAPU7","CYAC8","ERIOG","BOER4","ALOC2","ATPO","PSDE60","ENAR","CROSS4.CC",
               "TORTU","ALBI7","CROSS4","ATCO","SUMO","PTERY2.CC","KOSP","ERIN4","SCBA","ERBI2","DIDYM2",
               "SM","PSFR","PEPA13","PSDE60.PC","DIPLO5","TORTU.CC","FULGE2","FULGE2.CC","DIPLO5.CC",
               "TAM","CROSS4.PC","TORTU.PC","LYCIU","ACARO2.PC","BRAR71.PC","TAM.PC","TAM.CC","FULGE2.PC",
               "ACARO2.CC","SM.PC","ACARO2","DIPLO5.PC","CHAMA15","PLOV","OLTE","CYEC3","HYEM",
               "growthhabit_irrelevant","NonWoody","Woody","Graminoid","Forb","Succulent","Shrub","SubShrub",
               "growthhabitsub_irrelevant","Tree","duration_irrelevant.growthhabit_irrelevant",
               "Peren.NonWoody","Ann.NonWoody","Peren.Woody","Peren.Graminoid","Ann.Forb","Peren.Succulent",
               "Ann.Graminoid","Peren.Shrub","Peren.SubShrub","Peren.growthhabitsub_irrelevant","Peren.Forb",
               "Peren.Tree","Peren.ForbGraminoid","Ann.ForbGraminoid","C4","C3")
BIOC_VARS <- c('ACARO2','ACARO2.CC','ACARO2.PC','ALBI7','ALRI2.CC','BRAR71','BRAR71.CC','BRAR71.PC','CHL',
               'CHL.CC','CLAV','CLAV.CC','CLAV.PC','COLLE2','COLLE2.CC','COLLE2.PC','CROSS4','CROSS4.CC',
               'CROSS4.PC','DCC','DCC.CC','DCC.PC','DIDYM2','DIPLO5','DIPLO5.CC','DIPLO5.PC','FC','FC.CC',
               'IC','IC.CC','IC.PC','LCC','LCC.CC','LCC.PC','PELTU','PELTU.CC','PELTU.PC','PLAC','PLAC.PC',
               'PSCR2.CC','PSDE60','PSDE60.CC','PSDE60.PC','PTERY2','PTERY2.CC','PTERY2.PC','SAM','SAM.CC',
               'SAM.PC','SM','SM.CC','SM.PC','TAM','TAM.CC','TAM.PC','TORTU','TORTU.CC','TORTU.PC')

#palettes to draw from, feel free to change or add your own
crust_pal_coarse <<- c("Light Cyanobacteria Crust"="#7FE067",
                       "Dark Cyanobacteria Crust"='#54B06C',
                       "Cyanolichen Crust" ='#80D0B2',
                       "Chlorolichen Crust"='#F8A582',
                       "Moss Crust"="#D0B280",
                       "Biofilm"="#EECE4D")
crust_pal_fine <<- c("LCC"="#7FE067",
                     "DCC"='#54B06C',
                     "COLLE2" ='#80D0B2',
                     "CLAV"='#F8A582',
                     "TAM"="#EECE4D",
                     "SAM"="#D0B280")
quadpal <<- c(Protists_Biomass="#F88299",
              Bacteria_Biomass="#F8E082",
              Fungal_Biomass="#D0AC80",
              Undifferentiated_Biomass="#949494")
octpal <<- c("#F88299","#9F851E","#EECE4D","#F8E082","#FFF4C6", "#D0AC80","#9C7D54","#949494")
desert_pal <<- c(CHI="#A479A5", MO="#7CB1C0",SON="#EE953C")
substrate_pal <<- c(GR='#65D1FD',GYP="#F8C900")
state_pal <<- c(NM = "#A479A5", CA = "#EECE4D", NV = "#EE953C", AZ = "#F88299")
na_pal <<- c("#949494")
##############
# Import functions  

import_raw_freq <- function(csv_path){
  tdat <- read_csv(csv_path) %>% 
    filter(!is.na(PrimaryKey)) %>% 
    separate_wider_delim(PlotID, delim = "_", names = c("Desert", "Substrate", "SiteNr"), cols_remove = FALSE)
  
  icnames <- colnames(tdat)
  colnames(tdat) <- gsub("\\/","\\.",icnames)
  
  tdat
}

import_raw_cols <- function(csv_path){
  tdat <- read_csv(csv_path) %>% 
    filter(!is.na(all_categories))
  
  tdat
}

import_map_data <- function(){
  out <- readRDS('./data/map_background.rds')
  out
}

list_nmds_files <- function(dir = NMDS_PATH) {
  if (!dir.exists(dir)) return(character(0))
  files <- list.files(dir, pattern = "\\.rds$", ignore.case = TRUE)
  files[order(file.mtime(file.path(dir, files)), decreasing = TRUE)]
}

# Metric import functions  ##>>> REPLACE with contingent checks 
# Each returns list(pass = TRUE/FALSE, text = "...").
# pass = TRUE shows green, pass = FALSE shows red.

metric_freq_raw <- function(tdat){
  if (is.null(tdat)) {
    return(list(pass = FALSE, text = "Raw Frequency Data: no .csv file loaded"))
  }
  has_id <- ID_COL %in% names(tdat)
  
  complete_plotid <- (nrow(tdat %>% filter(is.na(!!sym(ID_COL))))==0)
  
  itmp <- tdat %>% filter(is.na(!!sym(ID_COL)))
  print(itmp)
  list(
    pass = has_id&&complete_plotid,
    text = if (has_id) {
      if (complete_plotid) {
        sprintf("Raw Freq Data: %d samples loaded", nrow(tdat))
      } else {
        sprintf("Raw Freq Data: %d samples loaded but %d samples had missing IDs. Primary Key: %s", 
                nrow(tdat),nrow(itmp),
                paste(itmp$PrimaryKey, sep=';', collapse=';'))
      }
    } else {
      if (complete_plotid){
        sprintf("Raw Freq Data: column %s not found", ID_COL)
      } else {
        sprintf("Raw Freq Data: column %s not found and %d samples had <1 roughness index (RI). Primary Key: ", 
                ID_COL,nrow(itmp),
                paste(itmp$PrimaryKey, sep=';', collapse=';'))
      }
      
    }
  )
}

metric_cols_raw <- function(tdat){
  if (is.null(tdat)) {
    return(list(pass = FALSE, text = "Column Mapping: no .csv file loaded"))
  }
  has_id <- "all_categories" %in% names(tdat)
  
  list(
    pass = has_id,
    text = if (has_id) {
        sprintf("Column Mapping: %d mappings loaded", nrow(tdat))
   
    } else {
          sprintf("Column Mapping: column %s not found", "all_categories")
    }
  )
}

metric_freq_cols <- function(tfreq, tcols){

  biocrust_var <- intersect(tcols$all_categories, VAR_COLS)
  fcols <- intersect(colnames(tfreq), VAR_COLS)
  
  ndiff1 <- length(setdiff(fcols, biocrust_var))
  ndiff2 <- length(setdiff(biocrust_var,fcols))
  
  usamp <- union(setdiff(fcols, biocrust_var),setdiff(biocrust_var,fcols))

  
  if (ndiff1>0 && ndiff2>0){
    list(text = paste0("Warning! ", ndiff1+ndiff2, " Columns DO NOT MATCH between freq and column files | ",
                       paste(as.character(usamp), collapse=';')),
         pass=F)
  } else if (ndiff1>0){
    list(text = paste0("Warning! ", ndiff1, " columns found in freq data, but NOT in column file | ",
                       paste(as.character(usamp), collapse=';')),
         pass=F)
  } else if (ndiff2>0){
    list(text = paste0("Warning! ", ndiff2, " columns found in column file but NOT freq data | ",
                       paste(as.character(usamp), collapse=';')),
         pass=F)
  } else {
    list(text = "All columns match (Freq Data <-> Column File)",
         pass = T)
  }
}

metric_freq_cols_nocrust <- function(tfreq, tcols){
  biocrust_var <- tcols %>% filter(biocrust=="x") %>% pull(all_categories)
  fcols <- colnames(tfreq)
  vcols <- VAR_COLS
  ndiff1 <- length(intersect(fcols, biocrust_var))
  ndiff2 <- length(setdiff(fcols, biocrust_var))
  ndiff3 <- length(setdiff(vcols, fcols))
  if (ndiff3<1){
    list(pass=T,text=sprintf("All Columns Found: %d Biocrust columns in freq data. %d non-crust columns",
                           ndiff1, ndiff2))
  } else {
    list(pass=F,text=sprintf("Columns Found: %d Biocrust columns in freq data, %d non-crust columns. %d columns expected that were not found. Columns: %s",
                             ndiff1, ndiff2, ndiff3, paste(setdiff(vcols, fcols), sep=';',collapse=';')))
  }
  
}

## Compute functions
compute_nmds <- function(itmp, params){
  print('computing nmds')
  data <- itmp$freqdata
  cols <- itmp$coldata
  
  selcols <- intersect(colnames(data), VAR_COLS)
  mat <- data %>% select(all_of(selcols)) %>% 
    mutate(across(everything(), ~replace_na(., 0))) %>% 
    as.data.frame()
  rownames(mat) <- as.character(data$PlotID)
  vecs <- mat
  mat <- mat %>% 
    filter(rowSums(across(everything()), na.rm = TRUE) > 0) %>% #filter out empty rows
    mutate(across(everything(), function(x){scale(x) + 5})) #scale vecs
  
  
  meta <- data %>% select(PlotID, all_of(FACET_VARS))

  X <- vegdist(mat, method='bray')
  out <- metaMDS(X,
                 k=3,
                 wascores = T,
                 weakties=T,
                 try=50,
                 trymax=100,
                 parallel=NCORES,
                 maxit=300)
  gdat <- data.frame(out$points)
  gdat$goodness <- goodness(out)
  gdat$PlotID <- rownames(gdat)
  gdat <- left_join(gdat, meta , by=ID_COL)
  
  gcols <- unname(FACET_VARS) 
  centroids <- list(data.frame(),data.frame(),data.frame())
  names(centroids) <- gcols
  for (ivar in gcols){
    icentroids <- gdat %>% 
      group_by(!!sym(ivar)) %>% 
      summarize(across(all_of(c("MDS1","MDS2","MDS3")), mean))
    centroids[[ivar]] <- icentroids
  }
  
  #fit env vars
  tmpdat <- mat %>% 
    rownames_to_column("PlotID") %>% 
    pivot_longer(!PlotID, names_to = 'all_categories', values_to = 'value') %>% 
    left_join(., cols, by="all_categories") %>% 
    group_by(PlotID,biocrust_category_coarse) %>% 
    summarize(value=sum(value)) %>% 
    pivot_wider(., names_from = biocrust_category_coarse, values_from = value)
  
  svec <- envfit(out, tmpdat) 
  selvecs <- names(svec$vectors$r) #[svec$vectors$r>.35] #custom thresh, may change
  
  sdat <-  as.data.frame(scores(svec, display = "vectors")) %>% 
    rownames_to_column('biocrust_category_coarse') %>% 
    filter(biocrust_category_coarse %in% selvecs)%>% 
    rename("MDS1"="NMDS1","MDS2"="NMDS2")
  
  tmpdat <- mat %>% 
    rownames_to_column("PlotID") %>% 
    pivot_longer(!PlotID, names_to = 'all_categories', values_to = 'value') %>% 
    group_by(PlotID,all_categories) %>% 
    summarize(value=sum(value)) %>% 
    pivot_wider(., names_from = all_categories, values_from = value)
  svec <- envfit(out, tmpdat) 
  vdat <- as.data.frame(scores(svec, display = "vectors")) %>% #plot features not samples
    rownames_to_column('all_categories') %>% 
    left_join(., cols, by="all_categories")%>% 
    rename("MDS1"="NMDS1","MDS2"="NMDS2")
  
  list('gdat'=gdat, 'centroids'=centroids, 'sdat'=sdat, 'vdat'=vdat)
}

## Plot functions  ##>>> REPLACE 
# Must return a ggplot or patchwork object
make_exploration_plot <- function(plot_type, params, data=NULL) {

  print(plot_type)
  plots <- switch(
    plot_type,
    feat_map =  plot_feat_map(data, params),
    feat_dist = plot_feat_dist(data, params),
    nmds =  plot_nmds(data, params),
    stop("Unknown plot type: ", plot_type)
  )
  
}

plot_feat_map <- function(idat, params){
  ibg <- params$map_bg
  color_by <- params$map_color_by
  latrange <- params$map_latrange
  longrange <- params$map_longrange
  
  tmp <- idat$freqdata %>% arrange(!!sym(color_by))
  
  xmin <- latrange[1]
  xmax <- latrange[2]
  ymin <- longrange[1]
  ymax <- longrange[2]
  
  area_mult <- sqrt(sqrt(abs((xmax-xmin)*(ymax-ymin))/84)) #largest area is 84
  

  
  scale_fill_custom <- function(){
    if (color_by %in% VAR_COLS){
      out <- scale_fill_gradientn(colors = c("grey10","darkred","orange","yellow"),
                                  values = c(0,0.05, 0.7, 1))
    } else if (color_by %in% FACET_VARS){
      fpal <- switch(color_by,
                     "Substrate" = substrate_pal,
                     "Desert" = desert_pal,
                     "State" = state_pal)
      out <- scale_fill_manual(values=fpal)
    } else {
      out <- scale_fill_viridis_c()
    }
    out
  }  
  
  tmp <- idat$freqdata
  
  if (ibg=="Elevation"){
    ebg <- png::readPNG("figs/Elev_map_bg.png")
    
    igg <- ggplot(tmp, mapping= aes(x = longitude,y=latitude))+
      coord_cartesian(xlim = c(-117,-103),
                      ylim = c(32,38),expand = F)+
      annotation_raster(ebg, xmin = -117.75, xmax = -102.25,
                        ymin = 31.75, ymax = 38.15)

  } else if (ibg=="Aridity Index"){
    ebg <- png::readPNG("figs/AI_map_bg.png")
    
    igg <- ggplot(tmp, mapping= aes(x = longitude,y=latitude))+
      coord_cartesian(xlim = c(-117,-103),
                      ylim = c(32,38),expand = F)+
      annotation_raster(ebg, xmin = -117.75, xmax = -102.25,
                        ymin = 31.75, ymax = 38.25)
  }
  
  igg <-  igg +
    geom_point(data=tmp, aes(x=longitude, y=latitude, shape=Substrate,fill=!!sym(color_by) ),size=5*area_mult,alpha=0.8)+
    scale_shape_manual(values = c(21,22))+
    scale_fill_custom()+
    coord_cartesian(ylim = c(ymin, ymax),
             xlim = c(xmin, xmax), expand=F)+
    theme_minimal()+labs(x="",y="")+
    guides(
      fill = guide_legend(override.aes = list(shape = 21, colour = "black")),
      shape = guide_legend(override.aes = list(fill = "white", colour = "black"))
    )+
    theme(panel.grid.major = element_line(linetype = 2, 
                                          linewidth = 0.5,
                                          colour = 'lightblue'),
          panel.grid.minor = element_blank(),
          panel.background = element_rect(fill = "lightblue"))
  
  igg
}
plot_feat_dist <- function(idat, params){
  #import data
  tdat <- idat$freqdata
  coldat <- idat$coldata
  
  #sanitize chosen metrics and facets
  feats <- params$feat_sel
  facets <- list(fx = params$facet_x, fy =params$facet_y)  
  feat_fill <- params$feat_fill
  x_group <- params$feat_x_group
  feat_orient <- params$feat_orient
  feat_points <- params$feat_points
  
  if (facets$fx==" "){
    facets$fx <- NA
  }
  if (facets$fy==" "){
    facets$fy <- NA
  }
  
  #prep for graphing
  print(c(x_group,feats, facets, feat_fill))
  tvars <- intersect(setdiff(unlist(c(x_group,feats, facets, feat_fill)),c(" ","","Metric")),
                     colnames(tdat))
  gdat <- tdat %>% select(all_of(tvars)) %>% 
    pivot_longer(all_of(feats), names_to = "Metric", values_to = "Values")
  
  fpal <- switch(feat_fill,
                 "Substrate" = substrate_pal,
                 "Desert" = desert_pal,
                 "State" = state_pal)
  
  #build base graph
  if (x_group == "PlotID"){ #sample-level bar plot
    igg <- ggplot(gdat, mapping = aes(x=PlotID, y=Values, fill=!!sym(feat_fill)))+
      geom_bar(stat='identity')+
      scale_y_continuous(expand=expansion(mult = c(0,0.025)))+ 
      scale_fill_manual(values = fpal, na.value = na_pal)
    igg <- add_plot_theme(igg) +
      theme(axis.text.x = element_blank(),
            axis.ticks.x = element_blank())
  } else { #grouped boxplot
    igg <- ggplot(gdat, mapping=aes(x=!!sym(x_group), y=Values, fill=!!sym(feat_fill)))+
      geom_boxplot(outliers = F)+
      scale_y_continuous(expand=expansion(mult = c(0,0.025)))+
      scale_fill_manual(values = fpal, na.value = na_pal)
    igg <- add_plot_theme(igg)
  }
  
  #optional facet
  if (length(facets[!is.na(facets)])>0){
    igg <- igg + facet_grid2(cols = if(is.na(facets$fx)){NULL}else{vars(!!sym(facets$fx))},
                             rows =  if(is.na(facets$fy)){NULL}else{vars(!!sym(facets$fy))}, 
                             scales = "free", independent=T)
  }
  
  #graph options
  if (length(feats)==1){ #single feature
    igg <- igg + ylab(feats)
  } else { igg <- igg + ylab("")}
  

  if (feat_orient=="Horizontal"){ #flip coords
    igg <- igg + coord_flip()
    if (x_group == "PlotID"){
      igg <- add_plot_theme(igg) +
        theme(axis.text.y = element_blank(),
              axis.ticks.y = element_blank())
    }
  }
  
  if (feat_points=="Yes"){
    igg <- igg + geom_jitter(alpha=0.5, shape=21,
                             position = position_jitterdodge(jitter.width = 0.2, dodge.width = 0.75,
                                                             jitter.height = 0))
  }

  igg
}
plot_nmds <- function(idat, params){
  #param inputs
  color_by <- params$nmds_color_by
  x_axis <- params$nmds_x_axis
  y_axis <- params$nmds_y_axis
  selcols <- params$nmds_selcols
  nmds_feat <- params$nmds_feat
  itmp <- params$nmds

  
  ipal <- switch(color_by,
                 "Substrate" = substrate_pal,
                 "Desert" = desert_pal,
                 "State" = state_pal)
  
  ##main plots
  if (nmds_feat=="Samples"){
    
    #unpack data
    gdat <- itmp[["gdat"]]
    centroids <- itmp[["centroids"]][[color_by]]
    
    
    igg <- ggplot(gdat)+
      geom_point(mapping=aes(x=.data[[x_axis]],y=.data[[y_axis]], fill=.data[[color_by]]), 
                 shape=21, stroke=0.2, size=6,alpha=0.9)+
      stat_ellipse(aes(x=.data[[x_axis]],y=.data[[y_axis]], group=.data[[color_by]], color=.data[[color_by]]),
                   linewidth=2.5, segments = 200)+
      with_shadow(geom_point(data=centroids, aes(x=.data[[x_axis]],y=.data[[y_axis]], color=.data[[color_by]]), 
                             size=12, alpha=1, shape=4, stroke=2.5), 
                  sigma=2.5, x_offset = 2, y_offset = 3, colour='grey20',
                  stack = F) +
      geom_point(data=centroids, aes(x=.data[[x_axis]],y=.data[[y_axis]], color=.data[[color_by]]), 
                 size=16, alpha=1, shape=4, stroke=3)+
      scale_color_manual(values=ipal)+
      scale_fill_manual(values=ipal)+
      theme_bw()+
      theme(text = element_text(size=14),
            title = element_text(size=18),
            strip.text = element_text(size=16))+
      labs(fill=color_by, color=color_by)+
      ggtitle("Field Data NMDS (Sample Embedding)")
  } else if (nmds_feat == "Features"){
    
    #unpack data
    vdat <- itmp[["vdat"]]
    sdat <- itmp[["sdat"]]
    #sdat <- sdat %>% mutate(mult = 0.5/sqrt(MDS1**2 + MDS2**2)) #scale to unit length across only first two axes
    igg <- ggplot(vdat)+ 
      geom_point(aes(x=.data[[x_axis]],y=.data[[y_axis]], fill=biocrust_category_coarse), shape=21, size=5,alpha=0.7)+
      geom_segment(data=sdat, mapping = aes(x=0,y=0, 
                                            xend=.data[[x_axis]]*1.3, yend=.data[[y_axis]]*1.3, 
                                            color=biocrust_category_coarse), 
                   arrow = arrow(), linewidth=1.5, alpha=0.8)+
      geom_text_repel(mapping = aes(x=.data[[x_axis]],y=.data[[y_axis]],
                                    label=all_categories, color=biocrust_category_coarse), 
                      size=5)+
      scale_fill_manual(values = c("#F8A582","#8FC0C7","#54B06C","#CBCBCB","#DE9CDA","#9ED080","#DAC46C"), name="Biocrust")+
      scale_color_manual(values = c("#F8A582","#8FC0C7","#54B06C","#CBCBCB","#DE9CDA","#9ED080","#DAC46C"), name="Biocrust")+
      theme_bw()+
      ggtitle("Field Data NMDS (Feature Embedding)")
    
    
  }

  
  igg <- add_plot_theme(igg)
  igg
  
}


##facet functions
facet_choices <- function(df, vars) {
  
  if (is.null(df)) return(list())
  if (length(unname(unlist(vars))) == 0) return(list())
  
  res <- list("x"="","y"="")
  
  print("facet_choices")
  
  if (!is.null(names(vars$x))){
    cleanvals <- names(vars$x)
    finalvals <- unique(df[[cleanvals]])
    res[["x"]] <- setNames(list(finalvals),names(vars$x))
  } 
  if (!is.null(names(vars$y))){
    cleanvals <- names(vars$y)
    finalvals <- unique(df[[cleanvals]])
    res[["y"]] <- setNames(list(finalvals),names(vars$y))
  } 


  res
}

##########
## UI helpers

# Builds the HTML label for one icon button: custom icon image + caption
plot_button_label <- function(icon_file, label) {
  as.character(tags$span(
    class = "plot-btn",
    tags$img(src = file.path("icons", icon_file), alt = "", height = "32"),
    tags$span(class = "plot-btn-label", label)
  ))
}

# One line of large colored text describing metrics
metric_line <- function(m) {
  div(
    class = paste("metric-line", if (isTRUE(m$pass)) "metric-pass" else "metric-fail"),
    icon(if (isTRUE(m$pass)) "circle-check" else "circle-xmark"),
    span(m$text)
  )
}

metric_title <- function(m) {
  div(
    class = "metric-title",
    span(m)
  )
}

# Refresh button pinned to the bottom of each sidebar
refresh_button <- function(id) {
  div(class = "sidebar-refresh",
      actionButton(id, "Refresh", icon = icon("rotate"),
                   class = "btn-primary w-100"))
}

# Scrollable DT table
scroll_table <- function(df) {
  DT::datatable(
    df,
    rownames = FALSE,
    filter = "top",
    options = list(scrollY = "320px", scrollX = TRUE, paging = FALSE,
                   dom = "ift")
  )
}

#technically its oddeven since %2==0 == FALSE in computer speak
evenodd <- function(istr){as.integer(substr(istr,start=nchar(istr),stop=nchar(istr))) %% 2}

add_plot_theme <- function(igg){
  igg +
    theme_bw()+
    theme(text = element_text(size=16),
          title = element_text(size=18),
          strip.text = element_text(size=16))
}


#some CSS options for the UI
app_css <- "
  .metric-line { font-size: 1.25rem; font-weight: 600; margin: 0 0 1rem;
                 display: flex; gap: .6rem; align-items: center; }
  .metric-pass { color: var(--bs-success); }
  .metric-fail { color: var(--bs-danger); }
  .metric-empty { font-size: 1.1rem; color: var(--bs-secondary-color); }
  .metric-title { font-size: 2rem; color: #ffffff; }

  .plot-btn { display: flex; flex-direction: column; align-items: center; gap: .25rem; }
  .plot-btn-label { font-size: .75rem; }
  #plot_type .btn { padding: .5rem .25rem; }

  /* sidebar content stacks top-down, refresh button sits at the bottom */
  .bslib-sidebar-layout > .sidebar > .sidebar-content { display: flex;
                 flex-direction: column; min-height: 100%; }
  .sidebar-refresh { margin-top: auto; padding-top: 1rem;
                 border-top: 1px solid var(--bs-border-color); }
"

######################
## UI 

ui <- page_navbar(
  title  = "Field Data Ingestion Pipeline",
  theme  = bs_theme(version = 5, preset = "vapor"),   
  #navbar_options = navbar_options(
  #  bg    = "#1a0933",   # header background
  #  theme = "dark"       # light text
  #),
  header = tags$head(tags$style(HTML(app_css))),
  
  ####Tab 1: Digestion 
  nav_panel(
    "Digestion",
    layout_sidebar(
      sidebar = sidebar(
        width = 320,
        actionButton("change_wd", "Change working directory"),
        fileInput("raw_freq_file", "Frequency Data (.csv)", accept = ".csv",
                  placeholder = "Choose Freq File"),
        fileInput("raw_col_file", "Column Mapping Data (.csv)", accept = ".csv",
                  placeholder = "Choose Column File"),
        
        textAreaInput("blacklist_paste", "Exclude sample IDs", rows = 4,
                      placeholder = "Copy IDs separated by semicolons"),
        div(class = "d-flex gap-2",
            actionButton("blacklist_add", "Add to exclusions", icon = icon("ban"),
                         class = "btn-outline-danger flex-fill"),
            actionButton("blacklist_clear", "Clear", class = "btn-outline-secondary")),
        uiOutput("blacklist_summary"),
        
        
        
        refresh_button("refresh_digest")
      ),
      card(
        card_header("Import status"),
        uiOutput("digest_metrics")
      )
    )
  ),
  
  ## Tab 2: Exploration
  nav_panel(
    "Exploration",
    layout_sidebar(
      sidebar = sidebar(
        width = 320,
        radioGroupButtons(
          inputId   = "plot_type",
          label     = "Plot type",
          choices   = setNames(
            names(PLOT_TYPES),
            vapply(PLOT_TYPES, function(p) plot_button_label(p$icon, p$label), "")
          ),
          selected  = names(PLOT_TYPES)[1],
          justified = TRUE,
          status    = "outline-primary"
        ),
        
        # Parameters shown depend on the selected plot type.
        # Hidden inputs keep their values when the user switches back.
        conditionalPanel(
          "input.plot_type == 'feat_dist'",
          selectInput("feat_sel", "Select features to include", choices = c(VAR_COLS), selected="PG1", multiple = T),
          selectInput("feat_fill", "Fill boxplots by", choices = c(FACET_VARS), selected=""),
          selectInput("facet_x", "Facet columns by", choices = c("None" = " ", "Metric"='Metric', FACET_VARS), selected=" "),
          selectInput("facet_y", "Facet rows by",    choices = c("None" = " ", "Metric"='Metric', FACET_VARS), selected=" "),
          selectInput("feat_x_group", "X Axis",    choices = c("Sample" = "PlotID", "Desert","Substrate","State"), selected="PlotID"),
          radioButtons("feat_orient", "Orientation of plot",    
                       choices = c("Horizontal", "Vertical"), selected="Vertical"),
          conditionalPanel("input.feat_x_group != 'PlotID'",
                           radioButtons("feat_points", "Overlay Points?",    
                                        choices = c("Yes", "No"), selected="No"))
        ),
        conditionalPanel(
          "input.plot_type == 'nmds'",
          radioButtons("nmds_compute", "NMDS Source",    
                       choices = c("Load", "Compute"), selected="Compute"),
          conditionalPanel("input.nmds_compute == 'Load'",
                           fileInput("nmds_load", "Choose NMDS .rds File", accept = ".rds")),
          conditionalPanel("input.nmds_compute == 'Compute'", 
                           actionButton("nmds_save", "Save NMDS",
                                        icon = icon("floppy-disk"),
                                        class = "btn-outline-primary w-100 mb-2")),
          radioButtons("nmds_feat", "NMDS Embedding",    
                       choices = c("Samples", "Features"), selected="Samples"),
          conditionalPanel("input.nmds_feat == 'Samples'",
                           selectInput("nmds_color_by", "Color by", choices = c(FACET_VARS), selected="Desert")),
          
          selectInput("nmds_x_axis", "X Axis", choices = c("MDS1","MDS2","MDS3"), selected="MDS1"),
          selectInput("nmds_y_axis", "Y Axis", choices = c("MDS1","MDS2","MDS3"), selected="MDS2"),
          pickerInput("nmds_selcols", "Select features to include", 
                      choices = c(VAR_COLS), selected="FC", multiple = T,
                      options= pickerOptions(size = 5, actionsBox = T, liveSearch = T)),
          actionButton("nmds_sel_biocrust","Select All Biocrust Features")
          
        ),
        
        conditionalPanel(
          "input.plot_type == 'feat_map'",
          radioButtons("map_bg", "Background Layer",
                       choices = c("Elevation","Aridity Index"),
                       selected = "Elevation"),
          selectInput("map_color_by", "Color sites by",
                      choices = c(FACET_VARS, VAR_COLS),
                      selected="Desert"),
          noUiSliderInput("map_latrange", "Crop Latitude",
                      min = -117, max=-103, value=c(-117,-103)),
          noUiSliderInput("map_longrange", "Crop Longitude",
                          min = 32, max=38, value=c(32,38)),
        ),
        
        refresh_button("refresh_explore")
      ),
      card(
        full_screen = TRUE,
        min_height = 500, 
        card_header("Plot"),
        
        as_fill_carrier(conditionalPanel(
          "input.plot_type == 'feat_map' | input.plot_type == 'feat_dist' | input.plot_type == 'nmds' ",
          plotOutput("explore_plot", height = "100%")
        )),
        as_fill_carrier(conditionalPanel(
          "input.plot_type == 'rough_table' | input.plot_type == 'stab_table'",
          gt_output("explore_tbl")
        ))
      )
    )
  ),
  
  ## Tab 3: Quality Control 
  nav_panel(
    "Quality Control",
    layout_sidebar(
      sidebar = sidebar(
        width = 320,
        pickerInput(
          "qc_ids", paste0("Samples (", ID_COL, ")"),
          choices  = NULL,
          multiple = TRUE,
          options  = pickerOptions(actionsBox = TRUE, liveSearch = TRUE,
                                   selectedTextFormat = "count > 3",
                                   noneSelectedText = "Load data in Digestion tab first")
        ),
        refresh_button("refresh_qc")
      ),
      layout_columns(
        col_widths = c(12, 12),
        card(card_header("Column Mapping"),   DTOutput("qc_table_cols")),
        card(card_header("Frequency Data"), DTOutput("qc_table_freq"))
      )
    )
  )
)

##############
## Server 

server <- function(input, output, session) {
  
  #select wd
  roots <- c(Home = fs::path_home(), getwd())
  print(roots)
  shinyDirChoose(input, "wd_dir", roots = roots, session = session)
  wd <- reactiveVal(getwd())
  message("HOME: ", Sys.getenv("HOME"))
  message("home exists: ", dir.exists(path.expand("~")))
  message("root contents: ", paste(head(list.files("/"), 30), collapse = ", "))
  message("home contents: ", paste(head(list.files(path.expand("~")), 30), collapse = ", "))
  message("wd contents: ", paste(head(list.files(path.expand(getwd())), 30), collapse = ", "))
  
  show_wd_modal <- function() {
    showModal(modalDialog(
      title = "Select a working directory",
      shinyDirButton("wd_dir", "Browse...", "Choose a folder"),
      footer = actionButton("wd_confirm", "Confirm"),
      easyClose = FALSE
    ))
  }
  show_wd_modal()
  observeEvent(input$change_wd, show_wd_modal())
  observeEvent(input$wd_confirm, {
    path <- parseDirPath(roots, input$wd_dir)
    print("wd change path")
    print(path)
    req(length(path) > 0)
    setwd(path)
    wd(path)
    removeModal()
  })
    
  
  
  select <- dplyr::select
  ## Tab 1: Digestion 
  #nmds reactive val
  nmds_result <- reactiveVal(NULL)

  #blacklist
  blacklist <- reactiveVal(character(0))
  observeEvent(input$blacklist_add, { #add to blacklist
    ids <- strsplit(input$blacklist_paste,";")[[1]]
    if (length(ids) == 0) {
      showNotification("Paste at least one sample ID to exclude.", type = "warning")
      return()
    }
    new_ids <- setdiff(ids, blacklist())
    blacklist(union(blacklist(), ids))
    updateTextAreaInput(session, "blacklist_paste", value = "")
    showNotification(sprintf("Excluded %d new IDs (%d were already excluded).",
                             length(new_ids), length(ids) - length(new_ids)))
  })
  observeEvent(input$blacklist_clear, { #clear blacklist
    blacklist(character(0))
    showNotification("Exclusion list cleared.")
  })
  output$blacklist_summary <- renderUI({ #output blacklist
    ids <- blacklist()
    if (length(ids) == 0) {
      return(tags$small(class = "text-muted", "No samples excluded."))
    }
    tags$details(
      tags$summary(sprintf("%d samples excluded", length(ids))),
      div(style = "max-height: 150px; overflow-y: auto; font-size: .85rem;",
          lapply(ids, function(x) div(x)))
    )
  })
  
  
  # All importing happens here, only when Refresh is clicked
  digested <- eventReactive(input$refresh_digest, {
    withProgress(message = "Import Datasets", value = 0, {
      freqdata <- NULL
      coldata <- NULL
      mapdata <- NULL
      
      #mapdata <- tryCatch(import_map_data(), error= "Map supplemental data not found")
      
      if (!is.null(input$raw_freq_file)) {
        incProgress(0.25, detail = "Raw Data (Frequency) Import")
        freqdata <- tryCatch(
          import_raw_freq(input$raw_freq_file$datapath),
          error = function(e) {
            showNotification(paste("Raw Data (Frequency) import failed:", conditionMessage(e)),
                             type = "error", duration = NULL)
            NULL
          }
        )
      } else if (nchar(RAW_FREQ_PATH)>1) {
        incProgress(0.25, detail = "Raw Data (Frequency) Import -- USING DEFAULT FILE")
        freqdata <- tryCatch(
          import_raw_freq(RAW_FREQ_PATH),
          error = function(e) {
            showNotification(paste("Raw Data (Frequency) import failed:", conditionMessage(e)),
                             type = "error", duration = NULL)
            NULL
          }
        )
      }
      
      if (!is.null(input$rough_agg_file)) {
        incProgress(0.25, detail = "Raw Data (Column Map) Import")
        coldata <- tryCatch(
          import_raw_cols(input$rough_agg_file$datapath),
          error = function(e) {
            showNotification(paste("Raw Data (Column Map) import failed:", conditionMessage(e)),
                             type = "error", duration = NULL)
            NULL
          }
        )
      } else if (nchar(RAW_COLS_PATH)>1) {
        incProgress(0.25, detail = "Raw Data Import (Column Map) -- USING DEFAULT FILE")
        coldata <- tryCatch(
          import_raw_cols(RAW_COLS_PATH),
          error = function(e) {
            showNotification(paste("Raw Data (Column Map) import failed:", conditionMessage(e)),
                             type = "error", duration = NULL)
            NULL
          }
        )
      }
      

      incProgress(0.5, detail = "Imports Complete")
      list(freqdata = freqdata, coldata = coldata, mapdata=mapdata)
    })
  })
  
  output$digest_metrics <- renderUI({
    if (input$refresh_digest == 0) {
      return(div(class = "metric-empty",
                 "Choose the raw and aggregated data files, then click Refresh."))
    }
    d <- digested()
    
    tagList(
      metric_title("Frequency Data Import Status"),
      metric_line(metric_freq_raw(d$freqdata) ),br(),br(),
      
      metric_title("Column Mapping Import Status"),
      metric_line(metric_cols_raw(d$coldata) ),br(),br(),
      
      metric_title("Cross-validated Import Status"),
      metric_line(metric_freq_cols(d$freqdata,d$coldata) ),
      metric_line(metric_freq_cols_nocrust(d$freqdata,d$coldata) )
    )
  })
  
  
  
  # Fill the QC ID picker whenever new data is digested
  observeEvent(digested(), {
    freqdata <- digested()$freqdata
    ids <- if (!is.null(freqdata) && ID_COL %in% names(freqdata)) {
      sort(unique(as.character(freqdata[[ID_COL]])))
    } else {
      character(0)
    }
    updatePickerInput(session, "qc_ids", choices = ids, selected = character(0))
  })
  
  #apply blacklist producing clean_data
  clean_data <- reactive({
    req(!is.null(digested()$freqdata))
    tmp <- digested()
    iids <- blacklist()
    print('clean_data')
    
    tmp$freqdata <- tmp$freqdata %>% filter(!(!!sym(ID_COL) %in% iids), !is.na(!!sym(ID_COL)))
    
    return(tmp)
  })
  
  ## Tab 2: Exploration 
    #update facet choices
  observe({ 
    req(input$refresh_digest > 0)
    req(!is.null(clean_data()$freqdata))
    req(length(input$facet_x)>0 || length(input$facet_y)>0)
    
    df   <- clean_data()$freqdata        
    x_vars <- unique(input$facet_x)
    x_vars <- x_vars[nzchar(x_vars)]
    y_vars <- unique(input$facet_y)
    y_vars <- y_vars[nzchar(y_vars)]
    xl <- list()
    yl <- list()
    xl[[input$facet_x]] <- x_vars
    yl[[input$facet_y]] <- y_vars
    f_vars <- list('x'=xl, 'y'=yl)
    print("observe vars")
    
    if (length(unname(unlist(f_vars)))>0){ #if facet_ populated
      choices <- facet_choices(df, f_vars)
      if (length(choices$x)>0){ #update_x
        updatePickerInput(session, "facet_values_x", choices = choices$x[[1]],
                          selected = unlist(choices$x, use.names = FALSE))
      }
      if (length(choices$y)>0){ #update_y
        updatePickerInput(session, "facet_values_y", choices = choices$y[[1]],
                          selected = unlist(choices$x, use.names = FALSE))
      }
    }
    
    
  })
  refresh_nmds_files <- function() {
    updateSelectInput(session, "nmds_load", choices = list_nmds_files())
  }
  observeEvent(input$nmds_sel_biocrust,{
    updateSelectInput(session, "nmds_selcols", selected = BIOC_VARS)
  })

  
  observeEvent(input$nmds_compute, {
    if (input$nmds_compute == "Load") {
      updateSelectInput(session, "nmds_load", choices = list_nmds_files())
    } 
  })
  
  observeEvent(input$nmds_save, {
    if (is.null(nmds_result())) {
      showNotification("Click Refresh to compute an NMDS before saving.", type = "warning")
      return()
    }
    showModal(modalDialog(
      title = "Save NMDS",
      textInput("nmds_save_name", "File name",
                value = format(Sys.time(), "nmds_%Y-%m-%d_%H%M")),
      footer = tagList(modalButton("Cancel"),
                       actionButton("nmds_save_confirm", "Save", class = "btn-primary"))
    ))
  })
  
  observeEvent(input$nmds_save_confirm, {
    name <- gsub("[^A-Za-z0-9._-]", "_", trimws(input$nmds_save_name))
    if (!nzchar(name)) {
      showNotification("Enter a file name.", type = "warning")
      return()
    }
    if (!grepl("\\.rds$", name, ignore.case = TRUE)) name <- paste0(name, ".rds")
    path <- file.path(NMDS_PATH, name)
    if (file.exists(path)) {
      showNotification(paste(name, "already exists. Choose another name."), type = "error")
      return()
    }
    saved <- tryCatch({
      dir.create(NMDS_PATH, recursive = TRUE, showWarnings = FALSE)
      saveRDS(nmds_result(), path)
      TRUE
    }, error = function(e) {
      showNotification(paste("Save failed:", conditionMessage(e)), type = "error", duration = NULL)
      FALSE
    })
    if (saved) {
      removeModal()
      showNotification(paste("Saved", name))
      refresh_nmds_files()
    }
  })
  
  #PLOTS
  explore_plot <- eventReactive(input$refresh_explore, {
    validate(need(input$refresh_explore > 0,
                  "Choose a plot type and settings, then click Refresh."))
    plot_type <- input$plot_type
    
    #set params
    params <- list(
      feat_sel = input$feat_sel,
      feat_fill  = input$feat_fill,
      feat_x_group = input$feat_x_group,
      feat_orient    = input$feat_orient,
      feat_points    = input$feat_points,
      facet_x     = input$facet_x,
      facet_y     = input$facet_y,
      nmds_compute = input$nmds_compute,
      nmds_color_by = input$nmds_color_by,
      nmds_x_axis = input$nmds_x_axis,
      nmds_y_axis = input$nmds_y_axis,
      nmds_selcols = input$nmds_selcols,
      nmds_feat = input$nmds_feat,
      nmds = NULL,
      map_bg = input$map_bg,
      map_color_by = input$map_color_by,
      map_latrange = input$map_latrange,
      map_longrange = input$map_longrange
    )
    
    #choose dataset
    idf <- clean_data()
    
    #nmds handler
    if ((input$plot_type=='nmds')&&(input$nmds_compute == "Load")) {
      print("LOADING NMDS")
      
      params$nmds <- readRDS(file.path(NMDS_PATH, input$nmds_load$name))
      nmds_result(params$nmds) 
    } else if ((input$plot_type=='nmds')&&(input$nmds_compute == "Compute")){
      
      print("COMPUTING NMDS")
      tvars <- c("PlotID",unname(FACET_VARS),unname(params$nmds_selcols))
      print(class(tvars))
      print(tvars)
      itmp <- list('freqdata'= idf$freqdata %>% select(all_of(tvars)),
                   'coldata' = idf$coldata)
      params$nmds <- compute_nmds(itmp)
      nmds_result(params$nmds) 
    }
    
    #generate plot
    itmp <- make_exploration_plot(plot_type, params, data=idf)
    itmp
  }, ignoreNULL = FALSE)
  explore_tbl <- eventReactive(input$refresh_explore,{
    print("explore_tbl")
    validate(need(input$refresh_explore > 0,
                  "Choose a plot type and settings, then click Refresh."))
    req(input$plot_type %in% c("rough_table","stab_table"))
    explore_plot()
  })
  
  output$explore_plot <- renderPlot(explore_plot(), res = 96)
  output$explore_tbl <- render_gt(explore_tbl())
  

  
  ## Tab 3: Quality Control
  
  qc <- eventReactive(input$refresh_qc, {
    #validate(need(input$refresh_qc > 0, "Select samples, then click Refresh."))
    #validate(need(input$refresh_digest > 0, "Load data in Digestion tab first."))
    #validate(need(length(input$qc_ids) > 0, "Select at least one sample."))
    
    list(ids = input$qc_ids, data = digested())
  }, ignoreNULL = FALSE)
  
  output$qc_table_cols <- renderDT({
    'print("load col map")
    
    validate(need(!is.null(q$data$coldata), "No column data loaded."))
    scroll_table(q$data$coldata)'
    validate(need(length(input$qc_ids) > 0, "Select at least one sample."))
    
    scroll_table(qc()$data$coldata)
  })
  
  output$qc_table_freq <- renderDT({
    print("load freq dat")
    
    validate(need(!is.null(qc()$data$freqdata), "No Frequency data loaded."))
    validate(need(ID_COL %in% names(qc()$data$freqdata),
                  paste("The CSV data has no ", ID_COL, " column.")))
    print(qc()$ids)
    print(head(qc()$data$freqdata))
    print(qc()$data$freqdata %>% filter(!!sym(ID_COL) %in% qc()$ids))
    scroll_table(qc()$data$freqdata)
  })
}

#run the app
shinyApp(ui, server)
