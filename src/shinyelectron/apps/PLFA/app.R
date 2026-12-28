library(tidyverse)
library(ggfx)
library(ggh4x)
library(ggnewscale)
library(shiny)
library(bslib)
library(shinyWidgets)   
library(shinyFiles)    
library(readxl)
library(DT)
library(vegan)
library(patchwork)

#####################
##### Config
#####################

ID_COL <- "Sample.ID.2"
VOLUMES <- "./data/PLFANew/" #csv directory location
AGGREGATED_PATH <- "./data/cleaned_crust_data.csv" #this is where data should be if it's up to date
DEFAULT_META_PATH = "./data/20261025_MetaData_PLFA.xlsx"
NMDS_PATH = "./data/nmds/"



### Color palettes
crust_pal_coarse <<- c("Light Cyanobacteria Crust"="#7FE067",
                       "Dark Cyanobacteria Crust"='#54B06C',
                       "Cyanolichen Crust" ='#80D0B2',
                       "Chlorolichen Crust"='#F8A582',
                       "Moss Crust"="#D0B280")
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
desert_pal <<- c(Chihuahua="#A479A5", Mojave="#7CB1C0",Sonora="#EE953C")
substrate_pal <<- c(Granitic='#65D1FD',Gypsum="#F8C900")


# Plot types for the Exploration tab. Names are the labels under each button;
# values are the IDs used in the server code; icons live in www/icons/.

PLOT_TYPES <- list(
  biomass_bar = list(label = "Biomass",   icon = "biomass.png"),
  nmds        = list(label = "NMDS",      icon = "nmds.png"),
  diversity   = list(label = "Diversity", icon = "diversity.png"),
  violin      = list(label = "Violin",    icon = "violin.png")
)

#global plotting vars
FACET_VARS <- c("Crust Coarse"="Biocrust_Type_Coarse",
                "Crust Fine"="Biocrust_Type_Fine",
                "Substrate"="Substrate", "Desert"="Desert")  
NMDS_AXES  <- paste0("MDS", 1:3)                
COLOR_VARS <- c("Crust", "Substrate", "Desert")

######################
##### Import functions 
######################

import_metadata <- function(xlsx_path) {
  tmet <- read_xlsx(xlsx_path) %>% 
    rename("Sample.ID.2"="WARD_Sample_ID2")  %>% 
    mutate(Sample.ID.2 = gsub('_','-',Sample.ID.2))%>% 
    mutate(Sample.ID.2 = case_when(is.na(Sample.ID.2)~as.character(Crust_Nr), .default = Sample.ID.2)) %>% 
    filter(!is.na(Sample.ID.2))
  
  tmet
}

import_csv_directory <- function(dir_path) {
  fs <- list.files(dir_path, pattern = "\\.csv$", full.names = F)
  if (length(fs) == 0) return(NULL)
  
  tdat <- c()
  for (f in fs){
    idat <- read.csv(paste0(dir_path,f) )
    if ( ("PLFA.Wt" %in% colnames(idat)) ) {idat <- idat %>% select(-PLFA.Wt)}
    fc <- str_extract(f,"[0-9].*(?=\\.csv)")
    idat <- idat %>% mutate(batch_ID=fc)
    
    tdat <- rbind(tdat,idat)
  }
  
  colnames(tdat) <- c("Sample.Type","Customer.No",
                      "Name","Company","Address.1","Address.2","City","State","Zip",
                      "Date.Received","Date.Reported","Lab.No", "Results.For",
                      "Sample.ID.1","Sample.ID.2","Sample.ID.3", "Begin.Depth", "End.Depth",
                      "Crop","Past.Crop","Total.Living.Microbial.Biomass.ng.g","Protozoan.ng.g",
                      "Protozoan.ng.g.perc.Biomass", "Cyclo.19.0.ng.g", "PolyUnsaturated.ng.g",
                      "Cyclo.17.0.ng.g", "MonoUnsaturated.ng.g", "Saturated.ng.g", "Unsaturated.ng.g",
                      "Pre.18.1w7c.cy19.0.ng.g","Pre.18.1.w7c.ng.g","Pre.16.1w7c.cy17.0.ng.g",
                      "Pre.16.1.w7c.ng.g","Monounsaturated.Polyunsaturated.ng.g","Saturated.Unsaturated.ng.g",
                      "Gram.posneg.ratio.ng.g","Predator.Prey.ng.g","Fungi.Bacteria.ng.g",
                      "Undifferentiated.ng.g","Undifferentiated.ng.g.perc.Biomass","Gram.pos.ng.g",
                      "Gram.pos.ng.g.perc.Biomass", "Saprophytes.ng.g","Saprophytes.ng.g.perc.Biomass",
                      "Arbuscular.Mycorrhizal.ng.g","Arbuscular.Mycorrhizal.ng.g.perc.Biomass","Total.Fungi.ng.g",
                      "Total.Fungi.ng.g.perc.Biomass","Rhizobia.ng.g", "Rhizobia.ng.g.perc.Biomass","Gram.neg.ng.g",
                      "Gram.neg.ng.g.perc.Biomass", "Actinomycetes.ng.g", "Actinomycetes.ng.g.perc.Biomass", 
                      "Total.Bacteria.ng.g", "Total.Bacteria.ng.g.perc.Biomass", 
                      "Functional.Group.Diversity.Index.ng.g", "batch_ID")
  
  tdat <- tdat %>% 
    mutate(Sample.ID.2 = gsub('_','-',Sample.ID.2)) 
  
  tdat
  
}

list_nmds_files <- function(dir = NMDS_PATH) {
  if (!dir.exists(dir)) return(character(0))
  files <- list.files(dir, pattern = "\\.rds$", ignore.case = TRUE)
  files[order(file.mtime(file.path(dir, files)), decreasing = TRUE)]
}


sym_diff <- function(a,b) list(full=setdiff(union(a,b), intersect(a,b)), left=setdiff(a,b), right=setdiff(b,a) )

######################
### QC Functions


metric_metadata <- function(metadata) {
  if (is.null(metadata)) {
    return(list(pass = FALSE, text = "Metadata: no .xlsx file loaded"))
  }
  has_id <- ID_COL %in% names(metadata)
  list(
    pass = has_id,
    text = if (has_id) {
      sprintf("Metadata: %d samples loaded", nrow(metadata))
    } else {
      sprintf("Metadata: column %s not found", ID_COL)
    }
  )
}

metric_csv_data <- function(csv_data) {
  if (is.null(csv_data)) {
    return(list(pass = FALSE, text = "CSV data: no CSV files found"))
  }
  n_files <- length(list.files(VOLUMES))
  list(pass = TRUE,
       text = sprintf("CSV data: %s files, %d rows loaded", n_files, nrow(csv_data)))
}

metric_aggregated <- function(path = AGGREGATED_PATH) {
  found <- file.exists(path)
  tagg <- read.csv(path)
  trow <- nrow(tagg)
  list(pass = found,
       text = if (found) paste0("Aggregated data: ", trow, " samples loaded") else "Aggregated data: not found")
}

import_qc <- function(tmeta, tagg){
  ndiff1 <- length(setdiff(tagg$Sample.ID.2,tmeta$Sample.ID.2))
  ndiff2 <- length(setdiff(tmeta$Sample.ID.2,tagg$Sample.ID.2))
  if (ndiff1>0){
    list(text = paste0("Warning -- ", ndiff1, " samples excluded found in data but not metadata"),
         pass=F)
  } else if (ndiff2>0){
    list(text = paste0("Warning -- ", ndiff2, " samples excluded found in metadata but not data"),
         pass=F)
  } else {
    list(text = "All samples match",
         pass = T)
  }
}

list_csv_dirs <- function(root = VOLUMES) {
  if (!dir.exists(root)) return(character(0))
  dirs <- list.dirs(root, recursive = TRUE)
  has_csv <- vapply(dirs, function(d)
    length(list.files(d, pattern = "\\.csv$", ignore.case = TRUE)) > 0, logical(1))
  dirs[has_csv]
}

choose_agg <- function(path = AGGREGATED_PATH, csvdat, tmet){
  if(!file.exists(path)){
    csvdat
  } else {
    tmp <- read.csv(path) #agg data
    idiff <- sym_diff(tmp$Sample.ID.2,csvdat$Sample.ID.2)
    jdiff <- sym_diff(tmet$Sample.ID.2,tmp$Sample.ID.2)
    kdiff <- sym_diff(tmet$Sample.ID.2,csvdat$Sample.ID.2)
    
    res <- case_when(length(idiff$full)==0~list(text = "Agggregated data is up to date.",
                                                pass=T),
                     length(idiff$full) != 0 ~ list(text = paste0("Warning: ", length(idiff$full), 
                                                    " Aggregated samples NOT MATCHING .csv files"),
                                      pass=F) )
    
    itxt <- res$text
    if (length(jdiff$full) > 0) {itxt <- paste0(itxt, " |||| Warning: ", length(jdiff$full), 
                                                " Aggregated samples & metadata NOT MATCHING")
                                  res$pass <- F}
    if (length(kdiff$full) > 0) {itxt <- paste0(itxt, " |||| Warning: ", length(kdiff$full), 
                                                " Metadata samples and .csv samples NOT MATCHING")
                                  res$pass <- F}
    msamp <- unique(c(idiff$full, jdiff$full, kdiff$full))
    itxt <- paste0(itxt, " |||| Sample Mismatches: ", paste0(msamp, collapse=";"))
    
    list(text = itxt, pass = res$pass, out = tmp)
  }
}

qc_table_metadata <- function(metadata, ids) {
  metadata[metadata[[ID_COL]] %in% ids, , drop = FALSE]
}

qc_table_data <- function(csv_data, ids) {
  csv_data[csv_data[[ID_COL]] %in% ids, , drop = FALSE]
}


#######
## UI helpers

# Builds the HTML label for one icon button: custom icon image + caption
plot_button_label <- function(icon_file, label) {
  as.character(tags$span(
    class = "plot-btn",
    tags$img(src = file.path("icons", icon_file), alt = "", height = "32"),
    tags$span(class = "plot-btn-label", label)
  ))
}

# One line of large, colored metric text
metric_line <- function(m) {
  div(
    class = paste("metric-line", if (isTRUE(m$pass)) "metric-pass" else "metric-fail"),
    icon(if (isTRUE(m$pass)) "circle-check" else "circle-xmark"),
    span(m$text)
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

##facet functions
facet_choices <- function(df, vars) {

  if (is.null(df)) return(list())
  if (length(unname(unlist(vars))) == 0) return(list())
  
  res <- list("x"="","y"="")
  
  print("facet_choices vars")
  print(vars)
  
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
  print("final facet_choices")
  print(res)
  res
}

split_facet_values <- function(x) {
  if (length(x) == 0) return(list())
  parts <- strsplit(x, "::", fixed = TRUE)
  vars  <- vapply(parts, `[`, "", 1)
  vals  <- vapply(parts, function(p) paste(p[-1], collapse = "::"), "")
  split(vals, vars)
}

placeholder_plot <- function(title, opts = list()) {
  opt_text <- vapply(names(opts), function(n) {
    v <- opts[[n]]
    v <- if (is.list(v)) {
      paste(sprintf("%s = %s", names(v), vapply(v, paste, "", collapse = "/")), collapse = "; ")
    } else {
      paste(v, collapse = ", ")
    }
    sprintf("%s: %s", n, if (nzchar(v)) v else "(none)")
  }, "")
  ggplot() +
    annotate("text", x = 0, y = 0, label = paste(c(title, "", opt_text), collapse = "\n"),
             size = 4.5) +
    theme_void()
}

app_css <- "
  .metric-line { font-size: 1.75rem; font-weight: 600; margin: 0 0 1rem;
                 display: flex; gap: .6rem; align-items: center; }
  .metric-pass { color: var(--bs-success); }
  .metric-fail { color: var(--bs-danger); }
  .metric-empty { font-size: 1.1rem; color: var(--bs-secondary-color); }

  .plot-btn { display: flex; flex-direction: column; align-items: center; gap: .25rem; }
  .plot-btn-label { font-size: .75rem; }
  #plot_type .btn { padding: .5rem .25rem; }

  /* sidebar content stacks top-down, refresh button sits at the bottom */
  .bslib-sidebar-layout > .sidebar > .sidebar-content { display: flex;
                 flex-direction: column; min-height: 100%; }
  .sidebar-refresh { margin-top: auto; padding-top: 1rem;
                 border-top: 1px solid var(--bs-border-color); }
"

###########
##### Compute functions

compute_nmds <- function(data, meta, x_axis, y_axis,color_by){
  print('computing')
  mat <- data %>% select(Protists_Biomass, Undifferentiated_Biomass,
                        Saprophytes_Biomass,Arbuscular_Mycorrhizal_Fungal_Biomass,
                        Actinobacteria_Biomass,Other_Gram_Neg_Biomass,Other_Gram_Pos_Biomass, Rhizobia_Biomass) %>% 
    mutate(across(everything(), ~replace_na(., 0))) %>% 
    as.data.frame()
  
  tdat <- data %>% select(Sample.ID.2, Substrate, Desert )
  
  rownames(mat) <- as.character(data$Sample.ID.2)
  
  mat <- mat %>% 
    filter(rowSums(across(everything()), na.rm = TRUE) > 0) %>% 
    mutate(across(everything(), function(x){scale(x) + 3}))
  
  X <- vegdist(mat, method='bray', na.rm = T)
  out <- metaMDS(X,
                 k=3,
                 wascores = T,
                 weakties=T,
                 try=50,
                 trymax=100,
                 parallel=8,
                 maxit=300)
  gdat <- data.frame(out$points)
  gdat$goodness <- goodness(out)
  gdat$Sample.ID.2 <- rownames(gdat)
  gdat <- left_join(gdat, meta , by='Sample.ID.2')

  gcols <- c("Biocrust_Type_Coarse","Substrate","Desert")  
  centroids <- list(data.frame(),data.frame(),data.frame())
  names(centroids) <- gcols
  for (ivar in gcols){
    icentroids <- gdat %>% 
      group_by(!!sym(ivar)) %>% 
      summarize(across(all_of(c("MDS1","MDS2","MDS3")), mean))
    print(head(icentroids))
    print(centroids[[ivar]])
    centroids[[ivar]] <- icentroids
  }
  
  
  list('gdat'=gdat, 'centroids'=centroids)
}

###########
###### Plot functions 


#generate bar plot
plot_biomass_bar <- function(data, y_measure, biomass_coarse, 
                             x_measure, x_group, 
                             facet_x, facet_y, facet_values) {
  tmp <- data$agg_data$out
  imeta <- data$metadata 
  
  #summarize within x-groups
  if (x_measure=="Mean"){imfunc <- mean} else if (x_measure=="Median"){imfunc <- median} else {imfunc <- NULL}
  
  #which cols to keep when facetting / group by x
  fcols <- c()
  if(nchar(facet_x)>1){fcols <- c(fcols, facet_x)}
  if(nchar(facet_y)>1){fcols <- c(fcols, facet_y)}
  if(nchar(x_group)>1){fcols <- c(fcols, x_group)}
  
  fcols <- intersect(fcols, colnames(imeta))
  
  #select fill axis options
  if (biomass_coarse=="Biocrust_Type_Coarse"){
    ifcols <- c("Protists_Biomass",
                "Fungal_Biomass",
                "Bacteria_Biomass",
                "Undifferentiated_Biomass") 
    fpal <- quadpal
    tmp <- tmp %>% rename("Fungal_Biomass"="Total_Fungal_Biomass",
                          "Bacteria_Biomass"="Total_Bacteria_Biomass")
  } else if (biomass_coarse=="Biocrust_Type_Fine"){ 
      ifcols <-  c("Protists_Biomass",
                   'Actinobacteria_Biomass',
                   'Other_Gram_Pos_Biomass',
                   'Other_Gram_Neg_Biomass',
                   'Rhizobia_Biomass',
                   'Saprophytes_Biomass',
                   'Arbuscular_Mycorrhizal_Fungal_Biomass',
                   'Undifferentiated_Biomass')
      fpal <- octpal
  }

  #filter facet choices (optional)
  #if (length(unname(unlist(facet_values$x)))>0){
  #  tmp <- tmp %>% filter(!!sym(facet_x) %in% facet_values$x)
  #}
  #if (length(unname(unlist(facet_values$y)))>0){
  #  tmp <- tmp %>% filter(!!sym(facet_y) %in% facet_values$y)
  #}
  
  
  #depending on y measurement, produce different tmp data
  if (y_measure=="Total"){
    ytit <- "Total Biomass (ng/g)"
    if ((!is.null(imfunc))&&(length(fcols)>0)){ #summarize along x-groups
      tmp <- tmp %>% 
        select(all_of(c(ID_COL,ifcols))) %>% 
        pivot_longer(!(!!sym(ID_COL)), names_to = "variable", values_to = 'value') %>% 
        left_join(., imeta, by=ID_COL) %>% 
        group_by(!!!syms(fcols), variable) %>% summarize(value = imfunc(value))
    } else {
      tmp <- tmp %>% #sample-level
        select(all_of(c(ID_COL,ifcols))) %>% 
        pivot_longer(!(!!sym(ID_COL)), names_to = "variable", values_to = 'value') %>% 
        left_join(., imeta, by=ID_COL) 
      }
  } else if ((y_measure=="Relative") || (y_measure=="Percent")){
      ytit <- "Relative Biomass"
      if ((!is.null(imfunc))&&(x_group %in% colnames(tmp))){ #summarize along x-groups
        tmp <- tmp %>% 
          select(all_of(c(ID_COL,ifcols))) %>% 
          pivot_longer(!(!!sym(ID_COL)), names_to = "variable", values_to = 'value') %>% 
          left_join(., imeta, by=ID_COL) %>% 
          group_by(!!!syms(fcols), variable) %>%  #x-group
          summarize(Biomass=sum(value, na.rm = T)) %>% ungroup() %>% 
          group_by(!!!syms(fcols)) %>%  #x-group
          mutate(Group_Total = sum(Biomass),
                 value = Biomass / Group_Total) %>% ungroup()
        } else { #no x-groups found
        tmp <- tmp %>% 
            select(all_of(c(ID_COL,ifcols))) %>% 
            pivot_longer(!(!!sym(ID_COL)), names_to = "variable", values_to = 'value') %>% 
            left_join(., imeta, by=ID_COL) %>% 
            group_by(!!sym(ID_COL), variable) %>%  #x-group
            summarize(Biomass=sum(value, na.rm = T)) %>% ungroup() %>% 
            group_by(!!!syms(fcols)) %>%  #x-group
            mutate(Group_Total = sum(Biomass),
                   value = Biomass / Group_Total) %>% ungroup()
        }
    
    if (y_measure=="Percent"){
      ytit <- "Relative Biomass (%)"
      tmp <- tmp %>% mutate(value = value*100)
    }
    
  } 
  

  #graph without facets
  if (nchar(x_group)>1){XVAR <- x_group} else {XVAR <- ID_COL}
  tmp <- tmp %>% mutate(variable = factor(variable, levels=ifcols))
  igg <- ggplot(tmp)+
    geom_bar(mapping=aes(x=!!sym(XVAR), y=value, fill=variable), stat='identity',width=1)+
    scale_y_continuous(expand = c(0,0))+
    scale_fill_manual(values = fpal)+
    theme_bw()+
    theme(text = element_text(size=14),
          title = element_text(size=18),
          strip.text = element_text(size=16),
          axis.ticks = element_blank(),
          legend.title = element_blank(),
          panel.grid = element_blank())+
    ylab(ytit)+
    xlab("")+
    ggtitle("")


  #add optional facet
  if ((nchar(facet_x)>1)&&(nchar(facet_y)>1)){
    igg <- igg+
      facet_grid2(cols=vars(.data[[facet_x]]),rows=vars(.data[[facet_y]]), 
                  scales = 'free', independent = T)
  } else if (nchar(facet_x)>1){
    igg <- igg+
      facet_grid2(cols=vars(.data[[facet_x]]), scales = 'free')
  } else if (nchar(facet_y)>1){
    igg <- igg+
      facet_grid2(rows=vars(.data[[facet_y]]), scales = 'free')
  }

  
  #remove tick labels if no xgroup, otherwise tilt text and remove axis title
  if (XVAR==ID_COL){
    igg <- igg + theme(axis.text.x = element_blank())
  } else {
    igg <- igg + theme(axis.text.x = element_text(angle=45, hjust=1),
                       axis.title.x = element_blank())
  }
  
  igg
}

plot_nmds <- function(data, nmds, x_axis, y_axis, color_by) {
  
  itmp <- nmds
  
  gdat <- itmp[["gdat"]]
  centroids <- itmp[["centroids"]][[color_by]]

  ipal <- case_when(color_by=="Desert"~list(ipal=desert_pal),
                    color_by=="Substrate"~list(ipal=substrate_pal),
                    color_by=="Biocrust_Type_Coarse"~list(ipal=crust_pal_coarse))
  ipal <- ipal[['ipal']]
  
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
    ggtitle("PLFA NMDS")
  igg
  
}

plot_diversity <- function(data) {
  imeta <- data$metadata %>% select(SampleID=Sample.ID.2, everything())
  tmp <- data$agg_data$out %>% 
    select(SampleID=Sample.ID.2,
           Shannon_Diversity, Fungi_to_Bacteria_Ratio) %>% 
    mutate(SampleID=as.character(SampleID),
           LFC_Fungi_Bacteria_Ratio = log2(Fungi_to_Bacteria_Ratio)) %>% 
    pivot_longer(!c(SampleID, Fungi_to_Bacteria_Ratio), names_to= "variable", values_to = 'value') %>% 
    left_join(., imeta, by="SampleID") %>% 
    mutate(SampleID=as.character(SampleID)) 
  
  igg <- ggplot(tmp)+
    geom_hline(yintercept=0, linewidth=0.1)+
    geom_bar(mapping=aes(x=SampleID, y=value, fill=Biocrust_Type_Coarse), stat='identity',width=1)+
    facet_grid(variable~Biocrust_Type_Coarse, scales='free')+
    scale_fill_manual(values=crust_pal_coarse)+
    scale_x_discrete(expand=c(0,0))+
    scale_y_continuous(expand=c(0,0))+
    theme_bw()+
    theme(text = element_text(size=14),
          title = element_text(size=18),
          strip.text = element_text(size=16),
          axis.text.x = element_blank(), 
          axis.ticks = element_blank(),
          legend.title = element_blank(),
          panel.grid = element_blank())+
    guides(fill='none')+
    xlab("Sample")+
    ylab("")
  igg
}

plot_violin <- function(data, show_points,  
                        y_measure, x_group,
                        facet_x, facet_y, facet_values) {
  
  tmp <- data$agg_data$out
  imeta <- data$metadata 
  
  #set fillpal
  fpal <- switch(x_group,
           "Biocrust_Type_Coarse" = crust_pal_coarse,
           "Biocrust_Type_Fine" = crust_pal_fine,
           "Biomass Coarse" = quadpal,
           "Biomass Fine" = octpal,
           "Substrate" = substrate_pal,
           "Desert" = desert_pal)
  
  #which cols to keep when facetting / group by x
  fcols <- c()
  if(nchar(facet_x)>1){fcols <- c(fcols, facet_x)}
  if(nchar(facet_y)>1){fcols <- c(fcols, facet_y)}
  
  fcols <- intersect(fcols, colnames(imeta))
  
  print('1')
  print(x_group)
  print(fpal)

  if (x_group=="Biomass Coarse"){
    ifcols <- c("Protists_Biomass",
                "Fungal_Biomass",
                "Bacteria_Biomass",
                "Undifferentiated_Biomass") 
    tmp <- tmp %>% rename("Fungal_Biomass"="Total_Fungal_Biomass",
                          "Bacteria_Biomass"="Total_Bacteria_Biomass")
  } else { 
    ifcols <-  c("Protists_Biomass",
                 'Actinobacteria_Biomass',
                 'Other_Gram_Pos_Biomass',
                 'Other_Gram_Neg_Biomass',
                 'Rhizobia_Biomass',
                 'Saprophytes_Biomass',
                 'Arbuscular_Mycorrhizal_Fungal_Biomass',
                 'Undifferentiated_Biomass')
  }
  
  print('2')
  #filter facet choices (optional)
  #if (length(unname(unlist(facet_values$x)))>0){
  #  tmp <- tmp %>% filter(!!sym(facet_x) %in% facet_values$x)
  #}
  #if (length(unname(unlist(facet_values$y)))>0){
  #  tmp <- tmp %>% filter(!!sym(facet_y) %in% facet_values$y)
  #}
  
  
  #depending on y measurement, produce different tmp data
  if (y_measure=="Total"){
    tmp <- tmp %>% 
      select(all_of(c(ID_COL,ifcols))) %>% 
      pivot_longer(!(!!sym(ID_COL)), names_to = "variable", values_to = 'value') %>% 
      left_join(., imeta, by=ID_COL) 

    ytit <- "Total Biomass ng/g"
  } else if ((y_measure=="Relative") || (y_measure=="Percent")){
    
      tmp <- tmp %>% 
        select(all_of(c(ID_COL,ifcols))) %>% 
        pivot_longer(!(!!sym(ID_COL)), names_to = "variable", values_to = 'value') %>% 
        left_join(., imeta, by=ID_COL) %>% 
        group_by(!!sym(ID_COL)) %>%  #x-group
        mutate(Group_Total=sum(value, na.rm = T)) %>% ungroup() %>% 
        mutate(value = value / Group_Total) %>% ungroup()

      ytit <- "Relative Biomass"
    if (y_measure=="Percent"){
      tmp <- tmp %>% mutate(value = value*100)
      ytit <- "Percent Biomass"
    }
    
  } 
  
   if (x_group %in% c("Biomass Coarse","Biomass Fine")){
    x_group <- "variable"
    tmp <- tmp %>% mutate(variable = factor(variable, levels = ifcols))
   }
  
  if (x_group=="Biocrust_Type_Fine"){
    tmp <- tmp %>% mutate(Biocrust_Type_Fine = factor(case_when(grepl("LCC",Biocrust_Type_Fine)~"LCC",
                                                             grepl("DCC",Biocrust_Type_Fine)~"DCC",
                                                             grepl("CLAV",Biocrust_Type_Fine)~"CLAV",
                                                             grepl("COLLE2",Biocrust_Type_Fine)~"COLLE2",
                                                             grepl("SAM",Biocrust_Type_Fine)~"SAM",
                                                             grepl("TAM",Biocrust_Type_Fine)~"TAM"), 
                                                   levels = c("CLAV","COLLE2","LCC","DCC","SAM",'TAM'))) 
  }
  print(unique(tmp$Biocrust_Type_Fine))
  print(unique(tmp$Biocrust_Type_Coarse))
  
  #graph without facets
  igg <- ggplot(tmp)+
    geom_violin(mapping=aes(x=!!sym(x_group), y=value, fill=!!sym(x_group)))+
    scale_fill_manual(values = fpal)+
    scale_y_continuous(expand = c(0,0))+
    theme_bw()+
    theme(text = element_text(size=14),
          title = element_text(size=18),
          strip.text = element_text(size=16),
          axis.ticks = element_blank(),
          legend.title = element_blank(),
          axis.text.x = element_blank(),
          axis.title.x = element_blank())+
    ylab(ytit)+
    xlab(str_to_title(fill_var))+
    ggtitle("")
  
  
  print('4')
  #add optional facet
  if ((nchar(facet_x)>1)&&(nchar(facet_y)>1)){
    igg <- igg+
      facet_grid2(cols=vars(.data[[facet_x]]),rows=vars(.data[[facet_y]]), 
                  scales = 'free', independent = T)
  } else if (nchar(facet_x)>1){
    igg <- igg+
      facet_grid2(cols=vars(.data[[facet_x]]), scales = 'free')
  } else if (nchar(facet_y)>1){
    igg <- igg+
      facet_grid2(rows=vars(.data[[facet_y]]), scales = 'free')
  }
  
  
  print('5')
  #add optional point overlay
  if (show_points){
    igg <- igg + 
      new_scale_fill()+
      geom_jitter(mapping=aes(x=!!sym(x_group), y=value, fill=Substrate, shape=Substrate), 
                  height = 0, width=0.2, alpha=0.5, stroke=.5)+
      scale_fill_manual(values =  substrate_pal)+
      scale_shape_manual(values=c(22,21))
  }

  igg
  
  
}




make_exploration_plot <- function(plot_type, params, data=NULL) {
  
  switch(
    plot_type,
    biomass_bar = plot_biomass_bar(data, params$bar_y_measure,params$bar_biomass_coarse,
                                   params$bar_x_measure,params$bar_x_group,
                                   params$facet_x, params$facet_y, params$facet_values),
    nmds        = plot_nmds(data, params$nmds, params$nmds_x, params$nmds_y, params$color_by),
    diversity   = plot_diversity(data),
    violin      = plot_violin(data, params$show_points, 
                              params$violin_y_measure, params$violin_x_group, 
                              params$facet_x, params$facet_y, params$facet_values),
    stop("Unknown plot type: ", plot_type)
  )
}


##############
#### UI  
##############

ui <- page_navbar(
  title  = "PLFA Ingestion Pipeline",
  theme  = bs_theme(version = 5, preset = "vapor"),   
  navbar_options = navbar_options(
    bg    = "#1a0933",   # header background
    theme = "dark"       # light text
  ),
  header = tags$head(
    tags$style(HTML(app_css))
  ),
  
  
  ##############
  ####### Tab 1: Data Digestion 
  nav_panel(
    "Digestion",
    layout_sidebar(
      sidebar = sidebar(
        width = 320,
        fileInput("meta_file", "Metadata (.xlsx)", accept = ".xlsx",placeholder = basename(DEFAULT_META_PATH)),
        selectInput("csv_dir", "CSV folder", choices = VOLUMES),
        actionLink("rescan_dirs", "Rescan folders", icon = icon("arrows-rotate")),
        
        textAreaInput("blacklist_paste", "Exclude sample IDs", rows = 4,
                      placeholder = "Copy IDs separated by semicolons"),
        div(class = "d-flex gap-2",
            actionButton("blacklist_add", "Add to exclusions", icon = icon("ban"),
                         class = "btn-outline-danger flex-fill"),
            actionButton("blacklist_clear", "Clear", class = "btn-outline-secondary")),
        uiOutput("blacklist_summary"),
        #verbatimTextOutput("diag"),
        refresh_button("refresh_digest")
      ),
      card(
        card_header("Import status"),
        
        uiOutput("digest_metrics")
      )
    )
  ),
  
  ##############
  ######## Tab 2: Data Exploration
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
        
        
        # parameters shown depend on the plot type
        # hidden inputs keep their values 
        conditionalPanel(
          "input.plot_type == 'biomass_bar'",
          radioButtons("bar_y_measure", "Biomass Units", inline = TRUE,
                       choices = c("Total","Relative","Percent"),selected="Total"),
          radioButtons("bar_biomass_coarse", "Biocrust Resolution", inline = TRUE,
                       choices = c("Coarse"="Biocrust_Type_Coarse","Fine"="Biocrust_Type_Fine"),
                       selected="Biocrust_Type_Coarse"),
          radioButtons("bar_x_group", "Group X?", inline = TRUE,
                       choices = c("Sample ID"="Sample.ID.2","Desert","Substrate",
                                   "Crust Coarse"="Biocrust_Type_Coarse","Crust Fine"="Biocrust_Type_Fine"),
                       selected="Sample.ID.2"),
          radioButtons("bar_x_measure", "Sample Summary Function", inline = TRUE,
                       choices = c("None","Mean","Median"),
                       selected="None"),
        ),
        
        conditionalPanel(
          "input.plot_type == 'nmds'",
          
          radioButtons("nmds_source", "NMDS", inline = TRUE,
                       choices = c("Compute New" = "compute", "Load Existing" = "load")),
          conditionalPanel(
            "input.nmds_source == 'load'",
            selectInput("nmds_file", "Saved NMDS", choices = NULL)
          ),
          
          selectInput("nmds_x", "X axis", choices = NMDS_AXES, selected = NMDS_AXES[1]),
          selectInput("nmds_y", "Y axis", choices = NMDS_AXES, selected = NMDS_AXES[2]),
          radioButtons("color_by", "Color by", choices = COLOR_VARS)
        ),
        
        conditionalPanel(
          "input.plot_type == 'diversity'",
          tags$p(class = "text-muted", "This plot has no options.")
        ),
        
        conditionalPanel(
          "input.plot_type == 'violin'",
          checkboxInput("violin_points", "Show points", TRUE),
          radioButtons("violin_y_measure", "Biomass Units", inline = TRUE,
                       choices = c("Total","Relative","Percent"),selected="Total"),
          radioButtons("violin_x_group", "Choose X Axis", inline = TRUE,
                       choices = c("Biomass Coarse", "Biomass Fine",
                                   "Crust Coarse"="Biocrust_Type_Coarse","Crust Fine"="Biocrust_Type_Fine"),
                       selected="Biomass Coarse")
        ),
        
        # Shared by Biomass and Violin
        conditionalPanel(
          "input.plot_type == 'biomass_bar' || input.plot_type == 'violin'",
          selectInput("facet_x", "Facet columns by", choices = c("None" = " ", FACET_VARS), selected=" "),
          selectInput("facet_y", "Facet rows by",    choices = c("None" = " ", FACET_VARS), selected=" "),
          pickerInput("facet_values_x", "Facet values (Columns)", choices = NULL, multiple = TRUE,
                      options = pickerOptions(actionsBox = TRUE, liveSearch = TRUE,
                                              selectedTextFormat = "count > 3",
                                              noneSelectedText = "Choose a facet variable first")),
          pickerInput("facet_values_y", "Facet values (Rows)", choices = NULL, multiple = TRUE,
                      options = pickerOptions(actionsBox = TRUE, liveSearch = TRUE,
                                              selectedTextFormat = "count > 3",
                                              noneSelectedText = "Choose a facet variable first"))
        ),
        
        div(class = "sidebar-refresh",
            conditionalPanel(
              "input.plot_type == 'nmds' && input.nmds_source == 'compute'",
              actionButton("nmds_save", "Save NMDS", icon = icon("floppy-disk"),
                           class = "btn-outline-primary w-100 mb-2")
            ),
            actionButton("refresh_explore", "Refresh", icon = icon("rotate"),
                         class = "btn-primary w-100"))
      ),
      card(
        full_screen = TRUE,
        card_header(
          class = "d-flex justify-content-between align-items-center",
          "Plot",
          actionButton("plot_save", "Save plot", icon = icon("download"),
                       class = "btn-sm btn-outline-primary")
        ),
        plotOutput("explore_plot", height = "650px")
      )
    )
  ),
  #########
  ### Tab 3: Data Quality Control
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
                                   noneSelectedText = "Load data in Data Digestion first")
        ),
        refresh_button("refresh_qc"),
        textAreaInput("qc_paste", "Or paste sample IDs", rows = 5,
                      placeholder = "One per line, or separated by commas, tabs or spaces"),
        actionButton("qc_paste_apply", "Select pasted IDs", icon = icon("paste"),
                     class = "btn-outline-primary w-100")
      ),
      card(card_header("Metadata"),   DTOutput("qc_table_meta")),
      card(card_header("Sample data"), DTOutput("qc_table_data"))
    )
  )
)

##############
### Server 
###########

server <- function(input, output, session) {
  
  diag <- c(
    paste("working dir:", getwd()),
    paste("app files:", paste(list.files(recursive = TRUE), collapse = ", ")),
    paste("cleancrust exists:", file.exists("data/cleaned_crust_data.csv")),
    paste("meta exists:", file.exists("./data/20261025_MetaData_PLFA.xlsx"))
  )
  output$diag <- renderText(paste(diag, collapse = "\n"))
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
  
  ##############
  # Tab 1: Data Digestion 
  ##############
  observeEvent(input$rescan_dirs, {
    dirs <- list_csv_dirs()
    if (length(dirs) == 0) {
      showNotification(paste("No folders with CSV files found under", VOLUMES),
                       type = "warning", duration = NULL)
    }
    updateSelectInput(session, "csv_dir",
                      choices = c("Select a folder" = "", dirs))
  }, ignoreNULL = FALSE)   # also runs once when the app starts
  
  csv_dir_path <-  reactive({
    if (isTruthy(input$csv_dir)){
      input$csv_dir 
    } else if (file.exists(VOLUMES)){
      VOLUMES
    } else {character(0)}
  })

  
  # All importing happens here, only when Refresh is clicked
  digested <- eventReactive(input$refresh_digest, {
    withProgress(message = "Importing data", value = 0, {
      metadata <- NULL
      csv_data <- NULL
      agg_data <- NULL
      
      if (!is.null(input$meta_file)) {
        incProgress(0.3, detail = "Importing Metadata")
        metadata <- tryCatch(
          import_metadata(input$meta_file$datapath),
          error = function(e) {
            showNotification(paste("Metadata import failed:", conditionMessage(e)),
                             type = "error", duration = NULL)
            NULL
          }
        )
      } else if (file.exists(DEFAULT_META_PATH)){
        incProgress(0.3, detail = "Importing Default Metadata")
        metadata <- import_metadata(DEFAULT_META_PATH)
      } else{
        showNotification("Metadata import failed: NO DEFAULT FOUND",type="error",duration=10)
        NULL
      }
      
      dir <- csv_dir_path()
      if (length(dir)) {
        incProgress(0.4, detail = "Loading latest CSV files")
        csv_data <- tryCatch(
          import_csv_directory(dir),
          error = function(e) {
            showNotification(paste("CSV import failed:", conditionMessage(e)),
                             type = "error", duration = NULL)
            NULL
          }
        )
      }
      
      agg_data <- choose_agg(AGGREGATED_PATH,csv_data,metadata)
      
      incProgress(0.3, detail = "Done")
      list(metadata = metadata, csv_data = csv_data, agg_data = agg_data, csv_dir = dir)
    })
  })
  
  output$digest_metrics <- renderUI({
    if (input$refresh_digest == 0) {
      return(div(class = "metric-empty",
                 "Choose the metadata file and CSV folder, then click Refresh."))
    }
    d <- digested()
    tagList(
      metric_line(metric_metadata(d$metadata)),
      metric_line(metric_csv_data(d$csv_data)),
      metric_line(metric_aggregated()),
      metric_line(d$agg_data)
    )
  })
  
  
  # When digested is called, update qc IDs
  observeEvent(digested(), {

    meta <- digested()$metadata
    ids <- if (!is.null(meta) && ID_COL %in% names(meta)) {
      sort(unique(as.character(meta[[ID_COL]])))
    } else {
      character(0)
    }
    updatePickerInput(session, "qc_ids", choices = ids, selected = character(0))
  })
  
  #apply blacklist producing clean_data
  clean_data <- reactive({
    req(!is.null(digested()$agg_data))
    req(!is.null(digested()$metadata))
    tmp <- digested()
    iids <- blacklist()
    
    tmp$metadata <- tmp$metadata %>% filter(!(Sample.ID.2 %in% iids))
    tmp$csv_data <- tmp$csv_data %>% filter(!(Sample.ID.2 %in% iids))
    tmp$agg_dat$out <- tmp$agg_dat$out %>% filter(!(Sample.ID.2 %in% iids))
    return(tmp)
  })
  ###################
  ####### Tab 2: Data Exploration 
  ###################
  
  #update facet choices
  observe({ 
    req(input$refresh_digest > 0)
    req(!is.null(clean_data()$agg_data))
    req(length(input$facet_x)>0 || length(input$facet_y)>0)
    
    df   <- clean_data()$agg_data$out          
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
    print(f_vars)
    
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
  
  
  ##NMDS functions
  nmds_result <- reactiveVal(NULL)   
  nmds_key    <- reactiveVal(NULL)   
  refresh_nmds_files <- function() {
    updateSelectInput(session, "nmds_file", choices = list_nmds_files())
  }
  
  observeEvent(input$nmds_source, {
    if (input$nmds_source == "load") {
      updateSelectInput(session, "nmds_file", choices = list_nmds_files())
    } 
  })
  
  # NMDS Save: ask for a file name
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
  
  
  #SAVE PLOT
  observeEvent(input$plot_save, {
    if (input$refresh_explore == 0) {
      showNotification("Click Refresh to draw a plot before saving.", type = "warning")
      return()
    }
    
    # Default size: the plot's current size on screen (96 px per inch)
    w <- session$clientData$output_explore_plot_width
    h <- session$clientData$output_explore_plot_height
    w <- if (is.null(w)) 10 else round(w / 96, 1)
    h <- if (is.null(h)) 7  else round(h / 96, 1)
    
    showModal(modalDialog(
      title = "Save plot",
      easyClose = TRUE,
      textInput("plot_save_name", "File name",
                value = paste0(input$plot_type, format(Sys.time(), "_%Y-%m-%d_%H%M"))),
      selectInput("plot_save_format", "Format",
                  choices = c("PNG" = "png", "PDF" = "pdf", "SVG" = "svg", "TIFF" = "tiff")),
      layout_columns(
        numericInput("plot_save_width",  "Width (in)",  value = w, min = 1, max = 50, step = 0.5),
        numericInput("plot_save_height", "Height (in)", value = h, min = 1, max = 50, step = 0.5)
      ),
      conditionalPanel(
        "input.plot_save_format == 'png' || input.plot_save_format == 'tiff'",
        numericInput("plot_save_dpi", "Resolution (dpi)", value = 300, min = 72, max = 1200, step = 50)
      ),
      footer = tagList(
        modalButton("Cancel"),
        downloadButton("plot_download", "Download", class = "btn-primary")
      )
    ))
  })
  
  output$plot_download <- downloadHandler(
    filename = function() {
      name <- gsub("[^A-Za-z0-9._-]", "_", trimws(input$plot_save_name))
      name <- sub("\\.(png|pdf|svg|tiff)$", "", name, ignore.case = TRUE)
      if (!nzchar(name)) name <- "plot"
      paste0(name, ".", input$plot_save_format)
    },
    content = function(file) {
      ggsave(file, plot = explore_plot(), device = input$plot_save_format,
             width = input$plot_save_width, height = input$plot_save_height,
             units = "in", dpi = input$plot_save_dpi, bg = "white")
      removeModal()
    }
  )
  
  explore_plot <- eventReactive(input$refresh_explore, {
    validate(need(input$refresh_explore > 0,
                  "Choose a plot type and settings, then click Refresh."))
    
    params <- list(
      bar_x_measure  = input$bar_x_measure,
      bar_y_measure  = input$bar_y_measure,
      bar_biomass_coarse = input$bar_biomass_coarse,
      bar_x_group = input$bar_x_group,
      nmds         = NULL,
      nmds_file    = input$nmds_file,
      nmds_x       = input$nmds_x,
      nmds_y       = input$nmds_y,
      color_by     = input$color_by,
      show_points  = input$violin_points,
      violin_y_measure = input$violin_y_measure,
      violin_x_group = input$violin_x_group,
      facet_x      = input$facet_x,
      facet_y      = input$facet_y,
      facet_values = list(x=input$facet_values_x,
                          y=input$facet_values_y)
    )
    df   <- clean_data()
    
    if (params$color_by=="Crust"){params$color_by<-"Biocrust_Type_Coarse"}
    if (input$plot_type == "nmds") {
      validate(need(params$nmds_x != params$nmds_y, "Choose different NMDS axes for X and Y."))
      
      
      if (input$nmds_source == "load") {
        print("LOADING NMDS")
        params$nmds <- readRDS(paste0(NMDS_PATH, input$nmds_file))
        nmds_result(params$nmds) 
      } else {
        print("COMPUTING NMDS")
        params$nmds <- compute_nmds(df$agg_dat$out, df$meta, 
                                    params$nmds_x,params$nmds_y, params$color_by)
        nmds_result(params$nmds) 
      }
      
    }

    make_exploration_plot(input$plot_type, params, data=df)
  }, ignoreNULL = FALSE)
  
  output$explore_plot <- renderPlot(explore_plot(), res = 96)
  
  ########
  ## Tab 3: Data Quality Control
  
  qc <- eventReactive(input$refresh_qc, {
    validate(need(input$refresh_qc > 0, "Select samples, then click Refresh."))
    validate(need(input$refresh_digest > 0, "Load data in Data Digestion first."))
    validate(need(length(input$qc_ids) > 0, "Select at least one sample."))
    list(ids = input$qc_ids, data = digested())
  }, ignoreNULL = FALSE)
  
  observeEvent(input$qc_paste_apply, {
    meta <- if (input$refresh_digest > 0) digested()$metadata else NULL
    csvdat <- if (input$refresh_digest > 0) digested()$csvdat else NULL
    if (is.null(meta) || !ID_COL %in% names(meta)) {
      showNotification("Load metadata in Data Digestion before selecting IDs.",
                       type = "warning")
      return()
    }
    
    pasted <- unlist(strsplit(trimws(input$qc_paste), "[,;\\n\\t]+", perl = TRUE))
    pasted <- unique(pasted[nzchar(pasted)])
    if (length(pasted) == 0) {
      showNotification("Paste at least one sample ID.", type = "warning")
      return()
    }
    
    available <- unique(c(as.character(meta[[ID_COL]]),  as.character(csvdat[[ID_COL]])) )
    found     <- intersect(pasted, available)
    missing   <- setdiff(pasted, available)
    
    updatePickerInput(session, "qc_ids", selected = found)
    
    msg <- sprintf("Selected %d of %d pasted IDs.", length(found), length(pasted))
    if (length(missing)) {
      msg <- paste0(msg, " Not found: ", paste(head(missing, 10), collapse = ", "),
                    if (length(missing) > 10) sprintf(" and %d more", length(missing) - 10))
    }
    showNotification(msg, type = if (length(missing)) "warning" else "message",
                     duration = 8)
  })
  
  output$qc_table_meta <- renderDT({
    q <- qc()
    validate(need(!is.null(q$data$metadata), "No metadata loaded."))
    scroll_table(qc_table_metadata(q$data$metadata, q$ids))
  })
  
  output$qc_table_data <- renderDT({
    q <- qc()
    csv <- q$data$csv_data
    validate(need(!is.null(csv), "No CSV data loaded."))
    validate(need(ID_COL %in% names(csv),
                  paste("The CSV data has no", ID_COL, "column.")))
    scroll_table(qc_table_data(csv, q$ids))
  })
}

shinyApp(ui, server)
