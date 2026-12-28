# ==============================================================================
# Data Ingestion: Crust physical characteristics
#
# Every tab uses a sidebar layout, and nothing is computed until that tab's
# Refresh button is clicked.
#
# Anything marked  ##>>> REPLACE  is a placeholder for contingent code that likely
# needs to be modified when adapting to a local system
# ==============================================================================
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
library(patchwork)
library(gt)
library(colorspace)

###########
# CONFIG

WDIR <<- "."
#setwd(WDIR)
ID_COL <<- "SampleID"

##>>> REPLACE: where raw / aggregated output lives
RAW_ROUGH_PATH <<- "data/NRCS_BSD_SurfaceRoughnessData.xlsx"
AGG_ROUGH_PATH <<-  "data/surface_roughness_stats.csv"
RAW_STAB_PATH <<- "data/NRCS_BSD_AgreggateStabilityData2.xlsx"
AGG_STAB_PATH <<-  "data/stability_fracstable.csv"


# plot types for the Exploration tab. Names are the labels under each button;
# values are the IDs used in the server code; icons live in www/icons/.
PLOT_TYPES <<- list(
  rough_box      = list(label = "Roughness Boxplot",      icon = "boxplot.svg"),
  rough_table = list(label = "Roughness Tables", icon = "distribution.svg"),
  stab_box      = list(label = "Stability Boxplot",      icon = "scatter.svg"),
  stab_table      = list(label = "Stability Tables",      icon = "heatmap.svg")
)
FACET_VARS <- c("Crust Coarse"="Biocrust_Type_Coarse",
                "Crust Fine"="Biocrust_Type_Fine",
                "Substrate"="Substrate", "Desert"="Desert") 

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
desert_pal <<- c(Chihuahua="#A479A5", Mojave="#7CB1C0",Sonora="#EE953C")
substrate_pal <<- c(Granite='#65D1FD',Gypsum="#F8C900")

##############
# Import functions  

import_raw_rough <- function(xlsx_path){
  tdat <- read_xlsx(xlsx_path, sheet='surface roughness') %>% 
    filter(!is.na(Date)) %>%  #filter empty rows at bottom
    mutate(RI_CL1 = CL1L1 / CL1L2, #calculate various metrics for each measurement
               RI_CL2 = CL2L1 / CL2L2,
               RI_CL3 = CL3L1 / CL3L2,
               RI_CL4 = CL4L1 / CL4L2,
               NRI_CL1 = 1 - (CL1L2 / CL1L1),
               NRI_CL2 = 1 - (CL2L2 / CL2L1),
               NRI_CL3 = 1 - (CL3L2 / CL3L1),
               NRI_CL4 = 1 - (CL4L2 / CL4L1),
               PNRI_CL1 = 100*(CL1L1 - CL1L2)/CL1L1  ,
               PNRI_CL2 = 100*(CL2L1 - CL2L2)/CL2L1  ,
               PNRI_CL3 = 100*(CL3L1 - CL3L2)/CL3L1  ,
               PNRI_CL4 = 100*(CL4L1 - CL4L2)/CL4L1  ) %>% 
    group_by(SampleID) %>% #calculate sample-level stats 
    mutate(RI_Mean = mean(c(RI_CL1, RI_CL2, RI_CL3, RI_CL4), na.rm = T),
           RI_SD = sd(c(RI_CL1, RI_CL2, RI_CL3, RI_CL4), na.rm = T),
           NRI_Mean = mean(c(NRI_CL1, NRI_CL2, NRI_CL3, NRI_CL4), na.rm = T),
           NRI_SD = sd(c(NRI_CL1, NRI_CL2, NRI_CL3, NRI_CL4), na.rm = T),
           PNRI_Mean = mean(c(PNRI_CL1, PNRI_CL2, PNRI_CL3, PNRI_CL4), na.rm = T),
           PNRI_SD = sd(c(PNRI_CL1, PNRI_CL2, PNRI_CL3, PNRI_CL4), na.rm = T)) %>% 
    mutate(RI_SE = RI_SD / 2, #sqrt(N), where N is 4 measurements (CL1-4)
           NRI_SE = NRI_SD / 2,
           PNRI_SE = PNRI_SD / 2) 
  tdat
}

import_agg_rough <- function(csv_path){
  tdat <- read_csv(csv_path)
  tdat
}

import_agg_stab <- function(csv_path){ #yes I know these functions are identical
  tdat <- read_csv(csv_path)
  tdat
}

import_raw_stab <- function(xlsx_path){
  tdat <- read_xlsx(xlsx_path, sheet='agg stability') %>% 
    filter(!is.na(Staff_Name_Data_Entry)) #filter empty rows at bottom:421 rows removed
  colnames(tdat)[10:15] <- c("T1_Label","T1_empty_W", "T1_full_W", "T2_Label","T2_empty_W", "T2_full_W")  
  #columns MUST STAY CONSISTENT in ORDER and NAME (except 10-15 which are renamed above)
  tdat <- tdat %>% 
    mutate(W_T1 = T1_full_W - T1_empty_W,
           W_T2 = T2_full_W - T2_empty_W - 0.2) %>% 
    mutate(FracStable = W_T2 / (W_T1 + W_T2))
  print("import_raw_stab")
  
  tdat
}


# Metric import functions  ##>>> REPLACE with contingent checks 
# Each returns list(pass = TRUE/FALSE, text = "...").
# pass = TRUE shows green, pass = FALSE shows red.

metric_rough_raw <- function(tdat){
  if (is.null(tdat)) {
    return(list(pass = FALSE, text = "Raw Roughness Data: no .xlsx file loaded"))
  }
  has_id <- ID_COL %in% names(tdat)
  wneg <- (tdat %>% filter(RI_Mean<1) %>% nrow())==0 #check no RI below 1
  itmp <- tdat %>% filter(RI_Mean<1) 
  list(
    pass = has_id&&wneg,
    text = if (has_id) {
      if (wneg) {
        sprintf("Raw Data: %d samples loaded", nrow(tdat))
      } else {
        sprintf("Raw Data: %d samples loaded but %d samples had <1 roughness index (RI). Samples: ", 
                nrow(tdat),nrow(itmp),
                paste(itmp[[ID_COL]], sep=';', collapse=';'))
      }
    } else {
      if (wneg){
        sprintf("Raw Data: column %s not found", ID_COL)
      } else {
        sprintf("Raw Data: column %s not found and %d samples had <1 roughness index (RI). Samples: ", 
                ID_COL,nrow(itmp),
                paste(itmp[[ID_COL]], sep=';', collapse=';'))
      }
      
    }
  )
}

metric_rough_agg <- function(tdat){
  if (is.null(tdat)) {
    return(list(pass = FALSE, text = "Agg Roughness Data: no .xlsx file loaded"))
  }
  has_id <- ID_COL %in% names(tdat)
  wneg <- (tdat %>% filter(RI_Mean<1) %>% nrow())==0 #check no RI below 1
  itmp <- tdat %>% filter(RI_Mean<1) 
  list(
    pass = has_id&&wneg,
    text = if (has_id) {
      if (wneg) {
        sprintf("Agg Roughness Data: %d samples loaded", nrow(tdat))
      } else {
        sprintf("Agg Roughness Data: %d samples loaded but %d samples had <1 roughness index (RI). Samples: ", 
                nrow(tdat),nrow(itmp),
                paste(itmp[[ID_COL]], sep=';', collapse=';'))
      }
    } else {
      if (wneg){
        sprintf("Agg Roughness Data: column %s not found", ID_COL)
      } else {
        sprintf("Agg Roughness Data: column %s not found and %d samples had <1 roughness index (RI). Samples: ", 
                ID_COL,nrow(itmp),
                paste(itmp[[ID_COL]], sep=';', collapse=';'))
      }
      
    }
  )
}

metric_rough_qc <- function(traw, tagg){
  ndiff1 <- length(setdiff(traw[[ID_COL]],tagg[[ID_COL]]))
  ndiff2 <- length(setdiff(tagg[[ID_COL]],traw[[ID_COL]]))
  usamp <- union(setdiff(traw[[ID_COL]],tagg[[ID_COL]]),setdiff(tagg[[ID_COL]],traw[[ID_COL]]))
  if (ndiff1>0 && ndiff2>0){
    list(text = paste0("Warning! ", ndiff1+ndiff2, " sample IDs DO NOT MATCH between raw and agg roughness | ",
                       paste(usamp, collapse=';')),
         pass=F)
  } else if (ndiff1>0){
    list(text = paste0("Warning! ", ndiff1, " samples found in raw roughness data but NOT agg roughness data | ",
                       paste(usamp, collapse=';')),
         pass=F)
  } else if (ndiff2>0){
    list(text = paste0("Warning! ", ndiff2, " samples found in agg roughness data but NOT raw roughness data | ",
                       paste(usamp, collapse=';')),
         pass=F)
  } else {
    list(text = "All samples match (Raw <-> Agg Roughness)",
         pass = T)
  }
}


metric_stab_raw <- function(tdat){
  if (is.null(tdat)) {
    return(list(pass = FALSE, text = "Raw Stability Data: no .xlsx file loaded"))
  }
  has_id <- ID_COL %in% names(tdat)
  print("metric_stab_raw")
  print(colnames(tdat))
  itmp <- tdat %>% filter((W_T1<0) | (W_T2<0)) 
  nw1 <- tdat %>% filter(W_T1<0) %>% nrow()
  nw2 <- tdat %>% filter(W_T2<0) %>% nrow()
  w1neg <- nw1==0 #check no weight < 0
  w2neg <-  nw2==0
  
  list(
    pass = has_id&&w1neg&&w2neg,
    text = if (has_id) {
      if (w1neg&&w2neg) {
        sprintf("Raw Stability Data: %d samples loaded", nrow(tdat))
      } else {
        sprintf("Raw Stability Data: %d samples loaded but %d and %d samples had negative weights in T1 and T2 respectively. Samples: %s", 
                nrow(tdat),nw1,nw2,
                paste(itmp[[ID_COL]], sep=';', collapse=';'))
      }
    } else {
      if (w1neg&&w2neg){
        sprintf("Raw Stability Data: column %s not found", ID_COL)
      } else {
        sprintf("Raw Stability Data: column %s not found and also, %d and %d samples had negative weights in T1 and T2 respectively. Samples: %s", 
                nrow(tdat),nw1,nw2,
                paste(itmp[[ID_COL]], sep=';', collapse=';'))
      }
      
    }
  )
}

metric_stab_agg <- function(tdat){
  if (is.null(tdat)) {
    return(list(pass = FALSE, text = "Agg Data: no .xlsx file loaded"))
  }
  has_id <- ID_COL %in% names(tdat)
  
  itmp <- tdat %>% filter((W_T1<0)|(W_T2<0)) 
  nw1 <- tdat %>% filter(W_T1<0) %>% nrow()
  nw2 <- tdat %>% filter(W_T2<0) %>% nrow()
  w1neg <- nw1==0 #check no weight < 0
  w2neg <-  nw2==0
  
  list(
    pass = has_id&&w1neg&&w2neg,
    text = if (has_id) {
      if (w1neg&&w2neg) {
        sprintf("Agg Stability Data: %d samples loaded", nrow(tdat))
      } else {
        sprintf("Agg Stability Data: %d samples loaded but %d and %d samples had negative weights in T1 and T2 respectively. Samples: %s", 
                nrow(tdat),nw1,nw2,
                paste(itmp[[ID_COL]], sep=';', collapse=';'))
      }
    } else {
      if (w1neg&&w2neg){
        sprintf("Agg Stability Data: column %s not found", ID_COL)
      } else {
        sprintf("Agg Stability Data: column %s not found and also, %d and %d samples had negative weights in T1 and T2 respectively. Samples: %s", 
                nrow(tdat),nw1,nw2,
                paste(itmp[[ID_COL]], sep=';', collapse=';'))
      }
      
    }
  )
}

metric_stab_qc <- function(traw, tagg){
  ndiff1 <- length(setdiff(traw[[ID_COL]],tagg[[ID_COL]]))
  ndiff2 <- length(setdiff(tagg[[ID_COL]],traw[[ID_COL]]))
  usamp <- union(setdiff(traw[[ID_COL]],tagg[[ID_COL]]),setdiff(tagg[[ID_COL]],traw[[ID_COL]]))
  if (ndiff1>0 && ndiff2>0){
    list(text = paste0("Warning! ", ndiff1+ndiff2, " sample IDs DO NOT MATCH between raw and agg stability | ",
                       paste(usamp, collapse=';')),
         pass=F)
  } else if (ndiff1>0){
    list(text = paste0("Warning! ", ndiff1, " samples found in raw stability data but NOT agg stability data | ",
                       paste(usamp, collapse=';')),
         pass=F)
  } else if (ndiff2>0){
    list(text = paste0("Warning! ", ndiff2, " samples found in agg stability data but NOT raw stability data | ",
                       paste(usamp, collapse=';')),
         pass=F)
  } else {
    list(text = "All samples match (Raw <-> Agg Stability)",
         pass = T)
  }
}

metric_stab_rough_qc <- function(stab, rough){
  samp_diff1 <- setdiff(stab[[ID_COL]],rough[[ID_COL]])
  samp_diff2 <- setdiff(rough[[ID_COL]],stab[[ID_COL]])
  site_diff1 <- setdiff(stab[["Site"]],rough[["Site"]])
  site_diff2 <- setdiff(rough[["Site"]],stab[["Site"]])
  
  pass_samp = length(union(samp_diff1,samp_diff2))==0
  pass_site = length(union(site_diff1,site_diff2))==0
  
  if (pass_samp && pass_site){
    list(
      pass=T,
      text = "Samples and Sites match between Stability and Roughness data"
    )
  } else if ((!pass_samp)&&(!pass_site)){
    list(
      pass=F, 
      text = sprintf("%d Samples differ between Stability and Roughness data. 
                            %d Sites differ between Stability and Roughness data. ||
                            Samples Flagged: %s  ||  
                            Sites Flagged: %s",
                     length(union(samp_diff1, samp_diff2)), 
                     length(union(site_diff1, site_diff2)),
                     paste(union(samp_diff1, samp_diff2), collapse = ';'),
                     paste(union(site_diff1, site_diff2), collapse = ';'))
    )
  } else if (!pass_samp){
    list(
      pass=F, 
      text = sprintf("%d Samples differ between Stability and Roughness data. || 
                            Samples Flagged: %s",
                     length(union(samp_diff1, samp_diff2)), 
                     paste(union(samp_diff1, samp_diff2), collapse = ';'))
    )
  } else if (!pass_site){
    list(
      pass=F, 
      text = sprintf("%d Sites differ between Stability and Roughness data. || 
                            Sites Flagged: %s",
                     length(union(site_diff1, site_diff2)), 
                     paste(union(site_diff1, site_diff2), collapse = ';'))
    )
  }
  
}


## Plot functions  ##>>> REPLACE 
# Must return a ggplot or patchwork object
make_exploration_plot <- function(plot_type, params, data=NULL) {

  print(plot_type)
  plots <- switch(
    plot_type,
    stab_box =  plot_stab_box(data, params),
    stab_table = plot_stab_table(data, params),
    rough_table =  plot_rough_table(data, params),
    rough_box =  plot_rough_box(data, params),
    stop("Unknown plot type: ", plot_type)
  )
  
}

plot_stab_table <- function(idat, params){
  print("stab_table")
  gvar <- params$stab_tbl_group
  

  if (gvar=="Crust"){
    print("crust coarse")
    
    coarse_sum <- idat %>% group_by(BiocrustCoarse) %>%
      summarise( Biocrust_Type= ' ',
                 N = n(), FracStable_Mean = mean(FracStable, na.rm = TRUE), 
                 FracStable_Median = median(FracStable, na.rm = TRUE),
                 FracStable_SD = sd(FracStable, na.rm = TRUE), 
                 FracStable_SE = sd(FracStable, na.rm=T)/n(), 
                 FracStable_Min = min(FracStable, na.rm = T),
                 FracStable_Max = max(FracStable, na.rm = T), .groups = "drop"
      ) %>% 
      mutate(hex = crust_pal_fine[BiocrustCoarse])
    
    fine_sum <- idat %>% group_by(BiocrustCoarse,Biocrust_Type)  %>%
      summarise( 
        N = n(), FracStable_Mean = mean(FracStable, na.rm = TRUE), 
        FracStable_Median = median(FracStable, na.rm = TRUE),
        FracStable_SD = sd(FracStable, na.rm = TRUE), 
        FracStable_SE = sd(FracStable, na.rm=T)/n(), 
        FracStable_Min = min(FracStable, na.rm = T),
        FracStable_Max = max(FracStable, na.rm = T),  .groups = "drop"
      )%>% 
      mutate(hex = lighten(crust_pal_fine[BiocrustCoarse], amount=0.5, method="relative", fixup = T))
    
    
    out <- bind_rows(coarse_sum, fine_sum) %>% 
      mutate(FracStable_CI = paste0(round(FracStable_Mean,3), " ± ", round(FracStable_SE, 3)) ) %>% 
      relocate(Biocrust_Coarse = BiocrustCoarse, Biocrust_Fine = Biocrust_Type, FracStable_CI) %>% 
      arrange(Biocrust_Coarse)
    
    out <- out %>% 
      gt() %>% 
      tab_options(
        table.font.names = "Times New Roman",
        table.font.size = px(16),
        table.border.top.style = "none",
        column_labels.border.top.style = "solid",
        column_labels.border.top.width = px(2),
        column_labels.border.top.color = "black",
        column_labels.border.bottom.style = "solid",
        column_labels.border.bottom.width = px(1),
        column_labels.border.bottom.color = "black",
        table_body.border.bottom.style = "solid",
        table_body.border.bottom.width = px(2),
        table_body.border.bottom.color = "black",
        table.border.bottom.style = "none",
        row.striping.background_color = "transparent"
      ) %>% 
      tab_style(
        style = list(cell_fill(color = "grey90"),
                     cell_text(align = "center")),
        locations = cells_column_labels(columns = everything()) 
      ) %>% 
      tab_style(
        style = list(
          cell_fill(color = "black"),
          cell_text(color = "white", weight = "bold")
        ),
        locations = cells_column_labels(columns = all_of(c("Biocrust_Fine","Biocrust_Coarse")) )
      ) %>% 
      tab_style(
        style = list(
          cell_text(color = "grey10", weight = "bold")
        ),
        locations = cells_column_labels(columns = -all_of(c("Biocrust_Fine","Biocrust_Coarse")) )
      ) %>% 
      tab_style(
        style = list(
          cell_fill(color = from_column('hex')),
          cell_text(color = "black", weight = "bold")
        ),
        locations = cells_body(columns = everything())
      ) %>% 
      tab_style(
        style = list(
          cell_text(color = "black", weight='lighter')
        ),
        locations = cells_body(rows = Biocrust_Fine != ' ',
                               columns = -all_of(c("Biocrust_Fine","Biocrust_Coarse")) )
      ) %>% 
      tab_style(
        style = list(
          cell_text(color = from_column('hex'), weight='lighter')
        ),
        locations = cells_body(rows = Biocrust_Fine != ' ', 
                               columns = "Biocrust_Coarse")
      ) %>% cols_hide(columns = 'hex')
  } else if (gvar=="Desert+Substrate") {
    
    print("Desert+Substrate")
    
    cols_to_highlight <- c( "FracStable_CI")
    ddat <-  idat %>% ungroup() %>% 
      group_by(Desert) %>% 
      summarise( Substrate= ' ',
                 N = n(), FracStable_Mean = mean(FracStable, na.rm = TRUE), 
                 FracStable_Median = median(FracStable, na.rm = TRUE),
                 FracStable_SD = sd(FracStable, na.rm = TRUE), 
                 FracStable_SE = sd(FracStable, na.rm=T)/n(), 
                 FracStable_Min = min(FracStable, na.rm = T),
                 FracStable_Max = max(FracStable, na.rm = T), .groups = "drop"
      ) %>% 
      mutate(hex = desert_pal[Desert])
      
    
    sdat <-  idat %>% ungroup() %>% 
      group_by(Desert,Substrate) %>% 
      summarise( N = n(), FracStable_Mean = mean(FracStable, na.rm = TRUE), 
                 FracStable_Median = median(FracStable, na.rm = TRUE),
                 FracStable_SD = sd(FracStable, na.rm = TRUE), 
                 FracStable_SE = sd(FracStable, na.rm=T)/n(), 
                 FracStable_Min = min(FracStable, na.rm = T),
                 FracStable_Max = max(FracStable, na.rm = T), .groups = "drop"
      ) %>% 
      mutate(hex = lighten(substrate_pal[Substrate], amount=0.5, method='relative', fixup = T) )
    
    gdat <- bind_rows(ddat, sdat) %>% arrange(Desert)
    out <- gdat %>% 
      gt() %>% 
      tab_options(
        table.font.names = "Times New Roman",
        table.font.size = px(18),
        table.border.top.style = "none",
        column_labels.border.top.style = "solid",
        column_labels.border.top.width = px(2),
        column_labels.border.top.color = "black",
        column_labels.border.bottom.style = "solid",
        column_labels.border.bottom.width = px(1),
        column_labels.border.bottom.color = "black",
        table_body.border.bottom.style = "solid",
        table_body.border.bottom.width = px(2),
        table_body.border.bottom.color = "black",
        table.border.bottom.style = "none",
        row.striping.background_color = "transparent"
      ) %>% 
      tab_style(
        style = list(
          cell_fill(color = "white"),
          cell_text(color = 'black', weight = "bold",align='center')
        ),
        locations = cells_column_labels(everything())
      )%>% 
      tab_style(
        style = list(
          cell_fill(color = from_column('hex')),
          cell_text(color = "black", weight = "bold")
        ),
        locations = cells_body(columns = everything())
      ) %>% 
      cols_hide(columns = 'hex') %>% 
      tab_style( 
        style = list(
          cell_text(color = "black", weight='lighter')
        ),
        locations = cells_body(rows = Substrate != ' ',
                               columns = -all_of(c("Desert","Substrate")) )
      ) %>% 
      tab_style( 
        style = list(
          cell_text(color='white',weight = "bold",align = "center"),
          cell_fill(color = 'black')
        ),
        locations = cells_column_labels(columns = all_of(c("Desert","Substrate")) )
      ) %>% 
      tab_style(
        style = list(
          cell_text(color = from_column('hex'))
        ),
        locations = cells_body(rows = Substrate != ' ',
                               columns = "Desert")
      )
    
  } else if (gvar=="Desert+Site") {
    print("Desert+Site")
    
    cols_to_highlight <- c( "RI_CI", "NRI_CI", "PNRI_CI")
    ddat <-  idat %>% ungroup() %>% 
      group_by(Desert) %>% 
      summarise( Substrate= ' ', Site = " ",
                 N = n(), FracStable_Mean = mean(FracStable, na.rm = TRUE), 
                 FracStable_Median = median(FracStable, na.rm = TRUE),
                 FracStable_SD = sd(FracStable, na.rm = TRUE), 
                 FracStable_SE = sd(FracStable, na.rm=T)/n(), 
                 FracStable_Min = min(FracStable, na.rm = T),
                 FracStable_Max = max(FracStable, na.rm = T), .groups = "drop"
      ) %>% 
      mutate(hex = desert_pal[Desert])
    
    sdat <-  idat %>% ungroup() %>% 
      group_by(Desert,Substrate,Site) %>% 
      summarise( N = n(), FracStable_Mean = mean(FracStable, na.rm = TRUE), 
                 FracStable_Median = median(FracStable, na.rm = TRUE),
                 FracStable_SD = sd(FracStable, na.rm = TRUE), 
                 FracStable_SE = sd(FracStable, na.rm=T)/n(), 
                 FracStable_Min = min(FracStable, na.rm = T),
                 FracStable_Max = max(FracStable, na.rm = T), .groups = "drop"
      ) %>% 
      mutate(hex = lighten(substrate_pal[Substrate], amount=0.5, method='relative', fixup = T) )
    
    gdat <- bind_rows(ddat, sdat) %>% arrange(Desert) %>% 
      mutate(hex = case_when(Substrate!=" "~lighten(hex, amount = evenodd(row_number())*0.3),
                             .default = hex))
    out <- gdat %>% 
      relocate(Desert, Site) %>% 
      gt() %>% 
      tab_options(
        table.font.names = "Times New Roman",
        table.font.size = px(16),
        table.border.top.style = "none",
        column_labels.border.top.style = "solid",
        column_labels.border.top.width = px(2),
        column_labels.border.top.color = "black",
        column_labels.border.bottom.style = "solid",
        column_labels.border.bottom.width = px(1),
        column_labels.border.bottom.color = "black",
        table_body.border.bottom.style = "solid",
        table_body.border.bottom.width = px(2),
        table_body.border.bottom.color = "black",
        table.border.bottom.style = "none",
        row.striping.background_color = "transparent"
      ) %>% 
      tab_style(
        style = list(
          cell_fill(color = "white"),
          cell_text(color = 'black', weight = "bold",align='center')
        ),
        locations = cells_column_labels(everything())
      )%>% 
      tab_style(
        style = list(
          cell_fill(color = from_column('hex')),
          cell_text(color = "black", weight = "bold")
        ),
        locations = cells_body(columns = everything())
      ) %>% 
      tab_style( 
        style = list(
          cell_text(color = "black", weight='lighter')
        ),
        locations = cells_body(rows = Substrate != ' ',
                               columns = -all_of(c("Desert","Site")) )
      ) %>% 
      tab_style( 
        style = list(
          cell_text(color='white',weight = "bold",align = "center"),
          cell_fill(color = 'black')
        ),
        locations = cells_column_labels(columns = all_of(c("Desert","Site")) )
      ) %>% 
      tab_style(
        style = list(
          cell_text(color = from_column('hex'))
        ),
        locations = cells_body(rows = Substrate != ' ',
                               columns = "Desert")
      ) %>% 
      cols_hide(columns = c('hex',"Substrate") )
    
  }    
  out
}

plot_rough_table <- function(idat, params){
  print("rough_table")
  gvar <- params$rough_tbl_group
  
  if (gvar=="Crust"){
    print("crust coarse")

    coarse_summ <-  idat %>% ungroup() %>% 
      group_by(Biocrust_Type_Coarse) %>% 
      summarize(RI_Min = min(RI_Mean), RI_Max = max(RI_Mean),
                RI_Mean = mean(RI_Mean), RI_SD = mean(RI_SD),RI_SE = mean(RI_SE), 
                NRI_Min = min(NRI_Mean), NRI_Max = max(NRI_Mean),
                NRI_Mean = mean(NRI_Mean),NRI_SD = mean(NRI_SD),NRI_SE = mean(NRI_SE),
                PNRI_Min = min(PNRI_Mean), PNRI_Max = max(PNRI_Mean),
                PNRI_Mean = mean(PNRI_Mean),PNRI_SD = mean(PNRI_SD),PNRI_SE = mean(PNRI_SE),
                N=n(), .groups='drop') %>%
      mutate(RI_CI = paste0(round(RI_Mean,3), "±", round(RI_SE, 3)),
             NRI_CI = paste0(round(NRI_Mean,3), "±", round(NRI_SE, 3)),
             PNRI_CI = paste0(round(PNRI_Mean,3), "±", round(PNRI_SE, 3)),
             Biocrust_Coarse = Biocrust_Type_Coarse, Biocrust_Fine = " ")%>% 
      select(- c(Biocrust_Type_Coarse) ) %>% 
      mutate(hex = crust_pal_coarse[Biocrust_Coarse])
    
    
    print("crust fine")
    
    fine_summ <-  idat %>% ungroup() %>% 
      group_by(Biocrust_Type_Coarse,Biocrust_Type_Fine) %>% 
      summarize(RI_Min = min(RI_Mean), RI_Max = max(RI_Mean),
                RI_Mean = mean(RI_Mean), RI_SD = mean(RI_SD),RI_SE = mean(RI_SE), 
                NRI_Min = min(NRI_Mean), NRI_Max = max(NRI_Mean),
                NRI_Mean = mean(NRI_Mean),NRI_SD = mean(NRI_SD),NRI_SE = mean(NRI_SE),
                PNRI_Min = min(PNRI_Mean), PNRI_Max = max(PNRI_Mean),
                PNRI_Mean = mean(PNRI_Mean),PNRI_SD = mean(PNRI_SD),PNRI_SE = mean(PNRI_SE),
                N=n(), .groups='drop') %>% 
      mutate(RI_CI = paste0(round(RI_Mean,3), "±", round(RI_SE, 3)),
             NRI_CI = paste0(round(NRI_Mean,3), "±", round(NRI_SE, 3)),
             PNRI_CI = paste0(round(PNRI_Mean,3), "±", round(PNRI_SE, 3)),
             Biocrust_Fine = Biocrust_Type_Fine,Biocrust_Coarse = Biocrust_Type_Coarse) %>% 
      select(- c(Biocrust_Type_Fine,Biocrust_Type_Coarse ) )%>% 
      mutate(hex = lighten( crust_pal_coarse[Biocrust_Coarse],
                                        amount = 0.5, method = 'relative', fixup = T))
    
    rout <- bind_rows(coarse_summ, fine_summ) %>% 
      relocate(Biocrust_Coarse, Biocrust_Fine) %>% 
      arrange(Biocrust_Coarse)
    cols_to_highlight <- c( "RI_CI", "NRI_CI", "PNRI_CI")
    
    print("output combined")
    
    out <- rout %>% select(Biocrust_Coarse, Biocrust_Fine,
                                  RI_CI, RI_SD, RI_Min, RI_Max, 
                                  NRI_CI, NRI_SD, NRI_Min, NRI_Max, 
                                  PNRI_CI,PNRI_SD, PNRI_Min, PNRI_Max,
                                  N,hex) %>% 
      gt() %>% 
      tab_options(
        table.font.names = "Times New Roman",
        table.font.size = px(16),
        table.border.top.style = "none",
        column_labels.border.top.style = "solid",
        column_labels.border.top.width = px(2),
        column_labels.border.top.color = "black",
        column_labels.border.bottom.style = "solid",
        column_labels.border.bottom.width = px(1),
        column_labels.border.bottom.color = "black",
        table_body.border.bottom.style = "solid",
        table_body.border.bottom.width = px(2),
        table_body.border.bottom.color = "black",
        table.border.bottom.style = "none",
        row.striping.background_color = "transparent"
      ) %>% 
      tab_style(
        style = list(cell_fill(color = "grey90"),
                     cell_text(align = "center")),
        locations = cells_column_labels(columns = everything()) 
      ) %>% 
      tab_style(
        style = list(
          cell_fill(color = "black"),
          cell_text(color = "white", weight = "bold")
        ),
        locations = cells_column_labels(columns = all_of(c("Biocrust_Fine","Biocrust_Coarse")) )
      ) %>% 
      tab_style(
        style = list(
          cell_text(color = "grey10", weight = "bold")
        ),
        locations = cells_column_labels(columns = -all_of(c("Biocrust_Fine","Biocrust_Coarse")) )
      ) %>% 
      tab_style(
        style = list(
          cell_fill(color = from_column('hex')),
          cell_text(color = "black", weight = "bold")
        ),
        locations = cells_body(columns = everything())
      ) %>% 
      tab_style(
        style = list(
          cell_text(color = "black", weight='lighter')
        ),
        locations = cells_body(rows = Biocrust_Fine != ' ',
                               columns = -all_of(c("Biocrust_Fine","Biocrust_Coarse")) )
      ) %>% 
      tab_style(
        style = list(
          cell_text(color = from_column('hex'), weight='lighter')
        ),
        locations = cells_body(rows = Biocrust_Fine != ' ', 
                               columns = "Biocrust_Coarse")
      ) %>% cols_hide(columns = 'hex')
  } else if (gvar=="Desert+Substrate") {
    
    print("Desert+Substrate")
    
    cols_to_highlight <- c( "RI_CI", "NRI_CI", "PNRI_CI")
    ddat <-  idat %>% ungroup() %>% 
      group_by(Desert) %>% 
      summarize(RI_Min = min(RI_Mean), RI_Max = max(RI_Mean),
                RI_Mean = mean(RI_Mean), RI_SD = mean(RI_SD),RI_SE = mean(RI_SE), 
                NRI_Min = min(NRI_Mean), NRI_Max = max(NRI_Mean),
                NRI_Mean = mean(NRI_Mean),NRI_SD = mean(NRI_SD),NRI_SE = mean(NRI_SE),
                PNRI_Min = min(PNRI_Mean), PNRI_Max = max(PNRI_Mean),
                PNRI_Mean = mean(PNRI_Mean),PNRI_SD = mean(PNRI_SD),PNRI_SE = mean(PNRI_SE),
                N=n(), .groups='drop') %>%
      mutate(RI_CI = paste0(round(RI_Mean,3), "±", round(RI_SE, 3)),
             NRI_CI = paste0(round(NRI_Mean,3), "±", round(NRI_SE, 3)),
             PNRI_CI = paste0(round(PNRI_Mean,3), "±", round(PNRI_SE, 3)),
             Substrate = " ", hex = desert_pal[Desert]) 
    
    sdat <-  idat %>% ungroup() %>% 
      group_by(Desert,Substrate) %>% 
      summarize(RI_Min = min(RI_Mean), RI_Max = max(RI_Mean),
                RI_Mean = mean(RI_Mean), RI_SD = mean(RI_SD),RI_SE = mean(RI_SE), 
                NRI_Min = min(NRI_Mean), NRI_Max = max(NRI_Mean),
                NRI_Mean = mean(NRI_Mean),NRI_SD = mean(NRI_SD),NRI_SE = mean(NRI_SE),
                PNRI_Min = min(PNRI_Mean), PNRI_Max = max(PNRI_Mean),
                PNRI_Mean = mean(PNRI_Mean),PNRI_SD = mean(PNRI_SD),PNRI_SE = mean(PNRI_SE),
                N=n(), .groups='drop') %>%
      mutate(RI_CI = paste0(round(RI_Mean,3), "±", round(RI_SE, 3)),
             NRI_CI = paste0(round(NRI_Mean,3), "±", round(NRI_SE, 3)),
             PNRI_CI = paste0(round(PNRI_Mean,3), "±", round(PNRI_SE, 3)),
             hex = lighten(substrate_pal[Substrate], amount = 0.5, method='relative', fixup = T) ) 
    
    gdat <- bind_rows(ddat, sdat) %>% arrange(Desert)
    out <- gdat %>% select(Desert, Substrate,
                           RI_CI, RI_SD, RI_Min, RI_Max, 
                           NRI_CI, NRI_SD, NRI_Min, NRI_Max, 
                           PNRI_CI,PNRI_SD, PNRI_Min, PNRI_Max,
                           N,hex)%>% 
      gt() %>% 
      tab_options(
        table.font.names = "Times New Roman",
        table.font.size = px(18),
        table.border.top.style = "none",
        column_labels.border.top.style = "solid",
        column_labels.border.top.width = px(2),
        column_labels.border.top.color = "black",
        column_labels.border.bottom.style = "solid",
        column_labels.border.bottom.width = px(1),
        column_labels.border.bottom.color = "black",
        table_body.border.bottom.style = "solid",
        table_body.border.bottom.width = px(2),
        table_body.border.bottom.color = "black",
        table.border.bottom.style = "none",
        row.striping.background_color = "transparent"
      ) %>% 
      tab_style(
        style = list(
          cell_fill(color = "white"),
          cell_text(color = 'black', weight = "bold",align='center')
        ),
        locations = cells_column_labels(everything())
      )%>% 
      tab_style(
        style = list(
          cell_fill(color = from_column('hex')),
          cell_text(color = "black", weight = "bold")
        ),
        locations = cells_body(columns = everything())
      ) %>% 
      cols_hide(columns = 'hex') %>% 
      tab_style( 
        style = list(
          cell_text(color = "black", weight='lighter')
        ),
        locations = cells_body(rows = Substrate != ' ',
                               columns = -all_of(c("Desert","Substrate")) )
      ) %>% 
      tab_style( 
        style = list(
          cell_text(color='white',weight = "bold",align = "center"),
          cell_fill(color = 'black')
        ),
        locations = cells_column_labels(columns = all_of(c("Desert","Substrate")) )
      ) %>% 
      tab_style(
        style = list(
          cell_text(color = from_column('hex'))
        ),
        locations = cells_body(rows = Substrate != ' ',
                               columns = "Desert")
      )
      
  } else if (gvar=="Desert+Site") {
    print("Desert+Site")

    cols_to_highlight <- c( "RI_CI", "NRI_CI", "PNRI_CI")
    ddat <-  idat %>% ungroup() %>% 
      group_by(Desert) %>% 
      summarize(RI_Min = min(RI_Mean), RI_Max = max(RI_Mean),
                RI_Mean = mean(RI_Mean), RI_SD = mean(RI_SD),RI_SE = mean(RI_SE), 
                NRI_Min = min(NRI_Mean), NRI_Max = max(NRI_Mean),
                NRI_Mean = mean(NRI_Mean),NRI_SD = mean(NRI_SD),NRI_SE = mean(NRI_SE),
                PNRI_Min = min(PNRI_Mean), PNRI_Max = max(PNRI_Mean),
                PNRI_Mean = mean(PNRI_Mean),PNRI_SD = mean(PNRI_SD),PNRI_SE = mean(PNRI_SE),
                N=n(), .groups='drop') %>%
      mutate(RI_CI = paste0(round(RI_Mean,3), "±", round(RI_SE, 3)),
             NRI_CI = paste0(round(NRI_Mean,3), "±", round(NRI_SE, 3)),
             PNRI_CI = paste0(round(PNRI_Mean,3), "±", round(PNRI_SE, 3)),
             Substrate = " ", Site=" ", hex = desert_pal[Desert]) 
    
    sdat <-  idat %>% ungroup() %>% 
      group_by(Desert,Substrate,Site) %>% 
      summarize(RI_Min = min(RI_Mean), RI_Max = max(RI_Mean),
                RI_Mean = mean(RI_Mean), RI_SD = mean(RI_SD),RI_SE = mean(RI_SE), 
                NRI_Min = min(NRI_Mean), NRI_Max = max(NRI_Mean),
                NRI_Mean = mean(NRI_Mean),NRI_SD = mean(NRI_SD),NRI_SE = mean(NRI_SE),
                PNRI_Min = min(PNRI_Mean), PNRI_Max = max(PNRI_Mean),
                PNRI_Mean = mean(PNRI_Mean),PNRI_SD = mean(PNRI_SD),PNRI_SE = mean(PNRI_SE),
                N=n(), .groups='drop') %>%
      mutate(RI_CI = paste0(round(RI_Mean,3), "±", round(RI_SE, 3)),
             NRI_CI = paste0(round(NRI_Mean,3), "±", round(NRI_SE, 3)),
             PNRI_CI = paste0(round(PNRI_Mean,3), "±", round(PNRI_SE, 3)),
             hex = lighten(substrate_pal[Substrate], amount = 0.5, method='relative', fixup = T) ) 
    
    gdat <- bind_rows(ddat, sdat) %>% arrange(Desert) %>% 
      mutate(hex = case_when(Substrate!=" "~lighten(hex, amount = evenodd(row_number())*0.3),
                             .default = hex))
    out <- gdat %>% select(Desert, Substrate, Site,
                           RI_CI, RI_SD, RI_Min, RI_Max, 
                           NRI_CI, NRI_SD, NRI_Min, NRI_Max, 
                           PNRI_CI,PNRI_SD, PNRI_Min, PNRI_Max,
                           N,hex)%>% 
      gt() %>% 
      tab_options(
        table.font.names = "Times New Roman",
        table.font.size = px(16),
        table.border.top.style = "none",
        column_labels.border.top.style = "solid",
        column_labels.border.top.width = px(2),
        column_labels.border.top.color = "black",
        column_labels.border.bottom.style = "solid",
        column_labels.border.bottom.width = px(1),
        column_labels.border.bottom.color = "black",
        table_body.border.bottom.style = "solid",
        table_body.border.bottom.width = px(2),
        table_body.border.bottom.color = "black",
        table.border.bottom.style = "none",
        row.striping.background_color = "transparent"
      ) %>% 
      tab_style(
        style = list(
          cell_fill(color = "white"),
          cell_text(color = 'black', weight = "bold",align='center')
        ),
        locations = cells_column_labels(everything())
      )%>% 
      tab_style(
        style = list(
          cell_fill(color = from_column('hex')),
          cell_text(color = "black", weight = "bold")
        ),
        locations = cells_body(columns = everything())
      ) %>% 
      tab_style( 
        style = list(
          cell_text(color = "black", weight='lighter')
        ),
        locations = cells_body(rows = Substrate != ' ',
                               columns = -all_of(c("Desert","Site")) )
      ) %>% 
      tab_style( 
        style = list(
          cell_text(color='white',weight = "bold",align = "center"),
          cell_fill(color = 'black')
        ),
        locations = cells_column_labels(columns = all_of(c("Desert","Site")) )
      ) %>% 
      tab_style(
        style = list(
          cell_text(color = from_column('hex'))
        ),
        locations = cells_body(rows = Substrate != ' ',
                               columns = "Desert")
      ) %>% 
    cols_hide(columns = c('hex',"Substrate") )
    
  }    
  out
}

plot_rough_box <- function(idat, params){
  print("inside plot_rough_box")
  
  show_pts <- params$box_points
  imetric <- params$box_metric_choice
  fvar <- params$box_fill
  box_orient <- params$box_orient
  facet_x <- params$facet_x
  facet_y <- params$facet_y
  
  fs <- intersect(c(fvar, facet_x, facet_y), colnames(idat))
  
  #set pal
  fpal <- switch(fvar,
                 "Biocrust_Type_Coarse" = crust_pal_coarse,
                 "Biocrust_Type_Fine" = crust_pal_fine,
                 "Substrate" = substrate_pal,
                 "Desert" = desert_pal)
  

  print(c(imetric,fvar,box_orient,facet_x,facet_y))
  ##BASE GRAPH
  if ((imetric!="All")&&(!is.na(imetric))){#optional filter out metrics, display only one

    if ("Metric" %in% c(fvar, facet_x, facet_y)) {
      return(showNotification("Single Metric Selected: remove Metric from facets",
                       type = "error", duration = NULL))
    }    
    
    igg <- ggplot(idat)+
      geom_boxplot(aes(y=!!sym(paste0(imetric,"_Mean")), x=!!sym(fvar), fill = !!sym(fvar)), outliers = F)+
      scale_fill_manual(values = fpal, name=fvar)+
      xlab("")+ylab("")+ggtitle(paste0("Roughness Index (", imetric, ')'))+
      theme_bw()
    
    if (show_pts=="Yes"){igg <- igg + geom_jitter(aes(y=!!sym(paste0(imetric,"_Mean")), x=!!sym(fvar)),
                                                 height=0, width=0.3,alpha=0.5)}
    
    
    
  } else if (imetric=="All"){#all metrics at once
    print("all metrics")
    
    if (!("Metric" %in% c(fvar, facet_x, facet_y))) {
      return(showNotification("ALL Metrics Selected: add Metric to facets",
                              type = "error", duration = NULL))
    }    
    
    
    #get data into graphable format
    gdat <- idat %>% 
      group_by(!!!syms(fs)) %>% 
      pivot_longer(c(RI_Mean, NRI_Mean, PNRI_Mean), names_to = "Metric", values_to = "Value") 

    igg <- ggplot(gdat)+
      geom_boxplot(aes(y=Value, x=!!sym(fvar), fill = !!sym(fvar)), outliers = F)+
      scale_fill_manual(values = fpal, name=fvar)+
      xlab("")+ylab("")+ggtitle("Roughness Indices")+
      theme_bw()
    
    if (show_pts=="Yes"){igg <- igg + geom_jitter(aes(y=Value, x=!!sym(fvar)),
                                                  height=0, width=0.3,alpha=0.5)}
    
  } else { igg <- NULL}
  
  
  #add optional facet
  if ((nchar(facet_x)>1)&&(nchar(facet_y)>1)){
    igg <- igg+
      facet_grid2(cols=vars(.data[[facet_x]]),rows=vars(.data[[facet_y]]), 
                  scales = 'free', independent = T)
  } else if (nchar(facet_x)>1){
    igg <- igg+
      facet_grid2(cols=vars(.data[[facet_x]]), scales = 'free', independent = T)
  } else if (nchar(facet_y)>1){
    
    print("y facet")
    igg <- igg+
      facet_grid2(rows=vars(.data[[facet_y]]), scales = 'free', independent = T)
  }
  
  #optional flip axes
  if (box_orient=="Horizontal"){igg <- igg + coord_flip()}
  
  #add theme 
  igg <- add_plot_theme(igg)
  
  igg
}

plot_stab_box <- function(data, params){
  print("inside plot_stab_box")
  
  show_pts <- params$stab_box_points
  fvar <- params$stab_box_fill
  box_orient <- params$stab_box_orient
  facet_x <- params$stab_facet_x
  facet_y <- params$stab_facet_y
  gdat <- data %>% mutate(Biocrust_Type_Coarse=BiocrustCoarse,
                          Biocrust_Type_Fine = Biocrust_Type)
  
  fs <- intersect(c(fvar, facet_x, facet_y), colnames(idat))
  
  #set pal
  fpal <- switch(fvar,
                 "Biocrust_Type_Coarse" = crust_pal_fine,
                 "Biocrust_Type_Fine" = crust_pal_fine,
                 "Substrate" = substrate_pal,
                 "Desert" = desert_pal)
  
  
  print(c(fvar,box_orient,facet_x,facet_y))
  ##BASE GRAPH
  igg <- ggplot(gdat)+
    geom_hline(yintercept = 0.5, color='salmon', linetype='dotted', alpha=0.7)+
    geom_boxplot(aes(y=FracStable,x=!!sym(fvar), fill=!!sym(fvar)), outliers = F)+
    scale_fill_manual(values=fpal)+
    scale_y_continuous(limits=c(0,1),expand=c(0,0))+
    theme_bw()
  
  
  #add optional facet
  if ((nchar(facet_x)>1)&&(nchar(facet_y)>1)){
    igg <- igg+
      facet_grid2(cols=vars(.data[[facet_x]]),rows=vars(.data[[facet_y]]), 
                  scales = 'free', independent = T)
  } else if (nchar(facet_x)>1){
    igg <- igg+
      facet_grid2(cols=vars(.data[[facet_x]]), scales = 'free', independent = T)
  } else if (nchar(facet_y)>1){
    
    print("y facet")
    igg <- igg+
      facet_grid2(rows=vars(.data[[facet_y]]), scales = 'free', independent = T)
  }
  
  #optional show points
  if (show_pts=="Yes"){igg <- igg + geom_jitter(aes(y=FracStable,x=!!sym(fvar)),
                                                height=0,width=0.3,alpha=0.5)}
  
  #optional flip axes
  if (box_orient=="Horizontal"){igg <- igg + coord_flip()}
  
  #add theme 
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
  title  = "Crust Physical Characteristics Digestion Pipeline",
  theme  = bs_theme(version = 5, preset = "vapor"),   
  navbar_options = navbar_options(
    bg    = "#1a0933",   # header background
    theme = "dark"       # light text
  ),
  header = tags$head(tags$style(HTML(app_css))),
  
  ####Tab 1: Digestion 
  nav_panel(
    "Ingestion",
    layout_sidebar(
      sidebar = sidebar(
        width = 320,
        tags$script(HTML("
          $(function() {
            $('#support').text(
              'showDirectoryPicker: ' + ('showDirectoryPicker' in window) +
              ' | webkitdirectory: ' + ('webkitdirectory' in document.createElement('input'))
            );
          });
        ")),
        div(id = "support", style = "font-family: monospace; font-size: 16px;"),
        fileInput("rough_raw_file", "Roughness Raw Data (.xlsx)", accept = ".xlsx",
                  placeholder = "Choose Raw File"),
        fileInput("rough_agg_file", "Roughness Aggregated Data (.csv)", accept = ".csv",
                  placeholder = "Choose Agg File"),
        fileInput("stab_raw_file", "Stability Raw Data (.xlsx)", accept = ".xlsx",
                  placeholder = "Choose Raw File"),
        fileInput("stab_agg_file", "Stability Aggregated Data (.csv)", accept = ".csv",
                  placeholder = "Choose Agg File"),
        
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
          "input.plot_type == 'rough_box'",
          selectInput("box_fill", "Fill boxplots by", choices = c(FACET_VARS), selected="Desert"),
          selectInput("facet_x", "Facet columns by", choices = c("None" = " ", "Metric"='Metric', FACET_VARS), selected=" "),
          selectInput("facet_y", "Facet rows by",    choices = c("None" = " ", "Metric"='Metric', FACET_VARS), selected=" "),
          radioButtons("box_metric_choice", "Display Metric (if All, include metric as a facet)",    
                       choices = c("All", "RI","NRI","PNRI"), selected="RI"),
          radioButtons("box_orient", "Orientation of boxplots",    
                       choices = c("Horizontal", "Vertical"), selected="Vertical"),
          radioButtons("box_points", "Overlay Points?",    
                       choices = c("Yes", "No"), selected="No")
        ),
        conditionalPanel(
          "input.plot_type == 'stab_box'",
          selectInput("stab_box_fill", "Fill boxplots by", choices = c(FACET_VARS), selected="Desert"),
          selectInput("stab_facet_x", "Facet columns by", choices = c("None" = " ", FACET_VARS), selected=" "),
          selectInput("stab_facet_y", "Facet rows by",    choices = c("None" = " ", FACET_VARS), selected=" "),
          radioButtons("stab_box_orient", "Orientation of boxplots",    
                       choices = c("Horizontal", "Vertical"), selected="Vertical"),
          radioButtons("stab_box_points", "Overlay Points",    
                       choices = c("Yes", "No"), selected="No")
        ),
        conditionalPanel(
          "input.plot_type == 'rough_table'",
          radioButtons("rough_tbl_group", "Summary Stats Group Variable", 
                       choices = c("Crust","Desert+Substrate",
                                   "Desert+Site"), selected="Crust")
        ),
        conditionalPanel(
          "input.plot_type == 'stab_table'",
          radioButtons("stab_tbl_group", "Summary Stats Group Variable", 
                       choices = c("Crust","Desert+Substrate",
                                   "Desert+Site"), selected="Crust")
        ),
        
        refresh_button("refresh_explore")
      ),
      card(
        full_screen = TRUE,
        min_height = 500, 
        card_header("Plot"),
        
        as_fill_carrier(conditionalPanel(
          "input.plot_type == 'rough_box' | input.plot_type == 'stab_box'",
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
      card(card_header("Metadata"),   DTOutput("qc_table_meta")),
      card(card_header("Sample data"), DTOutput("qc_table_data"))
    )
  )
)

##############
## Server 

server <- function(input, output, session) {
  
  ## Tab 1: Digestion 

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
      rdata <- NULL
      adata <- NULL
      rsdata <- NULL
      asdata <- NULL
      
      if (!is.null(input$rough_raw_file)) {
        incProgress(0.15, detail = "Raw Data (Roughness) Import")
        rdata <- tryCatch(
          import_raw_rough(input$rough_raw_file$datapath),
          error = function(e) {
            showNotification(paste("Raw Data (Roughness) import failed:", conditionMessage(e)),
                             type = "error", duration = NULL)
            NULL
          }
        )
      } else if (nchar(RAW_ROUGH_PATH)>1) {
        incProgress(0.15, detail = "Raw Data (Roughness) Import -- USING DEFAULT FILE")
        rdata <- tryCatch(
          import_raw_rough(RAW_ROUGH_PATH),
          error = function(e) {
            showNotification(paste("Raw Data (Roughness) import failed:", conditionMessage(e)),
                             type = "error", duration = NULL)
            NULL
          }
        )
      }
      
      if (!is.null(input$rough_agg_file)) {
        incProgress(0.15, detail = "Agg Data (Roughness) Import")
        adata <- tryCatch(
          import_agg_rough(input$rough_agg_file$datapath),
          error = function(e) {
            showNotification(paste("Agg Data (Roughness) import failed:", conditionMessage(e)),
                             type = "error", duration = NULL)
            NULL
          }
        )
      } else if (nchar(AGG_ROUGH_PATH)>1) {
        incProgress(0.15, detail = "Agg Data Import (Roughness) -- USING DEFAULT FILE")
        adata <- tryCatch(
          import_agg_rough(AGG_ROUGH_PATH),
          error = function(e) {
            showNotification(paste("Agg Data (Roughness) import failed:", conditionMessage(e)),
                             type = "error", duration = NULL)
            NULL
          }
        )
      }
      
      
      
      if (!is.null(input$stab_raw_file)) {
        incProgress(0.15, detail = "Raw Data (Stability) Import")
        rsdata <- tryCatch(
          import_raw_stab(input$stab_raw_file$datapath),
          error = function(e) {
            showNotification(paste("Raw Data (Stability) import failed:", conditionMessage(e)),
                             type = "error", duration = NULL)
            NULL
          }
        )
      } else if (nchar(RAW_STAB_PATH)>1) {
        print("######1")
        incProgress(0.15, detail = "Raw Data (Stability) Import -- USING DEFAULT FILE")
        rsdata <- tryCatch(
          import_raw_stab(RAW_STAB_PATH),
          error = function(e) {
            showNotification(paste("Raw Data (Stability) import failed:", conditionMessage(e)),
                             type = "error", duration = NULL)
            NULL
          }
        )
      }
      
      if (!is.null(input$stab_agg_file)) {
        incProgress(0.15, detail = "Agg Data (Stability) Import")
        asdata <- tryCatch(
          import_agg_stab(input$stab_agg_file$datapath),
          error = function(e) {
            showNotification(paste("Agg Data (Stability) import failed:", conditionMessage(e)),
                             type = "error", duration = NULL)
            NULL
          }
        )
      } else if (nchar(AGG_STAB_PATH)>1) {
        incProgress(0.15, detail = "Agg Data Import (Stability) -- USING DEFAULT FILE")
        asdata <- tryCatch(
          import_agg_stab(AGG_STAB_PATH),
          error = function(e) {
            showNotification(paste("Agg Data (Stability) import failed:", conditionMessage(e)),
                             type = "error", duration = NULL)
            NULL
          }
        )
      }

      incProgress(0.1, detail = "Imports Complete")
      list(rdata = rdata, adata = adata, rsdata = rsdata, asdata = asdata)
    })
  })
  
  output$digest_metrics <- renderUI({
    if (input$refresh_digest == 0) {
      return(div(class = "metric-empty",
                 "Choose the raw and aggregated data files, then click Refresh."))
    }
    d <- digested()
    
    tagList(
      metric_title("Roughness Import Status"),
      metric_line(metric_rough_raw(d$rdat) ),
      metric_line(metric_rough_agg(d$adat)),
      metric_line(metric_rough_qc(d$rdat, d$adat)),
      br(),br(),
      metric_title("Stability Import Status"),
      metric_line(metric_stab_raw(d$rsdat) ),
      metric_line(metric_stab_agg(d$asdat)),
      metric_line(metric_stab_qc(d$rsdat, d$asdat)),
      br(),br(),
      metric_title("Import Overlap Status"),
      metric_line(metric_stab_rough_qc(d$asdat, d$adat))
    )
  })
  
  
  
  # Fill the QC ID picker whenever new data is digested
  observeEvent(digested(), {
    adata <- digested()$adata
    ids <- if (!is.null(adata) && ID_COL %in% names(adata)) {
      sort(unique(as.character(adata[[ID_COL]])))
    } else {
      character(0)
    }
    updatePickerInput(session, "qc_ids", choices = ids, selected = character(0))
  })
  
  #apply blacklist producing clean_data
  clean_data <- reactive({
    req(!is.null(digested()))
    tmp <- digested()
    iids <- blacklist()
    print('clean_data')
    
    tmp$adata <- tmp$adata %>% filter(!(SampleID %in% iids))
    tmp$rdata <- tmp$rdata %>% filter(!(SampleID %in% iids))
    
    tmp$asdata <- tmp$asdata %>% filter(!(SampleID %in% iids))
    tmp$rsdata <- tmp$rsdata %>% filter(!(SampleID %in% iids))
    
    return(tmp)
  })
  
  ## Tab 2: Exploration 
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
  
  explore_plot <- eventReactive(input$refresh_explore, {
    validate(need(input$refresh_explore > 0,
                  "Choose a plot type and settings, then click Refresh."))
    plot_type <- input$plot_type
    
    #set params
    params <- list(
      box_points = input$box_points,
      box_orient  = input$box_orient,
      box_metric_choice = input$box_metric_choice,
      box_fill    = input$box_fill,
      facet_x     = input$facet_x,
      facet_y     = input$facet_y,
      stab_box_points = input$stab_box_points,
      stab_box_orient  = input$stab_box_orient,
      stab_box_fill    = input$stab_box_fill,
      stab_facet_x     = input$stab_facet_x,
      stab_facet_y     = input$stab_facet_y,
      rough_tbl_group = input$rough_tbl_group,
      stab_tbl_group = input$stab_tbl_group
    )
    
    #choose dataset
    if ( grepl("stab", plot_type) ){ #stability
      idf   <- clean_data()$asdata
    } else { #roughness
      idf   <- clean_data()$adata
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
    validate(need(input$refresh_qc > 0, "Select samples, then click Refresh."))
    validate(need(input$refresh_digest > 0, "Load data in Digestion tab first."))
    validate(need(length(input$qc_ids) > 0, "Select at least one sample."))
    list(ids = input$qc_ids, data = digested())
  }, ignoreNULL = FALSE)
  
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

#run the app
shinyApp(ui, server)