library(wham)
library(tidyverse)

base <- readRDS("C:/Users/TURCOTTEFR/Desktop/wham-fr/base_north.RDS")
base <- readRDS("C:/gccode/yellowtail-plan/pop_models/wham_2fleet/base.RDS")

source("wham_plots_tables_fr.R")

override_wham_fn <- function(name, fn) {
  ns <- asNamespace("wham")
  unlockBinding(name, ns)
  assign(name, fn, envir = ns)
  lockBinding(name, ns)
}

wham_plot_fns <- c(
  # Core plots
  "plot.ecov",
  "plot.osa.residuals",
  "plot.ecov.diagnostic",
  "plot.all.stdresids.fn",
  "plot.ll.table.fn",
  "fit.summary.text.plot.fn",
  
  # Diagnostics / residuals
  "plot.catch.age.comp.resids",
  "plot.index.age.comp.resids",
  "residual.bubbleplot.fn",
  "pearson.fn",
  
  # Catch / index panels
  "plot.catch.4.panel",
  "plot.index.4.panel",
  "plot.NAA.4.panel",
  
  # Age comps
  "plot.catch.age.comp",
  "plot.index.age.comp",
  
  # Selectivity
  "plot.sel.blocks",
  "plot.fleet.sel.blocks",
  "plot.index.sel.blocks",
  
  # Population / dynamics
  "plot.SSB.F.trend",
  "plot.SSB.AA",
  "plot.NAA",
  "plot.recr.ssb.yr",
  "plot.SARC.R.SSB",
  
  # Fishing + mortality
  "plot.fleet.F",
  "plot.M",
  
  # CV + misc
  "plot.cv",
  
  # Input/data plots
  "plot.catch.by.fleet",
  "plot.catch.age.comp.bubbles",
  "plot.scaled.index.input",
  "plot.index.age.comp.bubbles",
  "plot.waa",
  "plot.maturity",
  
  # Reference points
  "plot.SPR.table",
  "plot.annual.SPR.targets",
  "plot.SR.pred.line",
  "plot.FXSPR.annual",
  "plot.MSY.annual",
  "plot.yield.curves",
  
  # Retrospective
  "plot.retro",
  
  # Consistency + misc diagnostics
  "plot_catch_at_age_consistency",
  "plot_index_at_age_consistency",
  "plot_catch_curves_for_catch",
  "plot_catch_curves_for_index",
  
  # Tiles / extra plots
  "plot.tile.age.year",
  
  # q and priors
  "plot_q_prior_post",
  "plot_q",
  "plot_mu"
)


# override all functions
for (fn in wham_plot_fns) {
  if (exists(fn, envir = .GlobalEnv)) {
    override_wham_fn(fn, get(fn))
  }
}

plot_wham_output(mod=base, 
                 out.type='html',
                 dir.main = "K:/Data Analysis/Model/Fall/2025/wham/figures/FR/south",
                 plot.opts = list(browse = F,
                                  ages.lab = c("2", "3", "4", "5", "6", "7", "8", "9", "10","11+")))

#naa tile plot

rec_age = 1

mods = list(base)
  years = mods[[1]]$years_full[-1]
  n_years = length(years)
  n_ages = mods[[1]]$env$data$n_ages
  ages <- rec_age:(rec_age+n_ages-1)
  
  
  df.NAA <- data.frame(matrix(NA, nrow=0, ncol=n_ages+2))
  colnames(df.NAA) <- c(paste0("Age_",1:n_ages),"Year", "Model")
  
  for(i in 1:length(mods)){
    tmp = data.frame(mods[[i]]$rep$NAA_devs[1,1,2:(n_years+1),])
    tmp$Year <- years
    colnames(tmp) <- c(paste0("Age_",ages),"Year")
    tmp$Model = names(mods)[i]
    df.NAA <- rbind(df.NAA, tmp)
  }
  
  #write.csv(df.NAA, file=file.path(plot.dir, paste0(save.name,"_NAA_RE.csv")))
  
  df.plot <- df.NAA %>% tidyr::pivot_longer(-c(Year),
                                            names_to = "Age",
                                            names_prefix = "Age_",
                                            names_transform = list(Age = as.integer),
                                            values_to = "NAA_re")
  
  
  png("plots_png/results/noRecr_NAA_RE.png", width = 8, height = 8.5, res = 200, units='in')
  print(ggplot(df.plot[df.plot$Age>rec_age,], ggplot2::aes(x=Year, y=Age)) +
          geom_tile(aes(fill=NAA_re)) +
          scale_x_continuous(expand=c(0,0)) +
          scale_y_continuous(expand=c(0,0), breaks=ages) +
          theme_bw() +
          xlab("Année")+
          scale_fill_gradient2(name = "", low = scales::muted("blue"), mid = "white", high = scales::muted("red"))   )
  
  dev.off()




