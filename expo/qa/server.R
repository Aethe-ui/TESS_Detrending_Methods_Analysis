# Run from project root: Rscript --vanilla expo/qa/server.R
Sys.setenv(R_USER_CACHE_DIR=tempdir())
source("expo/app.R")
star <- jsonlite::fromJSON(star_json)
stopifnot(identical(star$mask,star_data$real_transit),max(abs(star$t-star_data$time))<1e-8,
          max(abs(star$sap-star_data$sap_norm))<1e-8,max(abs(star$pdc-star_data$pdc_norm))<1e-8)
html <- as.character(htmltools::renderTags(ui)$html)
for(id in names(pages)) stopifnot(grepl(sprintf('data-value="%s"',id),html,fixed=TRUE))
photo <- function(p) stopifnot(startsWith(p$src,"data:image/png;base64,"),nchar(p$src)>2000)
has <- function(v,s) stopifnot(grepl(s,v$html,fixed=TRUE))
shiny::testServer(app,{
  session$setInputs(page="star",lab_region="quiet",lab_duration="3",lab_depth=".003",lab_trial="A0153",
     lab_a="polynomial",lab_b="spline",lab_alg_a="sg",lab_alg_b="polynomial",lab_step=50,
     dash_case="ramp",dash_bmethod="sg",dash_area="overall",dash_bset="eight",dash_est="paired",
     dash_cmethod="polynomial",dash_event="C1",dash_cset="eight",dash_aset="eight",dash_region="all",
     dash_duration="all",dash_depth="all",dash_view="accuracy")
  for(i in seq_along(docs))stopifnot(unname(tools::md5sum(output[[paste0("doc",i)]]))==unname(tools::md5sum(docs[i])))
  has(output$lab_chart,"<svg")
  session$setInputs(page="lab",lab_guess="b",lab_reveal=1)
  has(output$lab_result,"Tie at displayed precision")
  session$setInputs(lab_b="sg")
  has(output$lab_result,"Pick A or B")
  session$setInputs(lab_reveal=2,lab_guess="a")
  has(output$lab_result,"Correct")
  bad <- subset(lab_data()$chk,group=="eight"&status!="ok")$trial_id[1]
  one <- lab_data()$m[lab_data()$m$trial_id==bad,]
  session$setInputs(lab_trial=bad,lab_depth=as.character(one$depth),lab_region=one$region,
                    lab_duration=as.character(one$duration_hours),lab_b="ssa")
  session$setInputs(lab_reveal=3)
  has(output$lab_result,"No paired estimate")
  session$setInputs(page="algorithms")
  for(id in names(lab_names))for(pos in c(1,50,100)){
    session$setInputs(lab_alg_a=id,lab_alg_b=if(id=="sg")"ssa" else "sg",lab_step=pos)
    has(output$lab_left,"<svg");has(output$lab_right,"<svg")
  }
  session$setInputs(page="drift")
  photo(output$dash_bplot);has(output$dash_binfo,"25.4 ppm")
  session$setInputs(dash_area="ramp");has(output$dash_binfo,"148.6 ppm")
  session$setInputs(dash_est="direct",dash_bset="core",dash_case="fast_wave",dash_bmethod="loess")
  photo(output$dash_bplot);has(output$dash_binfo,"Direct")
  session$setInputs(page="events",dash_event="C8",dash_cmethod="gp")
  photo(output$dash_cplot);has(output$dash_cinfo,"Event 8")
  session$setInputs(page="findings")
  has(output$dash_ainfo,"316 / 324");photo(output$dash_aplot)
  has(output$dash_pairs,"<table");has(output$dash_grid,"<table")
  session$setInputs(dash_region="noisy",dash_aset="core",dash_view="heat")
  has(output$dash_ainfo,"36 / 36");photo(output$dash_aplot)
})
cat("PASS Shiny server integration, local downloads, star data, quiz, comparison positions, filters and plots.\n")
