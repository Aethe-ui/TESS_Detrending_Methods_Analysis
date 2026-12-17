source("expo/assets.R")
# Read only the locked, audited data. All factor controls use internal IDs.
dash_methods <- c(biweight="Tukey biweight", median="Rolling median", loess="LOESS",
                  spline="Spline", sg="Savitzky–Golay", polynomial="Cubic",
                  ssa="SSA", gp="Gaussian process")
dash_setting <- c(biweight="1 d",median="1 d",loess="2 d",spline="4 d",sg="2 d",
                  polynomial="degree 3",ssa="192 bins",gp="4 d")
dash_sets <- c("All eight"="eight","Six core"="core")
dash_options <- function(group) {
  id <- names(dash_methods)[seq_len(if(identical(group,"core")) 6 else 8)]
  setNames(id,paste(dash_methods[id],"·",dash_setting[id]))
}
dash_select <- function(id,title,choices,selected=NULL)
  selectInput(paste0("dash_",id),title,choices,selected,selectize=FALSE,width="100%")
dash_details <- function(title,...) tags$details(class="card",tags$summary(title),...)
dash_metric <- function(title,value) div(class="metric",span(class="muted",title),tags$strong(style="display:block",value))
dash_panel <- function(title,plot,info,caption) div(class="grid2 intro",
  div(class="card",h3(title),plotOutput(plot,height="450px")),
  div(class="card",uiOutput(info),p(class="muted",caption)))
drift_ui <- function() tagList(
  div(class="controls",
      dash_select("case","Injected drift",c("Ramp"="ramp","Linear"="linear","2 d · low"="slow_small",
                                            "2 d · high"="slow_large","Half-day wave"="fast_wave")),
      dash_select("bmethod","Locked method",dash_options("eight"),"sg"),
      dash_select("area","Time span",c("Whole series"="overall","Ramp · 0.65 d"="ramp","Segment 2"="segment2")),
      dash_select("bset","Shared samples",dash_sets),
      dash_select("est","Recovery",c("Paired"="paired","Direct check"="direct"))),
  dash_panel("Can we recover the injected drift?","dash_bplot","dash_binfo",
             "Lower error means closer recovery. One part per million (ppm) equals 0.0001% of normalized flux."),
  dash_details("How the comparison works",
     p("The paired estimate divides the injected trend by its matching baseline trend and subtracts one. The direct check subtracts one from the injected trend alone, so residual structure in the original data can influence it."),
     p("Both estimates use the same shared unmasked samples. The ramp starts in segment 2 and decays over a 0.3-day timescale. The scoring interval lasts 0.65 days.")))
events_ui <- function() tagList(
  div(class="controls",dash_select("event","Observed transit",setNames(paste0("C",1:8),paste("Event",1:8))),
      actionButton("dash_prev","Previous"),actionButton("dash_next","Next"),
      dash_select("cmethod","Locked method",dash_options("eight"),"polynomial"),
      dash_select("cset","Shared samples",dash_sets)),
  dash_panel("What happens to a real dip?","dash_cplot","dash_cinfo",
       "PDCSAP provides a comparison curve. We do not know the true depth from these measurements alone."),
  dash_details("Why the real transits stayed in the fit",
    p("A blind search would not know where to hide dips. Each method saw the real events while estimating the trend. We then measured the cleaned SAP and reference depths at identical times using a 3.41-hour template and a local linear baseline.")))
findings_ui <- function() tagList(
  div(class="controls",dash_select("aset","Methods",dash_sets),
      dash_select("region","Region",c("All regions"="all","Quiet"="quiet","Ramp"="ramp","Noisy"="noisy")),
      dash_select("duration","Duration",c("Any"="all","1.5 h"="1.5","3 h"="3","6 h"="6")),
      dash_select("depth","True depth",c("Any"="all","0.075%"="0.00075","0.15%"="0.0015","0.30%"="0.003","0.60%"="0.006")),
      dash_select("view","Display",c("Accuracy"="accuracy","Region heatmap"="heat"))),
  dash_panel("Which methods preserved the dips?","dash_aplot","dash_ainfo",
             "Success means a recovered depth within ±20% of the injected value. All rows use the same supported trial IDs."),
  dash_details("Paired differences · full cohort only",uiOutput("dash_pairs")),
  dash_details("Sensitivity across settings · all 324 test trials",uiOutput("dash_grid")),
  dash_details("Method guide and limits",p("For quiet and ramp cases, compare cubic regression with the smoothing spline. For known slow drifts, inspect Savitzky–Golay in the drift challenge. The half-day wave and noisy transits remained difficult. These observations come from a single star."),
               p("Runtime is the median per cached A update over 324 test cases at each locked setting, excluding 15.365 seconds of shared setup. It does not change with the trial filters.")))

dash_data <- local({
  data <- NULL
  function() {
    if(!is.null(data)) return(data)
    csv <- function(f) read.csv(paste0("results/",f,".csv"),stringsAsFactors=FALSE)
    a <- csv("A/common")
    m <- csv("split_manifest")
    i <- match(a$trial_id,m$trial_id)
    stopifnot(all(m$split[i]=="test"),!anyDuplicated(a[c("group","method_id","trial_id")]))
    a <- cbind(a,m[i,c("region","duration_hours","depth")])
    tim <- subset(csv("P12b/runtime_locked"),source=="A cached updates")
    b <- csv("P12b/B_errors")
    ev <- csv("P12b/C_events")
    x <- readRDS("data/preprocessed_light_curve.rds")
    d <- readRDS("data/known_drifts.rds")
    stopifnot(identical(d$time,x$time),identical(d$real_transit,x$real_transit))
    lock <- csv("locked_parameters")
    key <- unique(csv("B/primary")$run)
    stopifnot(length(key)==1)
    compact <- expo_asset("drifts-events")
    stopifnot(identical(key,compact$run))
    getmat <- function(id) compact$curves[[id]][,lock$method_id,drop=FALSE]
    data <<- list(a=a,b=b,c=ev,x=x,d=d,mat=getmat,
        timing=setNames(tim$median_seconds,tim$method_id),pairs=csv("P12a/paired_differences"),
        grid=csv("P12a/grid_sensitivity"))
    data
  }
})
dash_curve <- function(data,id,group) {
  z <- data$mat(id)
  validate(need(!is.null(z),"Verified curve unavailable. Restore the display assets for this exhibit."))
  z[,unname(dash_options(group)),drop=FALSE]
}
dash_b <- function(data,id,group,method,area,direct) {
  x <- data$x
  T0 <- dash_curve(data,"B0",group)
  T1 <- dash_curve(data,id,group)
  seg <- x$segment==2
  pick <- switch(area,overall=rep(TRUE,nrow(x)),segment2=seg,ramp=seg & x$time<min(x$time[seg])+.65)
  valid <- pick & !x$real_transit & is.finite(rowSums(T1)) & is.finite(rowSums(T0))
  est <- if(direct) T1[,method]-1 else T1[,method]/T0[,method]-1
  y <- data$d[[id]]
  err <- est[valid]-y[valid]
  q <- subset(data$b,case_id==id & comparison==group & method_id==method)
  q <- q[q$area==area,]
  stopifnot(nrow(q)==1,sum(valid)==q$n,abs(sqrt(mean(err^2))-if(direct) q$direct_rmse else q$rmse)<1e-12,
            abs(mean(abs(err))-if(direct) q$direct_mae else q$mae)<1e-12)
  list(x=x$time[valid],truth=y[valid]*1e6,estimate=est[valid]*1e6,error=err*1e6,
       rmse=1e6*(if(direct) q$direct_rmse else q$rmse),mae=1e6*(if(direct) q$direct_mae else q$mae),
       n=q$n,total=q$eligible)
}
dash_c <- function(data,id,group,method) {
  x <- data$x
  q <- subset(data$c,case_id==id & comparison==group & method_id==method)
  T1 <- dash_curve(data,"C",group)
  hours <- 24*(x$time-q$centre)
  use <- abs(hours)<=1.5*3.41 & is.finite(rowSums(T1)) & is.finite(x$pdc_norm)
  list(x=hours[use],clean=100*x$sap_norm[use]/T1[use,method],ref=100*x$pdc_norm[use],row=q)
}
dash_a <- function(data,group,region,duration,depth) {
  a <- data$a
  a <- a[a$group==group,]
  if(region!="all") a <- a[a$region==region,]
  if(duration!="all") a <- a[a$duration_hours==as.numeric(duration),]
  if(depth!="all") a <- a[a$depth==as.numeric(depth),]
  validate(need(nrow(a)>0,"No supported combination. Noisy trials use 1.5 h only."))
  ids <- unname(dash_options(group))
  ok <- a$status=="ok" & is.finite(a$absolute_error)
  valid <- a[ok & !a$trial_id %in% a$trial_id[!ok],]
  n <- length(unique(valid$trial_id))
  stopifnot(nrow(valid)==n*length(ids))
  summary <- do.call(rbind,lapply(ids,function(m) {
    z <- valid[valid$method_id==m,]
    data.frame(method=m,success=sum(z$success),loss=median(z$absolute_error),
               ms=data$timing[m]*1000)
  }))
  list(rows=valid,n=n,planned=length(unique(a$trial_id)),s=summary[order(summary$loss),])
}

dash_plot_theme <- function() {
  par(bg="#101f34",fg="#f3f8ff",col="#f3f8ff",col.axis="#d3e4f9",col.lab="#e9f4ff",
      col.main="#e9f4ff",family="sans",las=1,cex.axis=1.07,cex.lab=1.12,
      mgp=c(2.35,.65,0),tcl=-.2,mar=c(4.2,5.5,2.5,1))
}
dash_line <- function(x,y,col,lty=1,width=2,gap=.0021) {
  i <- which(diff(x)>gap)
  if(!length(i)) return(lines(x,y,col=col,lty=lty,lwd=width))
  keep <- rep(seq_along(x),1L+as.integer(seq_along(x) %in% i))
  y <- y[keep]
  y[duplicated(keep)] <- NA_real_
  lines(x[keep],y,col=col,lty=lty,lwd=width)
}
dash_axis <- function(x,y,label,xname="") {
  plot(x,y,type="n",axes=FALSE,xlab=xname,ylab="")
  abline(h=axTicks(2),col="#273b52")
  axis(1);axis(2)
  mtext(label,side=3,adj=0,line=.5,font=2)
}
dash_table <- function(d) div(style="overflow-x:auto",tags$table(style="width:100%;font-variant-numeric:tabular-nums",
  tags$thead(tags$tr(lapply(names(d),function(x) tags$th(style="padding:.4rem",x)))),
  tags$tbody(lapply(seq_len(nrow(d)),function(i) tags$tr(lapply(d,function(x)
    tags$td(style="padding:.4rem;border-top:1px solid #34475b",as.character(x[i]))))))))
dashboard_server <- function(input,output,session) {
  data <- reactive(dash_data())
  sync <- function(id,group) {
    options <- dash_options(group)
    key <- paste0("dash_",id)
    value <- isolate(input[[key]])
    if(!is.null(value)) updateSelectInput(session,key,choices=options,
          selected=if(value %in% options) value else "sg")
  }
  observeEvent(input$dash_bset,sync("bmethod",input$dash_bset))
  observeEvent(input$dash_cset,sync("cmethod",input$dash_cset))
  observeEvent(input$dash_region,{
    opt <- c("Any"="all","1.5 h"="1.5","3 h"="3","6 h"="6")
    if(input$dash_region=="noisy") opt <- opt[1:2]
    now <- isolate(input$dash_duration)
    updateSelectInput(session,"dash_duration",choices=opt,
                      selected=if(length(now) && now %in% opt) now else "all")
  })
  move_event <- function(step) {
    i <- as.integer(sub("C","",req(input$dash_event)))
    updateSelectInput(session,"dash_event",selected=paste0("C",1+(i-1+step)%%8))
  }
  observeEvent(input$dash_prev,move_event(-1))
  observeEvent(input$dash_next,move_event(1))
  b <- reactive({
    req(input$dash_bset,input$dash_bmethod,input$dash_area,input$dash_case,input$dash_est,
        input$dash_bmethod %in% dash_options(input$dash_bset))
    dash_b(data(),input$dash_case,input$dash_bset,input$dash_bmethod,input$dash_area,input$dash_est=="direct")
  })
  output$dash_bplot <- renderPlot({
    z <- b()
    layout(matrix(1:2,2),heights=c(1.4,1))
    dash_plot_theme()
    par(mar=c(2.4,5.5,2.6,1))
    dash_axis(range(z$x),range(z$truth,z$estimate),"Drift (ppm)")
    dash_line(z$x,z$truth,"#ffc16c",1,3)
    dash_line(z$x,z$estimate,"#bca4ff",2,2)
    legend("topright",inset=c(0,-.19),xpd=NA,c("Injected","Recovered"),col=c("#ffc16c","#bca4ff"),lty=1:2,
           lwd=3,horiz=TRUE,cex=.92,bg="#101f34",box.col=NA)
    par(mar=c(4.1,5.5,2,1))
    dash_axis(range(z$x),range(c(0,z$error)),"Recovered minus injected (ppm)","Time (BTJD)")
    abline(h=0,col="#8098b6",lty=3)
    dash_line(z$x,z$error,"#5fe5da",1,1.6)
  },alt="Injected and recovered drift, followed by residual change in parts per million.")
  output$dash_binfo <- renderUI({
    z <- b()
    ppm <- function(v) if(v<.1) sprintf("%.4f ppm",v) else sprintf("%.1f ppm",v)
    tagList(h3(if(input$dash_est=="direct") "Direct check" else "Paired recovery"),
            dash_metric("Shared timestamps",sprintf("%s / %s",format(z$n,big.mark=","),format(z$total,big.mark=","))),
            dash_metric("Root mean square error",ppm(z$rmse)),
            dash_metric("Mean absolute error",ppm(z$mae)),
            p(switch(input$dash_case,ramp="Compare the whole series with the first 0.65 days of segment 2. Long stretches near zero dilute the ramp error.",
                     fast_wave="This wave repeats every 12 hours. A long smoothing scale can average away much of the change.",
                     linear="The injected brightness declines by 0.3% from start to finish.",
                     slow_small="The two-day oscillation has a 500 ppm amplitude.",
                     slow_large="The two-day oscillation has a 3,000 ppm amplitude.")))
  })
  event <- reactive({
    req(input$dash_event,input$dash_cset,input$dash_cmethod,input$dash_cmethod %in% dash_options(input$dash_cset))
    dash_c(data(),input$dash_event,input$dash_cset,input$dash_cmethod)
  })
  output$dash_cplot <- renderPlot({
    z <- event()
    dash_plot_theme()
    par(mar=c(4.5,5.2,3.2,1))
    dash_axis(range(z$x),range(z$clean,z$ref),"Brightness (% of baseline)","Hours from predicted centre")
    abline(v=c(-1,1)*3.41/2,lty=3,col="#ffc16c",lwd=2)
    dash_line(z$x,z$ref,"#bca4ff",2,1.8,.05)
    points(z$x,z$clean,pch=16,col="#5fe5da",cex=.72)
    legend("topright",inset=c(0,-.085),xpd=NA,c("Cleaned SAP","PDCSAP","Event edges"),col=c("#5fe5da","#bca4ff","#ffc16c"),
      lty=c(NA,2,3),pch=c(16,NA,NA),lwd=2,horiz=TRUE,cex=.92,bg="#101f34",box.col=NA)
  },alt="Brightness around the event with cleaned data points, reference curve and predicted event edges.")
  output$dash_cinfo <- renderUI({
    z <- event()
    q <- z$row
    tagList(h3(paste("Event",substring(input$dash_event,2),"of 8")),
      dash_metric("Cleaned depth",sprintf("%.4f%%",q$estimate*100)),
      dash_metric("PDCSAP depth",sprintf("%.4f%%",q$reference*100)),
      dash_metric("Cleaned minus reference",sprintf("%+.1f ppm",q$difference*1e6)),
      p(sprintf("%d shared samples around BTJD %.5f.",length(z$x),q$centre)))
  })
  a <- reactive({
    req(input$dash_aset,input$dash_region,input$dash_duration,input$dash_depth)
    dash_a(data(),input$dash_aset,input$dash_region,input$dash_duration,input$dash_depth)
  })
  output$dash_aplot <- renderPlot({
    z <- a()
    s <- z$s
    dash_plot_theme()
    n <- nrow(s)
    par(mar=c(.5,.25,.5,.25),xaxs="i",yaxs="i")
    plot.new()
    plot.window(xlim=c(0,1),ylim=c(0,n+1.2))
    lab <- function(x,y,txt,align=.5,col="#e9f4ff",bold=FALSE,sz=1.1)
      text(x,y,txt,adj=c(align,.5),col=col,font=if(bold) 2 else 1,cex=sz)
    lab(.01,n+.65,"Method",0,bold=TRUE)
    y <- n:1-.38
    lab(.01,y,dash_methods[s$method],0)
    if(input$dash_view=="heat") {
      regions <- intersect(c("quiet","ramp","noisy"),unique(z$rows$region))
      for(j in seq_along(regions)) {
        w <- .71/length(regions)
        x <- .28+(j-.5)*w
        lab(x,n+.65,tools::toTitleCase(regions[j]),bold=TRUE)
        for(k in 1:n) {
          sub <- z$rows[z$rows$method_id==s$method[k]&z$rows$region==regions[j],]
          count <- sum(sub$success)
          pct <- count/nrow(sub)
          rect(x-w*.48,y[k]-.45,x+w*.48,y[k]+.45,
               col=grDevices::colorRampPalette(c("#302753","#05696d","#10857a"))(101)[1+round(100*pct)],border=NA)
          lab(x,y[k],sprintf("%d/%d  %.0f%%",count,nrow(sub),100*pct),bold=TRUE,sz=1.02)
        }
      }
    } else {
      lab(.42,n+.65,"Median error",bold=TRUE)
      lab(.705,n+.65,"Success",bold=TRUE)
      lab(.99,n+.65,"Update",1,bold=TRUE)
      rect(.28,y-.33,.28+.25*s$loss/max(s$loss),y+.33,col="#254969",border=NA)
      lab(.42,y,sprintf("%.2f%%",s$loss),col="#bca4ff",bold=TRUE)
      lab(.705,y,sprintf("%d/%d  %.1f%%",s$success,z$n,100*s$success/z$n),col="#5fe5da",sz=1.03)
      lab(.99,y,sprintf("%.1f ms",s$ms),1,sz=1)
    }
  },alt="Locked settings ordered by median absolute relative error. Region heatmap labels give successful counts, denominators and percentages.")
  output$dash_ainfo <- renderUI({
    z <- a()
    tagList(h3("Held-out trials"),dash_metric("Shared / selected",sprintf("%d / %d",z$n,z$planned)),
            p(sprintf("%d excluded for missing support. Each method keeps its locked setting.",z$planned-z$n)),
            p(if(input$dash_view=="heat") "Each cell shows successful trials out of usable trials in that region."
              else "Smaller median absolute relative errors are better. Update time is a cached median over all 324 test cases."),
            p(class="muted","Noisy data only allow 1.5 h dips. The longest continuous stretch was 2.967 hours."))
  })
  output$dash_pairs <- renderUI({
    g <- req(input$dash_aset)
    v <- subset(data()$pairs,group==g)
    tagList(p("Full cohort across ten observing blocks. Median paired loss difference in percentage points, first minus second. Negative values favour the first method. Descriptive 95% intervals resample whole blocks 2,000 times."),
            dash_table(data.frame(First=dash_methods[v$first],Second=dash_methods[v$second],Trials=v$n,
                                  Difference=sprintf("%+.2f",v$median_diff),
                                  Interval=sprintf("[%+.2f, %+.2f]",v$lo,v$hi),row.names=NULL)))
  })
  output$dash_grid <- renderUI({
    ids <- unname(dash_options(req(input$dash_aset)))
    v <- subset(data()$grid,method_id %in% ids)
    tagList(p("Sensitivity only. Each setting uses its own available cases. The locked choices came from the quiet tuning set. Days indicate nominal timescales."),
            dash_table(data.frame(Method=dash_methods[v$method_id],
                     Setting=ifelse(v$method_id=="polynomial",paste("Degree",v$degree),paste(v$window_days,"days")),
                     Locked=ifelse(v$locked,"Yes",""),Supported=sprintf("%d/%d",v$supported,v$planned),
                     "Median error"=sprintf("%.2f%%",v$median_loss),check.names=FALSE,row.names=NULL)))
  })
}
