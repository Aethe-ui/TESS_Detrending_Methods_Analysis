# Frozen held-out examples. No model runs or writes in the exhibit.
lab_names <- c(polynomial="Cubic polynomial",spline="Smoothing spline",sg="Savitzky–Golay",
  median="Rolling median",biweight="Tukey biweight",loess="LOESS",ssa="SSA",gp="Gaussian process")
lab_settings <- c(polynomial="Degree 3",spline="4 d scale",sg="2 d window",median="1 d window",
  biweight="1 d window",loess="2 d scale",ssa="192 bins",gp="4 d scale")
source("expo/assets.R")
lab_data <- local({
  obj <- NULL
  function() {
    if(is.null(obj)) {
      m <- subset(read.csv("results/split_manifest.csv"),split=="test")
      x <- readRDS("data/preprocessed_light_curve.rds")
      chk <- read.csv("results/A/common.csv")
      compact <- expo_asset("transits")
      stopifnot(identical(unique(chk$run_hash),compact$run),
                setequal(names(compact$examples),m$trial_id))
      obj <<- list(m=m,x=x,chk=chk,examples=compact$examples)
    }
    obj
  }
})
lab_read <- function(id) {
  d <- lab_data()
  v <- d$examples[[id]]
  if(is.null(v)) return(NULL)
  raw <- d$x$sap_norm
  raw[v$i] <- v$raw
  # Only the plotted interval is stored, except for the full algorithm example.
  z <- matrix(NA_real_,nrow(d$x),length(lab_names),dimnames=list(NULL,names(lab_names)))
  z[v$i,] <- v$trend[,names(lab_names)]
  list(meta=d$m[d$m$trial_id==id,],x=d$x,raw=raw,trend=z,
       scores=d$chk[d$chk$trial_id==id,],diag=v$diag)
}
lab_sel <- function(id,label,choices,value) selectInput(paste0("lab_",id),label,choices,
                                                       selected=value,selectize=FALSE,width="100%")
lab_choices <- setNames(names(lab_names),lab_names)
lab_ui <- function() tagList(
  tags$style(HTML('
  .lab-filters,.lab-duo,.lab-view,.lab-compare{display:grid;gap:14px;align-items:start}
  .lab-filters{grid-template-columns:1fr 1fr 1fr 1fr 1.5fr 1.5fr}
  .lab-view{grid-template-columns:minmax(0,2.15fr) minmax(295px,1fr);margin-top:10px}
  .lab-duo,.lab-compare{grid-template-columns:repeat(2,minmax(0,1fr))}
  .lab-filters .form-group,.lab-duo .form-group{margin:0}
  .lab-filters select,.lab-alg-ctrl select{background:#142b44;color:#fff;border:1px solid #47617a;min-height:44px;font-size:17px}
  .lab-filters .shiny-input-container,.lab-alg-ctrl .shiny-input-container{min-width:0}
  .lab-note{font-size:17px;line-height:1.38;color:#c8d7e9;margin:6px 0}
  .lab-scores{font-size:19px;line-height:1.35}
  .lab-scores b{display:block;color:#5fe5da;font-size:22px}
  .lab-scores hr{margin:10px 0;border-color:#44556e}
  .lab-scores button{min-height:44px;width:100%;margin:4px 0}
  .lab-scores .radio label{min-height:38px;display:flex;align-items:center;gap:8px}
  .lab-chart{position:relative;overflow:hidden}
  .lab-chart svg{display:block;width:100%;height:auto;font-family:inherit}
  .lab-chart:hover::after{content:"";pointer-events:none;position:absolute;top:0;bottom:0;left:var(--pointer);border-left:1px dashed #fff8}
  .lab-compare details{font-size:17px;color:#d1ddf5}
  .lab-compare summary{cursor:pointer;padding:6px 0;color:#5fe5da}
  .lab-compare h3,.lab-scores h3{margin:4px 0 8px}
  .lab-alg-ctrl{display:grid;grid-template-columns:1fr 1fr 2fr auto auto auto;align-items:center;gap:12px}
  .lab-alg-ctrl button{min-height:44px}
  .lab-alg-ctrl .form-group{margin-bottom:4px}
  @media(max-width:900px){.lab-filters,.lab-alg-ctrl{grid-template-columns:1fr 1fr 1fr}.lab-view,.lab-compare{grid-template-columns:1fr}}
  ')),
  div(class="lab-filters",
    lab_sel("region","Region",c(Quiet="quiet",Ramp="ramp",Noisy="noisy"),"quiet"),
    lab_sel("duration","Duration",c("1.5 h"="1.5","3 h"="3","6 h"="6"),"3"),
    lab_sel("depth","True depth",c("0.075%"=".00075","0.15%"=".0015","0.30%"=".003","0.60%"=".006"),".003"),
    lab_sel("trial","Trial","A0153","A0153"),
    lab_sel("a","Method A",lab_choices,"polynomial"),
    lab_sel("b","Method B",lab_choices,"spline")),
  uiOutput("lab_notice"),
  div(class="lab-view",
      div(class="card",uiOutput("lab_chart")),
      div(class="card lab-scores",uiOutput("lab_question"),
          radioButtons("lab_guess",NULL,c("Method A"="a","Method B"="b"),selected=character(0),inline=TRUE),
          actionButton("lab_reveal","Reveal result",class="primary"),uiOutput("lab_result"))))
algorithms_ui <- function() tagList(
  div(class="lab-alg-ctrl",
    lab_sel("alg_a","Method A",lab_choices,"sg"),lab_sel("alg_b","Method B",lab_choices,"polynomial"),
    sliderInput("lab_step","Position in segment",min=1,max=100,value=50,step=1,width="100%"),
    actionButton("lab_back","−1"),actionButton("lab_play","Play"),actionButton("lab_next","+1")),
  div(class="lab-note","A0153 · Quiet, 3 h, 0.30% injected. The amber line moves through segment 2. Cyan dots show fit inputs, lilac lines show the recorded trend. Marks are thinned for display."),
  div(class="lab-compare",div(class="card",uiOutput("lab_left")),div(class="card",uiOutput("lab_right"))))

lab_svg <- function(w,h,content,label) {
  div(class="lab-chart",onmousemove="this.style.setProperty('--pointer', (event.clientX-this.getBoundingClientRect().left)+'px')",
      HTML(sprintf('<svg viewBox="0 0 %d %d" role="img" aria-label="%s">%s</svg>',w,h,label,paste(content,collapse=""))))
}
lab_text <- function(x,y,s,col="#e3efff",size=18,anchor="start")
  sprintf('<text x="%.2f" y="%.2f" text-anchor="%s" font-size="%g" fill="%s">%s</text>',x,y,anchor,size,col,s)
lab_box <- function(a,b,y,h,fill,alpha=.14)
  sprintf('<rect x="%.2f" y="%.2f" width="%.2f" height="%.2f" fill="%s" opacity="%.2f"/>',a,y,pmax(0,b-a),h,fill,alpha)
lab_dots <- function(x,y,col="#5fe5da",radius=1.8,opacity=.8) {
  keep <- is.finite(x)&is.finite(y)
  if(!any(keep)) return("")
  paste(sprintf('<circle cx="%.1f" cy="%.1f" r="%.1f" fill="%s" opacity="%.2f"/>',
                x[keep],y[keep],radius,col,rep_len(opacity,length(y))[keep]),collapse="")
}
lab_path <- function(x,y,col="#bca4ff",brk=rep(FALSE,length(y)),dash="",width=2.4) {
  keep <- is.finite(x)&is.finite(y)
  if(!any(keep)) return("")
  cmd <- ifelse(brk|!c(FALSE,head(keep,-1)),"M","L")
  path <- paste(sprintf("%s%.1f %.1f",cmd[keep],x[keep],y[keep]),collapse=" ")
  sprintf('<path d="%s" fill="none" stroke="%s" stroke-width="%g" stroke-dasharray="%s"/>',path,col,width,dash)
}
lab_plot <- function(z,methods,reveal) {
  d <- z$meta
  D <- d$duration_hours
  t <- (z$x$time-d$centre)*24
  select <- which(abs(t)<=D*1.6)
  u <- t[select]
  px <- function(v) 83+783*(v/D+1.6)/3.2
  x <- px(u)
  gap <- c(FALSE,diff(u)>1.5*median(diff(t)))
  mask <- z$x$real_transit[select]
  inblock <- cumsum(c(1L,diff(t)>1.5*median(diff(t))))[select]==d$observing_block
  a <- 100*(z$x$sap_norm[select]-1)
  b <- 100*(z$raw[select]-1)
  trends <- z$trend[select,methods,drop=FALSE]
  clean <- 100*(z$raw[select]/trends-1)
  truth <- -100*d$depth*pmax(0,pmin(1,(.5-abs(u)/D)/.15))
  draw <- function(top,label,ys) {
    low <- top+87
    r <- range(ys,finite=TRUE)
    if(diff(r)<.001) r <- r+c(-.001,.001)
    py <- function(v) low-58*(v-r[1])/diff(r)
    ax <- pretty(r,n=2)
    ax <- ax[ax>=r[1]&ax<=r[2]]
    if(length(ax)>2) ax <- range(ax)
    nodes <- c(lab_text(3,top+18,label),
      lab_box(px(-D/2),px(D/2),top+25,66,"#ffc16c"),
      lab_box(head(x,-1)[gap[-1]],x[gap],top+25,66,"#acb9ce",.22),
      lab_text(75,py(ax)+5,sprintf("%.2f",ax),"#bed2eb",15,"end"),
      lab_box(83,866,py(ax),1,"#b6bdda",.19))
    list(py=py,nodes=nodes)
  }
  first <- draw(0,"1   Original SAP   /   relative flux (%)",a)
  second <- draw(101,"2   Injected signal   /   amber band marks the artificial transit",c(b,if(reveal)100*(trends-1)))
  rows <- c(first$nodes,lab_dots(x,first$py(a),opacity=ifelse(inblock,1,.35)),
            second$nodes,lab_dots(x,second$py(b),opacity=ifelse(inblock,1,.35)))
  if(any(mask)) rows <- c(rows,lab_dots(x[mask],first$py(a[mask]),"#ff8290",3))
  for(j in 1:2) {
    col <- c("#bca4ff","#5fe5da")[j]
    tag <- paste0(LETTERS[j],"   ",lab_names[methods[j]],if(reveal)"   /   cleaned signal" else "   /   prediction hidden")
    row <- draw(101*(j+1),tag,if(reveal)c(truth,clean) else c(truth,0))
    rows <- c(rows,row$nodes,lab_path(x,row$py(truth),"#ffc16c",gap,"7 4",2.2))
    if(reveal) {
      rows <- c(rows,lab_path(x,second$py(100*(trends[,j]-1)),col,gap,if(j==1)"" else "5 4",3),
        lab_dots(x,row$py(clean[,j]),col,1.9,ifelse(inblock,1,.35)))
    }
  }
  tick <- D*(-3:3)/2
  rows <- c(rows,lab_text(px(tick),418,format(tick,trim=TRUE),"#cedaea",16,"middle"),
            lab_text(467,440,"Hours from the injected centre","#cedaea",17,"middle"))
  lab_svg(900,446,rows,"Original and injected brightness with two synchronized transit comparisons")
}
lab_model <- function(z,id,step) {
  j <- which(z$x$segment==z$meta$segment)
  time <- z$x$time[j]
  pred <- z$trend[j,id]
  flux <- z$raw[j]
  mask <- z$x$real_transit[j]
  base <- min(time)
  span <- diff(range(time))
  pos <- which.min(abs(time-base-span*(step-1)/99))
  cursor <- time[pos]
  fit <- which(!mask)
  local <- id%in%c("median","biweight","sg","loess")
  binned <- id%in%c("ssa","gp")
  delta <- abs(time-cursor)
  half <- switch(id,sg=1,loess=sort(delta[fit])[floor(length(fit)*2/diff(range(time[fit])))],.5)
  active <- !mask & (!local|delta<=half)
  weights <- rep(1,length(time))
  if(id=="biweight") {
    med <- median(flux[active])
    scale <- median(abs(flux[active]-med))
    if(scale>0) weights <- pmax(0,1-((flux-med)/(6*scale))^2)^2
  }
  src <- if(id%in%c("polynomial","sg"))"detrend_r2" else if(binned)paste0("detrend_",id) else "detrend_r1"
  info <- switch(id,
    polynomial=c("One cubic uses the whole segment. It follows slow changes but can miss a fast ramp.",
      "T = b₀ + b₁u + b₂u² + b₃u³. Scale unmasked times to [−1, 1] before least squares."),
    spline=c("A smooth global curve bends around broad changes. Too much flexibility can absorb a dip.",
      sprintf("Minimize squared residuals plus a curvature penalty. Target degrees of freedom = 1 + span / 4 d = %.2f.",1+diff(range(time[fit]))/4)),
    sg=c("A local parabola follows curvature. It needs five samples and cannot extrapolate across a masked gap.",
      "Fit a quadratic in time at offsets within ±1 day. Use its value at zero. This generalizes Savitzky–Golay to irregular timestamps."),
    median=c("Sort the window and take its middle value. The window shortens at each edge.",
      sprintf("Middle of %d sorted values = %.6f normalized flux. Each window spans at most ±0.5 day.",sum(active),median(flux[active]))),
    biweight=c("Unusual values fade as their weight falls. A zero median absolute deviation returns the median.",
      "u = (flux − median) / (6 × unscaled MAD). Weight = max(0, 1 − u²)². Take the weighted mean within ±0.5 day."),
    loess=c("Fit a nearby line. In sparse stretches the same neighbour count covers more time.",
      sprintf("Local linear LOESS, span %.3f. The highlighted neighbourhood approximates nearest neighbours. R interpolates between local fits.",2/diff(range(time[fit])))),
    ssa=c("Stack shifted sequences of half-hour means. Keep the strongest repeating pattern and average the diagonals.",
      "192 rows × (number of bins − 191) columns. Estimate missing entries iteratively with rank one. Do not predict across empty bins."),
    gp=c("Nearby half-hour means have stronger prior covariance. A fixed four-day scale can miss short changes.",
      "K = 0.003² exp(−Δt² / (2 × 4²)) for days. Noise SD 0.0003, diagonal jitter 10⁻¹². Fading shows correlation, not fitted weights."))
  if(binned) {
    bin <- floor((time-base)*48+1e-10)+1
    means <- tapply(flux[fit],bin[fit],mean)
    good <- table(bin[fit])>=8
    tx <- base+(as.numeric(names(means)[good])-.5)/48
    yy <- as.numeric(means[good])
    opacity <- if(id=="gp") .12+.88*exp(-.5*((tx-cursor)/4)^2) else .8
    count <- sprintf("%d usable bins · ≥8 samples each",length(tx))
  } else {
    tx <- time[active]
    yy <- flux[active]
    opacity <- .12+.82*weights[active]
    count <- sprintf("%s%d unmasked samples",if(id=="loess")"≈" else "",length(yy))
  }
  px <- function(v) 16+564*(v-base)/span
  lim <- range(c(flux,pred),finite=TRUE)
  py <- function(v) 149-125*(v-lim[1])/diff(lim)
  dec <- function(n) unique(round(seq(1,n,length.out=min(n,640))))
  k <- dec(length(tx))
  # Thin marks for display only. Preserve path breaks at gaps and missing predictions.
  breaks <- c(TRUE,diff(time)>1.5*median(diff(time)))
  edges <- which(breaks|c(TRUE,diff(is.finite(pred))!=0))
  l <- sort(unique(c(dec(length(time)),edges,pmax(1,edges-1))))
  content <- c(if(local)lab_box(px(max(base,cursor-half)),px(min(max(time),cursor+half)),17,138,"#5fe5da"),
    lab_dots(px(time[l]),py(flux[l]),"#8ea2bc",1.4,.33),
    lab_dots(px(tx[k]),py(yy[k]),"#5fe5da",1.8,opacity[if(length(opacity)>1)k else 1]),
    lab_path(px(time[l]),py(pred[l]),"#bca4ff",breaks[l],width=2.8),
    lab_box(px(cursor)-1,px(cursor)+1,14,143,"#ffc16c",.92),
      lab_text(12,178,"Segment start","#c8d7e9",16),
      lab_text(12,13,sprintf("Normalized flux %.4f – %.4f",lim[1],lim[2]),"#c8d7e9",14),
    lab_text(298,178,sprintf("BTJD %.3f",cursor),"#ffc16c",17,"middle"),
    lab_text(583,178,sprintf("+%.2f days",span),"#c8d7e9",16,"end"))
  tagList(h3(paste(lab_names[id],"·",lab_settings[id])),
      div(class="lab-note",info[1]),
      lab_svg(596,186,content,"Segment brightness and cached trend with moving time marker"),
      div(class="lab-note",count," · ",if(is.finite(pred[pos]))sprintf("Trend %.6f",pred[pos]) else "Trend unsupported"),
      tags$details(tags$summary("Equation & implementation"),p(info[2]),
         if(id=="median") {
           ordered <- sort(yy)
           index <- unique(round(seq(1,length(ordered),length.out=100)))
           lab_svg(596,92,c(lab_path(seq(12,584,length.out=length(index)),
              75-62*(ordered[index]-min(ordered))/max(1e-12,diff(range(ordered))),"#5fe5da"),
              lab_box(297,299,5,72,"#ffc16c",1),lab_text(298,90,"Sorted flux · middle rank","#ffc16c",14,"middle")),"Sorted window samples")
         },
         if(id=="ssa") p(sprintf("Trajectory matrix for this segment: 192 rows × %d columns.",max(bin)-191)),
         tags$code(paste0("R/lib/",src,".R"))))
}

lab_server <- function(input,output,session) {
  visible <- reactiveVal(FALSE)
  guess <- reactiveVal(NULL)
  observeEvent(input$lab_region,{
    choices <- c("1.5 h"="1.5","3 h"="3","6 h"="6")
    if(input$lab_region=="noisy") choices <- choices[1]
    updateSelectInput(session,"lab_duration",choices=choices,
      selected=if(isTRUE(input$lab_duration%in%choices)) input$lab_duration else unname(choices[1]))
  },ignoreInit=TRUE)
  allowed <- reactive({
    req(input$lab_region,input$lab_duration,input$lab_depth)
    m <- lab_data()$m
    sort(m$trial_id[m$duration_hours==as.numeric(input$lab_duration)&
                     m$region==input$lab_region&m$depth==as.numeric(input$lab_depth)])
  })
  observeEvent(allowed(),{
    ids <- allowed()
    if(length(ids)) updateSelectInput(session,"lab_trial",choices=ids,selected=ids[1])
  })
  output$lab_notice <- renderUI({
    n <- length(allowed())
    div(class="lab-note",if(input$lab_region=="noisy")"Longest uninterrupted span is 2.967 h. Only 1.5 h fits. ",
        sprintf("%d matching held-out trial%s · %s",n,if(n==1)"" else "s",
                if(n) "Same timestamps and locked settings. This example cannot rank methods." else "Choose an available duration."))
  })
  ex <- reactive({
    req(input$lab_trial,input$lab_trial%in%allowed())
    z <- lab_read(input$lab_trial)
    validate(need(!is.null(z),"Recorded curves unavailable. Choose another trial."))
    z
  })
  ids <- reactive({
    req(input$lab_a,input$lab_b)
    validate(need(input$lab_a!=input$lab_b,"Choose two different methods."))
    c(input$lab_a,input$lab_b)
  })
  observeEvent(list(input$lab_trial,input$lab_region,input$lab_depth,input$lab_duration,input$lab_a,input$lab_b),{
    visible(FALSE)
    guess(NULL)
    updateRadioButtons(session,"lab_guess",selected=character(0))
  },priority=10)
  observeEvent(input$lab_reveal,{
    req(ids(),ex())
    if(visible()) {
      visible(FALSE)
      updateRadioButtons(session,"lab_guess",selected=character(0))
    } else {
      guess(input$lab_guess)
      visible(TRUE)
    }
  })
  observe(updateActionButton(session,"lab_reveal",label=if(visible())"Hide result" else "Reveal result"))
  output$lab_chart <- renderUI({
    z <- ex()
    tagList(lab_plot(z,ids(),visible()),
       div(class="lab-note",if(visible())"Trend A is solid, B dashed. " else "",
           "Amber dashes show the true dip. Grey bands mark gaps. Red dots flag masked samples."))
  })
  output$lab_question <- renderUI({
    d <- ex()$meta
    tagList(h3("Which depth is closer?"),
            div(sprintf("Injected %.3f%%",100*d$depth)),
            div(class="lab-note",sprintf("Within ±20%%  ·  %.3f%% to %.3f%%",80*d$depth,120*d$depth)))
  })
  output$lab_result <- renderUI({
    m <- ids()
    g <- if(any(m%in%c("ssa","gp"))) "eight" else "core"
    s <- ex()$scores
    q <- s[s$group==g,]
    q <- q[match(m,q$method_id),]
    if(!visible()) return(div(class="lab-note","Pick A or B, then reveal the measured depths."))
    ok <- q$status=="ok" & is.finite(q$absolute_error)
    tie <- all(ok) && length(unique(round(q$absolute_error,2)))==1
    best <- which.min(q$absolute_error)
    summary <- if(!all(ok)) "No paired estimate" else if(tie) "Tie at displayed precision" else
      paste0(LETTERS[best]," is closer",if(isTRUE(guess()==letters[best]))" · Correct!" else "")
    tagList(tags$hr(),tags$b(summary),
      lapply(1:2,function(j) div(style="margin-top:8px",strong(paste(LETTERS[j],lab_names[m[j]])),
          if(ok[j]) div(sprintf("%.5f%%  ·  %+.2f%% error",100*q$estimate[j],q$signed_error[j]),
                        div(class="lab-note",if(q$success[j])"Within ±20%" else "Outside ±20%"))
          else div(class="lab-note",paste("Unsupported ·",gsub("_"," ",q$status[j]))))),
      div(class="lab-note",if(g=="core")"Six-method shared support · 324/324 trials" else "Eight-method shared support · 316/324 trials"))
  })
  fixed <- reactive(lab_read("A0153"))
  playing <- reactiveVal(FALSE)
  move <- function(by) updateSliderInput(session,"lab_step",value=(isolate(input$lab_step)-1+by)%%100+1)
  observeEvent(input$lab_play,playing(!playing()))
  observeEvent(input$lab_back,{playing(FALSE);move(-1)})
  observeEvent(input$lab_next,{playing(FALSE);move(1)})
  observeEvent(input$page,if(input$page!="algorithms")playing(FALSE))
  observe({
    updateActionButton(session,"lab_play",label=if(playing())"Pause" else "Play")
    if(playing()) {
      invalidateLater(500,session)
      move(1)
    }
  })
  algorithm <- function(id) {
    req(id,input$lab_step,input$lab_alg_a,input$lab_alg_b)
    validate(need(input$lab_alg_a!=input$lab_alg_b,"Choose different methods."),
             need(!is.null(fixed()),"Recorded example unavailable."))
    lab_model(fixed(),id,input$lab_step)
  }
  output$lab_left <- renderUI(algorithm(input$lab_alg_a))
  output$lab_right <- renderUI(algorithm(input$lab_alg_b))
}
