library(shiny)
library(bslib)
if (!file.exists("expo/launch.R") && file.exists("launch.R")) setwd("..")
for(f in c("lab","dashboard")) source(paste0("expo/",f,".R"),local=TRUE)
star_data <- readRDS("data/preprocessed_light_curve.rds")
star_json <- jsonlite::toJSON(list(t=star_data$time,sap=star_data$sap_norm,pdc=star_data$pdc_norm,mask=star_data$real_transit),digits=9)
pages <- c(star="Meet the star",lab="Transit lab",algorithms="Algorithms",drift="Drift challenge",events="Real events",findings="Findings",evidence="Evidence")
headlines <- c("Can we remove the drift without losing the dip?", "How much of a transit survives?", "How does each method see the signal?", "Can we recover a known drift?", "What happens to real transits?", "Which method fits the job?", "From observations to evidence")
star_ui <- function() tagList(
 div(class="grid2 intro",
 div(class="card",
 div(class="bar",h3("WASP-126   /   Sector 1"),div(class="switcher",tags$button(id="sap",class="chosen","SAP"),tags$button(id="pdc","PDCSAP"))),
 tags$canvas(id="sky",role="img",tabindex="0","aria-label"="Normalized brightness over time. Use the region buttons below to zoom."),
 div(class="bar",div(class="switcher",lapply(c("Full sector","First dip","Ramp","Noisy patch"),function(s)tags$button(class=if(s=="Full sector")"chosen","data-zone"=s,s))),
 tags$label(tags$input(type="checkbox",id="masks",checked="checked")," Show real transits")),
 div(id="readout",class="muted","Drag across the chart to zoom. Double-click to reset.")),
 div(class="card",span(class="eyebrow","OBSERVATION LOG"),h3(id="zoneTitle","One star, eight transits"),
 p(id="explain","Each amber cluster marks a known transit. The large gap separates two observing segments. Zoom in on the first dip, then compare the two brightness series."),
 div(class="starstats",lapply(list(c("18,278","observations"),c("2 min","cadence"),c("3.289 d","orbital period"),c("8","real events")),function(a)div(strong(a[1]),tags$small(a[2])))),
 p(class="muted",id="fluxdesc","SAP measures brightness through a fixed aperture. The curve is divided by its median."),tags$button(class="primary","data-go"="lab","Try an injection →"))),
 tags$script(type="application/json",id="starData",HTML(star_json)))
docs <- c("Research paper"="paper/Manuscript.pdf","Method guide"="paper/Guide.pdf","Joint report"="paper/Report.pdf","Requirements audit"="paper/requirements_traceability.csv","Depth results"="results/P12a/paired_overall.csv","Drift results"="results/P12b/B_errors.csv","Observed events"="results/P12b/C_events.csv","Locked settings"="results/locked_parameters.csv")
evidence_ui <- function() div(class="grid2",
 div(class="card",span(class="eyebrow","EXPERIMENT A   /   STUDY DESIGN"),h3("Where did the trials go?"),
 lapply(list(c("540","planned","Four depths × three durations × three regions × 15 placements."),c("420","feasible","The longest uninterrupted noisy stretch lasted 2.967 hours. Eight cells could not accommodate a 3- or 6-hour dip."),c("96","reserved","72 quiet trials selected the settings. The other 24 were noisy diagnostics."),c("324","held out","Whole observing blocks stayed together. All six core methods could measure each trial."),c("316","shared","SSA and Gaussian process fitting lost baseline support on eight cases. Those cases remain in the coverage record.")),function(z)div(class="step",strong(z[1]),div(tags$b(z[2]),p(z[3]))))),
 div(class="card",span(class="eyebrow","LOCAL RESEARCH LIBRARY"),h3("Explore the evidence"),
 div(class="downloads",lapply(seq_along(docs),function(i)downloadButton(paste0("doc",i),names(docs)[i]))),
 h3("How to read the results"),p("Depth error is the difference from the injected depth, divided by that depth. Success means an absolute relative error of at most 20%."),
 p("We used 2,000 whole-block bootstrap samples and adjusted paired tests for multiple comparisons. Only ten blocks and one star contributed. The ramp and noisy results each come from one block."),
 p(class="muted","Author review pending. AI agents assisted coding, verification and drafting. This exhibit describes one target and one observing sector.")))
ui <- fluidPage(theme=bs_theme(version=5,bg="#081321",fg="#edf5ff",primary="#5fe5da",secondary="#354761"),
 tags$head(tags$title("TESS Explorer"),tags$meta(name="viewport",content="width=device-width, initial-scale=1"),tags$style(HTML(paste(readLines("expo/www/style.css"),collapse="\n")))),
 div(class="shell",div(class="topline",div(class="brand",span(class="orbit"),"TESS ",span("Explorer")),div(class="tools",span(class="eyebrow","TIC 25155310  /  SECTOR 01"),tags$button(id="resetApp","Reset"),tags$button(id="fullscreen","Full screen"))),
 do.call(tabsetPanel,c(lapply(seq_along(pages),function(i)tabPanel(title=pages[[i]],value=names(pages)[i],
 div(class="heading",span(class="eyebrow",sprintf("%02d / 07",i)),h1(headlines[i])),
 list(star_ui,lab_ui,algorithms_ui,drift_ui,events_ui,findings_ui,evidence_ui)[[i]]())),list(id="page",selected="star"))),
 div(class="foot",tags$button(id="prevPage","← Back"),span(class="muted","WASP-126 b   ·   Single-target study in R"),tags$button(id="nextPage",class="primary","Next →"))),
 tags$script(HTML(paste(readLines("expo/www/expo.js"),collapse="\n"))))
server <- function(input,output,session){
 lab_server(input,output,session)
 dashboard_server(input,output,session)
 lapply(seq_along(docs),function(i){force(i);output[[paste0("doc",i)]] <- downloadHandler(function()basename(docs[i]),function(file)file.copy(docs[i],file))})
}
app <- shinyApp(ui,server)
app
