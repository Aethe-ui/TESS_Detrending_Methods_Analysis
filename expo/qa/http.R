# Run from the project root: Rscript --vanilla expo/qa/http.R
# No external HTTP calls. The child runs on a temporary loopback port.
local({
  port <- httpuv::randomPort()
  proc <- processx::process$new(file.path(R.home("bin"),"Rscript"),
            c("--vanilla","expo/launch.R"),
            env=c("current",EXPO_PORT=as.character(port),EXPO_BROWSER="no"),
            stdout="|",stderr="|",cleanup_tree=TRUE)
  on.exit(if(proc$is_alive()) proc$kill_tree(),add=TRUE)
  url <- sprintf("http://127.0.0.1:%d",port)
  request <- function(path) curl::curl_fetch_memory(paste0(url,path),
                handle=curl::new_handle(proxy="",connecttimeout=1L,timeout=10L))
  html <- NULL
  for(i in seq_len(100L)) {
    if (!proc$is_alive()) stop(paste(proc$read_all_error_lines(),collapse="\n"))
    reply <- try(request("/"),silent=TRUE)
    if(!inherits(reply,"try-error")) {
      stopifnot(reply$status_code==200L)
      html <- rawToChar(reply$content)
      break
    }
    Sys.sleep(.2)
  }
  stopifnot(!is.null(html),grepl("TESS Explorer",html,fixed=TRUE))
  for(id in c("star","lab","algorithms","drift","events","findings","evidence"))
    stopifnot(grepl(sprintf('data-value="%s"',id),html,fixed=TRUE))
  refs <- regmatches(html,gregexpr('(?:src|href)="[^"]+\\.(?:css|js)(?:\\?[^"]*)?"',html,perl=TRUE))[[1]]
  paths <- unique(sub('"$',"",sub('^[^"]+"',"",refs)))
  stopifnot(length(paths)>0,!any(grepl("^(?:[a-z]+:|//)",paths,perl=TRUE)))
  for(path in paths) {
    asset <- request(paste0("/",sub("^/","",path)))
    stopifnot(asset$status_code==200L,length(asset$content)>0)
  }
  cat("PASS launch.R, seven tabs and",length(paths),"local browser assets.\n")
})
