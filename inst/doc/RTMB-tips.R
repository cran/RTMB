## ----setup, include=FALSE, message=FALSE--------------------------------------
##library(knitr)
library(RTMB)
set.seed(1)
formals(MakeADFun)$silent <- TRUE

## ----benchmark, echo=FALSE----------------------------------------------------
library(microbenchmark)
set.seed(101)

## Loops *must* be fairly long for the caller overhead to vanish
x <- rnorm(1e5)
y <- rnorm(1e5)

## Benchmark functions *must* return something, or RTMB will optimize it all away!
f1_vect <- function(p) {
  sum(p*x+y)
}
f1_forloop <- function(p) {
  z <- 0
  for (i in seq_along(x)) {
    z = z + p*x[i] + y[i]
  }
  z
}

f1_vect_RTMB <- MakeADFun(f1_vect, c(p=1))
f1_forloop_RTMB <- MakeADFun(f1_forloop, c(p=1))

old <- TapeConfig()
TapeConfig(vectorize="enable")
f1_vect_RTMB2 <- MakeADFun(f1_vect, c(p=1))
invisible(TapeConfig(old))

## RTMB *must* be given a new argument for each eval, or it will just return the previous value!
if (requireNamespace("microbenchmark")) {
  mm <- microbenchmark(vect = f1_vect(rnorm(1)),
                       vect_RTMB = f1_vect_RTMB$fn(rnorm(1)),
                       vect_RTMB2 = f1_vect_RTMB2$fn(rnorm(1)),
                       forloop = f1_forloop(rnorm(1)),
                       forloop_RTMB = f1_forloop_RTMB$fn(rnorm(1)),
                       times = 100L)
}

## ----benchmark-plot, echo = FALSE, fig.width = 8, fig.height = 6, message=FALSE----
if (exists("mm") && requireNamespace("tinyplot")) {
  par(las=1)
  mm2 <- transform(as.data.frame(mm), ntime = time/1000,
                   expr = factor(expr,
                                 levels = c("vect", "vect_RTMB2", "vect_RTMB",
                                            "forloop_RTMB", "forloop"),
                                 labels = c("vectorized\nnative R",
                                            "TapeConfig\nRTMB",
                                            "vectorized\nRTMB",
                                            "for loop\nRTMB",
                                            "for loop\nnative R"))
                   )
  tinyplot::tinyplot(ntime ~ expr,
                     data = mm2, type = "violin", log = "y",
                     trim = TRUE, joint.bw = FALSE,
                     xlab = "",
                     ylab = "time (microseconds)")

}

## ----avail, echo=FALSE, results='asis'----------------------------------------
allMethods <- function() {
  x <- format(methods(class="advector"))
  x <- setdiff(x, c("Math","Ops","Summary","Complex"))
  x <- structure(rep(TRUE, length(x)), names=x)
  avail1 <- function(name) { inherits(try(MakeTape( match.fun(name) , 1 ), silent=TRUE), "Tape") }
  avail2 <- function(name) { inherits(try(MakeTape( function(x)match.fun(name)(x[1],x[2]) , 1:2 ), silent=TRUE), "Tape") }
  x1 <- sapply(getGroupMembers("Math"), avail1)
  x2 <- sapply(getGroupMembers("Arith"), avail2)
  x3 <- sapply(getGroupMembers("Summary"), avail1)
  y <- c(x,x1,x2,x3)
  sort(unique(names(y)[y]))
}
extract_help_title <- function(func_name, pkg = NULL) {
  # Find the path to the help file
  help_info <- help(func_name, package = if (is.null(pkg)) NULL else pkg)
  if (length(help_info) == 0) {
    stop("Help page not found for '", func_name, "'.")
  }
  # Load the raw .Rd object
  rd_file <- utils:::.getHelpFile(as.character(help_info))
  # Prepare the Rd object and extract tags
  prepared_rd <- tools:::prepare_Rd(rd_file)
  tags <- sapply(prepared_rd, attr, "Rd_tag")
  # Extract the text matching the \title tag
  title_block <- prepared_rd[tags == "\\title"][[1]]
  # Clean up and combine text fragments into a single string
  title_text <- paste(as.character(title_block), collapse = "")
  title_text <- trimws(gsub("\\s+", " ", title_text))
  title_text <- gsub("c\\(.*\\)","",title_text)
  title_text <- gsub("list\\((.*)\\)","\\1",title_text)
  return(title_text)
}
x <- allMethods()
## Manually add what's missing
x <- c(x, "Vectorize", "integrate", "uniroot")
y <- sapply(x,function(x)extract_help_title(x, c("base","stats","methods")))
## Could be the basis of a nice table with header: Functions  Description
y <- sapply(split(x,y), paste, collapse=", ")
df <- data.frame(Description=names(y), Function=y)
## reorder
i <- c(grep("Distribution", df$Description),
       grep("Arithmetic", df$Description),
       grep("Logarithm", df$Description),
       grep("Trigonom", df$Description),
       grep("Hyperbol", df$Description),
       grep("Math", df$Description),
       grep("Function", df$Description),
       grep("Vector", df$Description),
       grep("Matrix", df$Description),
       grep("Decomposition", df$Description)
       )
i <- unique(i)
df <- rbind(df[i,], df[-i,])
rownames(df) <- NULL
knitr::kable(df)

