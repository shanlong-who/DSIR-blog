# Can I call this a 2025 table? Checking five health indicators in R
# https://shanlong-who.github.io/DSIR-blog/posts/latest-year/
# Tested with R 4.6.2 and DSIR 1.1.2. The plot uses ggplot2.
# Original data and reuse terms are in the provider, source_url and terms columns.
library(ggplot2)
library(DSIR)

url <- paste0(
  "https://shanlong-who.github.io/dsir-country-profile/",
  "field-kit/reports/LAO/observations.csv"
)
x <- read.csv(url, na.strings = c("", "NA"), encoding = "UTF-8")

stopifnot(
  all(x$iso3 == "LAO"),
  !anyDuplicated(x[c("source_id", "year")])
)
by.series <- split(x, x$source_id)

check_end <- function(d, last.year) {
  check <- dsir_preflight(
    d, value = "estimate", start = 2020, end = last.year,
    method = "endpoint", scale = "identity"
  )
  check$results$missing_end
}

vapply(by.series, check_end, logical(1), last.year = 2025)

available_years <- function(d) {
  d$year[is.finite(d$estimate)]
}

years <- lapply(by.series, available_years)
shared <- Reduce(intersect, years)
if (!length(shared)) stop("No year covers every series.")
common.year <- max(shared)

latest <- do.call(rbind, lapply(by.series, function(d) {
  d[d$year == max(available_years(d)), ]
}))
snapshot <- subset(x, year == common.year)
cols <- c("indicator", "year", "estimate", "unit")
print(latest[cols], row.names = FALSE, digits = 4)
print(snapshot[cols], row.names = FALSE, digits = 4)

mcv2 <- subset(x, source_id == "IM_MCV2")
coverage <- setNames(mcv2$estimate, mcv2$year)
stopifnot(all(is.finite(coverage[c("2023", "2024", "2025")])))
diff(coverage[c("2023", "2024", "2025")])

# Optional figure for the Field Kit 1.0.1 example. Save to a new working directory.
if (file.exists("years.png")) stop("Choose a folder without an existing years.png.")
plot_data <- function(x) {
  z <- subset(x, year >= 2023 & year <= 2025)
  z$row <- 6 - match(z$source_id, c("IM_MCV2","IM_DTP3","CME_MRY0T4","CME_MRM0","SH.TBS.INCD"))
  z$label <- ifelse(is.na(z$estimate), "Missing",
    ifelse(z$row > 3, paste0(z$estimate,"%"), ifelse(z$row==1,as.character(z$estimate),sprintf("%.1f",z$estimate))))
  z$col <- z$year - 2022
  z$shade <- ifelse(is.na(z$estimate),"#f3eee6",ifelse(z$year==2024,"#045c62","#e2f1ef"))
  z$ink <- ifelse(is.na(z$estimate),"#795337",ifelse(z$year==2024,"white","#114749"))
  labels <- c("Measles, second dose","DTP, third dose","Under-five mortality","Neonatal mortality","TB incidence")
  units <- c("Vaccination coverage","Vaccination coverage","Per 1,000 live births","Per 1,000 live births","Per 100,000 people per year")
  p <- ggplot(z,aes(col,row)) +
    geom_tile(aes(fill=I(shade)),width=.94,height=.92) +
    geom_text(aes(label=label,color=I(ink)),fontface="bold",size=5.3) +
    annotate("text",x=-1.34,y=5:1+.12,label=labels,size=4.4,hjust=0,fontface="bold",colour="#13354a") +
    annotate("text",x=-1.34,y=5:1-.2,label=units,size=3.35,hjust=0,colour="#4a616f") +
    annotate("text",x=1:3,y=5.82,label=2023:2025,size=5.1,fontface="bold",colour="#13354a") +
    annotate("text",x=-1.34,y=5.82,label="LAO PDR",size=4.4,hjust=0,fontface="bold",colour="#045c62") +
    coord_cartesian(xlim=c(-1.38,3.5),ylim=c(.5,6.15),expand=FALSE)+
    labs(x=NULL,y=NULL,title="Only two of five indicators reach 2025",caption="DSIR Field Kit 1.0.1   /   WHO–UNICEF WUENIC, UN IGME and WHO via the World Bank") +
    theme_dsi(grid="none")+
    theme(axis.line.x=element_blank(),axis.line.y=element_blank(),axis.title=element_blank(),axis.text=element_blank(),axis.line=element_blank(),axis.ticks=element_blank(),
      plot.title=element_text(size=19,face="bold",colour="#13354a",hjust=0,margin=margin(b=9)),
      plot.caption=element_text(size=9.3,colour="#4a616f",hjust=0,margin=margin(t=9)),
      plot.margin=margin(17,19,13,19),plot.background=element_rect(fill="white",colour=NA))
  ggsave("years.png",p,width=8.7,height=5.45,dpi=180,bg="white")
}
plot_data(x)
