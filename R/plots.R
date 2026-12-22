


plot_all <- function(journal = "EJ",refresh = FALSE,write = FALSE,ndays = 30,hz_window = 7){

    print("plotting")
    # load correct data
    li = read_sheet(journal,refresh = refresh)
    # ndays    = width (days) of the arrival-date bins used for the trend lines
    # hz_window = rolling-mean window (obs) for the rejection-hazard curves
    cl = clean_list(li,journal = journal,ndays = ndays,hz_window = hz_window)

    # width and height
    w1 = 8
    h1 = 6

    # width and height narrower
    w2 = 5
    h2 = 5

    # output folder: set RES_REPORTS_DIR (e.g. in ~/.Renviron) to override the default
    reports_dir = Sys.getenv("RES_REPORTS_DIR", file.path("~","git","EJData","reports"))
    path = file.path(reports_dir,journal,"images")
    dir.create(path, recursive = TRUE, showWarnings = FALSE)


    out = list()
    out$proctime_iters = plot_proctime(cl$iterations)
    out$rejection_hazard = plot_hazard(cl$iteration_hazard)

    tab = cl$iterations[, .(iterations_paper = iterations_paper[1]), by = ms][, .N,  by = iterations_paper]
    out$iter_paper_bar = ggplot(tab, aes(x = iterations_paper, y = N)) +
        ggplot2::geom_col(fill = res_cols[["gold"]], width = 0.7) +
        ggplot2::labs(x = "Iterations per paper", y = "Number of papers",
                      title = "Iterations per Paper") +
        theme_res()


    out$proctime_papers = plot_proctime(cl$papers,by = "Paper")

    hpi = plot_hours_iters_paper(cl)
    out$hours_iteration = hpi$hours_i
    out$hours_paper = hpi$hours_p
    out$iters_paper = hpi$iters_p

    out$data_statements = plot_DS(li)

    out$software_ts = plot_software(cl)
    out$software_share = plot_software_share(cl)

    if (write){
        ggplot2::ggsave(file.path(path,"proctime_iters.png"),
                        plot = out$proctime_iters, width = w1, height=h1)
        ggplot2::ggsave(file.path(path,"hazard.png"),
                        plot = out$rejection_hazard, width = w1, height=h1)
        ggplot2::ggsave(file.path(path,"iters_paper_bar.png"),
                        plot = out$iter_paper_bar, width = w1, height=h1)

        ggplot2::ggsave(file.path(path,"proctime_papers.png"),
                        plot = out$proctime_papers, width = w1, height=h1)
        ggplot2::ggsave(file.path(path,"hours_iter.png"),
                        plot = out$hours_iteration, width = 7, height=h1)
        ggplot2::ggsave(file.path(path,"hours_paper.png"),
                        plot = out$hours_paper, width = 7, height=h1)
        ggplot2::ggsave(file.path(path,"iters_paper.png"),
                        plot = out$iters_paper, width = 7, height=h1)
        ggplot2::ggsave(file.path(path,"datastatements.png"),
                        plot = out$data_statements, width = w2, height=h2)
        ggplot2::ggsave(file.path(path,"software.png"),
                        plot = out$software_ts, width = 10, height = h1)
        ggplot2::ggsave(file.path(path,"software_share.png"),
                        plot = out$software_share, width = w1, height = h1)

    }

    out
}

plot_trends <- function(x){
    n = x[, .(Papers = length(unique(ms)),Iterations = .N),
          by = .(quarter = zoo::as.yearqtr(arrival_date))]

    l = list()
    l$p1 = ggplot2::ggplot(melt(n, id.vars = "quarter",value.name = "Count"), aes(x = quarter , y = Count )) +
        ggplot2::geom_point(colour = res_cols[["slate"]], size = 0.9) +
        ggplot2::geom_line(colour = res_cols[["gold"]], linewidth = 1) +
        ggplot2::facet_wrap(~variable) + theme_res()

    n[ , Iterations_Paper := Iterations / Papers]
    l$p2 = ggplot2::ggplot(n, aes(x = quarter , y = Iterations_Paper )) +
        ggplot2::geom_point(colour = res_cols[["slate"]], size = 0.9) +
        ggplot2::geom_line(colour = res_cols[["gold"]], linewidth = 1) + theme_res()

}

date_labeller <- function(start = "2020-01-01", stop = Sys.Date()){
    # one break per year, anchored on 1 January so a "2021" label sits at the year start
    seq(as.Date(paste0(format(as.Date(start), "%Y"), "-01-01")), as.Date(stop), by = "1 year")
}

# shared arrival-date axis: yearly labels, overlapping labels dropped
date_axis <- function(first_date, name = "Arrival Date"){
    ggplot2::scale_x_date(name, limits = c(as.Date(first_date), NA),
                          breaks = date_labeller(start = first_date), date_labels = "%Y",
                          guide = ggplot2::guide_axis(check.overlap = TRUE))
}

#' give clean_list
plot_hours_iters_paper <-function(x){
    first_date = firstdate(x$iterations)

    stopifnot(is.list(x))
    l = list()
    ii = x$iterations[ ,list(hours_smooth = mean(hours_spent, na.rm= TRUE)), by = date_bin]

    date_scales = date_axis(first_date)
    # editor changeovers
    vlines = list(res_vline(as.Date("2023-07-01")), res_vline(as.Date("2025-07-01")))
    pts    = ggplot2::geom_point(size = 0.6, colour = res_cols[["slate"]], alpha = 0.35)

    l$hours_i = ggplot2::ggplot(x$iterations, aes(x = arrival_date, y = hours_spent)) +
        pts +
        ggplot2::geom_line(data = ii, aes(x = date_bin, y = hours_smooth),
                           linewidth = 1.1, colour = res_cols[["gold"]]) +
        theme_res() +
        ggplot2::labs(title = "Hours per Iteration", y = "Hours") +
        date_scales +
        ggplot2::coord_cartesian(ylim = c(0, 10)) +
        vlines

    pp = x$papers[ ,.(hours_spent = mean(hours_spent, na.rm= TRUE)), by = date_bin]

    ip = x$papers[,.(iters_paper = mean(iterations_paper, na.rm= TRUE)), by = date_bin]


    l$hours_p = ggplot2::ggplot(x$papers, aes(x = arrival_date, y = hours_spent)) +
        pts +
        ggplot2::geom_line(data = pp, aes(x = date_bin, y = hours_spent),
                           linewidth = 1.1, colour = res_cols[["gold"]]) +
        theme_res() +
        ggplot2::labs(title = "Hours per Paper", y = "Hours") +
        date_scales +
        ggplot2::coord_cartesian(ylim = c(0, 20)) +
        vlines

    l$iters_p = ggplot2::ggplot(x$papers, aes(x = arrival_date, y = iterations_paper)) +
        pts +
        ggplot2::geom_line(data = ip, aes(x = date_bin, y = iters_paper),
                           linewidth = 1.1, colour = res_cols[["gold"]]) +
        theme_res() +
        ggplot2::labs(title = "Iterations per Paper", y = "Iterations") +
        date_scales +
        vlines


    l
}

firstdate <- function(x,def_init = "2020-01-01"){
    max(as.Date(def_init),x[, min(arrival_date,na.rm = TRUE)])
}


plot_proctime <- function(x, by = "Iteration"){

    first_date = firstdate(x)

    if (by == "Iteration"){
        labs = c("Assignment","Replication","Decision", "Resubmission")
        mr = data.table::melt(x, id.vars = c("arrival_date","date_bin","ms","round"),
                              measure.vars = c("time_assign",
                                               "cumtime_replication",
                                               "cumtime_decision",
                                               "cumtime_resubmission"),
                              value.name =  "Days")
        mr = mr[Days < 50 & arrival_date > "2020-01-01" & Days >= 0]
        write.csv(mr, "cumulativestats.csv", row.names = FALSE)
        # collapsed
        mr_col = mr[,lapply(.SD,mean,na.rm = TRUE), by = .(date_bin, variable),.SDcols = "Days"]

        hline_v = 15



    } else {
        # by paper
        labs = c("Assignment","Replication","Decision", "Resubmission")
        mr = data.table::melt(x, id.vars = c("arrival_date","date_bin","ms"),
                              measure.vars = c("time_assign_paper",
                                               "time_replication_paper",
                                               "time_decision_paper",
                                               "time_resubmission_paper"),
                              value.name =  "Days")
        mr = mr[Days < 60 & arrival_date > max("2020-01-01",mr[, min(arrival_date,na.rm = TRUE)], na.rm = TRUE) & Days >= 0]

        write.csv(mr, "paperstats.csv", row.names = FALSE)
        # collapsed
        mr_col = mr[,lapply(.SD,mean,na.rm = TRUE), by = .(date_bin, variable),.SDcols = "Days"]
        hline_v = 25

    }
    p = ggplot2::ggplot(mr, aes(x = arrival_date, y = Days, color = variable)) +
        ggplot2::geom_point(size = 0.5, alpha = 0.25) +
        ggplot2::geom_line(data = mr_col, aes(x = date_bin, y = Days, color = variable),
                           linewidth = 1.4)

    #days
    days = p +
        scale_colour_res(type = "sequential", name = "Time until:", labels = labs) +
        date_axis(first_date) +
        res_vline(as.Date("2023-07-01")) +
        res_vline(as.Date("2025-07-01")) +
        ggplot2::geom_hline(yintercept = hline_v, linetype = "dashed",
                            colour = res_cols[["brick"]], linewidth = 0.6) +
        ggplot2::scale_y_continuous(breaks = c(0, 15, 20, 25, 40, 60)) +
        ggplot2::labs(title = glue::glue("Processing Time by {by}"),
                      subtitle = "Points: individual observations · lines: binned means") +
        ggplot2::guides(colour = ggplot2::guide_legend(override.aes = list(linewidth = 2, alpha = 1))) +
        theme_res()

    days
}

pretty_software <- c(stata = "Stata", R = "R", python = "Python", matlab = "MATLAB",
                     GAMS = "GAMS", ArcGIS_QGIS = "ArcGIS / QGIS", fortran = "Fortran",
                     cpp = "C++", mathematica = "Mathematica", julia = "Julia",
                     excel = "Excel", SAS = "SAS", dynare = "Dynare", ztree = "z-Tree",
                     GAUSS = "GAUSS", Other = "Other")

pct_lab <- function(x) paste0(round(100 * x), "%")

#' Software used over time: one small panel per language
#'
#' Each panel shows that language's share of completed papers per year (gold),
#' with every other language drawn faintly behind it for context. Panels are
#' ordered by overall share and titled with it.
plot_software <- function(cl, n_max = 8){
    # one row per completed paper (final round), one logical column per language
    pp = data.table::copy(list_software(cl)$papers)
    pp[, year := floor(as.numeric(completed_quarter))]
    pp = pp[year >= 2020]
    vars = intersect(names(pretty_software), names(pp))
    # yearly shares: quarters are too few papers to read on a slide
    l = data.table::melt(pp, id.vars = "year", measure.vars = vars,
                         variable.name = "software", variable.factor = FALSE)
    yr = l[, .(share = mean(value, na.rm = TRUE)), by = .(year, software)]

    overall = l[, .(overall = mean(value, na.rm = TRUE)), by = software][order(-overall)]
    keep = head(overall[overall > 0, software], n_max)
    yr = yr[software %in% keep]
    labs = overall[software %in% keep,
                   paste0(pretty_software[software], " (", pct_lab(overall), ")")]
    names(labs) = keep
    yr[, panel := factor(labs[software], levels = labs)]

    bg = data.table::copy(yr)[, grp := software][, panel := NULL]

    ggplot2::ggplot(yr, aes(x = year, y = share)) +
        ggplot2::geom_line(data = bg, aes(group = grp), colour = res_cols[["grid"]],
                           linewidth = 0.6) +
        ggplot2::geom_area(fill = res_cols[["gold"]], alpha = 0.18) +
        ggplot2::geom_line(colour = res_cols[["gold"]], linewidth = 1.3) +
        ggplot2::geom_point(colour = res_cols[["black"]], size = 1.4) +
        ggplot2::facet_wrap(~panel, ncol = 4) +
        ggplot2::scale_y_continuous("Share of completed papers", labels = pct_lab,
                                    expand = ggplot2::expansion(mult = c(0, 0.05))) +
        ggplot2::scale_x_continuous("Year completed", breaks = function(x) seq(ceiling(x[1]), floor(x[2]), by = 2)) +
        ggplot2::labs(title = "Software Used Over Time",
                      subtitle = glue::glue("Share of completed packages using each language, by year ",
                                            "(N = {nrow(pp)} papers; overall share in brackets)")) +
        theme_res() +
        ggplot2::theme(panel.spacing.x = ggplot2::unit(1.2, "lines"))
}

#' Overall software shares as a ranked horizontal bar chart
plot_software_share <- function(cl){
    dd = data.table::copy(list_software(cl)$table)
    dd[, label := ifelse(Software %in% names(pretty_software), pretty_software[Software], Software)]
    # keep "Other" at the bottom regardless of size
    lev = c(dd[Software == "Other", label], rev(dd[Software != "Other", label]))
    dd[, label := factor(label, levels = lev)]
    dd[, fill := ifelse(Software == "Other", "other", "main")]

    ggplot2::ggplot(dd, aes(x = Proportion, y = label, fill = fill)) +
        ggplot2::geom_col(width = 0.7, show.legend = FALSE) +
        ggplot2::geom_text(aes(label = pct_lab(Proportion)), hjust = -0.15,
                           colour = res_cols[["ink"]], size = 4) +
        ggplot2::scale_fill_manual(values = c(main = res_cols[["gold"]], other = res_cols[["grey"]])) +
        ggplot2::scale_x_continuous("Share of completed papers", labels = pct_lab,
                                    expand = ggplot2::expansion(mult = c(0, 0.12))) +
        ggplot2::labs(y = NULL, title = "Software Used",
                      subtitle = "Packages can use more than one language, so shares sum to more than 100%") +
        theme_res() +
        ggplot2::theme(panel.grid.major.y = ggplot2::element_blank(),
                       axis.text.y = ggplot2::element_text(size = 12, colour = res_cols[["black"]]))
}

#' share of software used
#'
list_software <- function(clean_list){
    y = clean_list$iterations

    x = y[(completed), .(date_completed, software,ms,round)]
    x[, final := round == max(round), by = ms]
    x = x[(final)]

    x[ , stata := grepl("STATA", software, ignore.case = TRUE)]
    x[ , R := grepl("\\bR\\b|RSTUDIO|RSTAN", software, ignore.case = TRUE)]
    x[ , python := grepl("PYTHON", software, ignore.case = TRUE)]
    x[ , matlab := grepl("MATLAB", software, ignore.case = TRUE)]
    x[ , GAMS := grepl("GAMS", software, ignore.case = TRUE)]
    x[ , ArcGIS_QGIS := grepl("ARCGIS|QGIS", software, ignore.case = TRUE)]
    x[ , fortran := grepl("FORTRAN", software, ignore.case = TRUE)]
    x[ , cpp := grepl("C\\+\\+", software, ignore.case = TRUE)]
    x[ , mathematica := grepl("MATHEMATICA|WOLFRAM", software, ignore.case = TRUE)]
    x[ , julia := grepl("JULIA", software, ignore.case = TRUE)]
    x[ , excel := grepl("EXCEL", software, ignore.case = TRUE)]
    x[ , SAS := grepl("SAS", software, ignore.case = TRUE)]
    x[ , dynare := grepl("DYNARE", software, ignore.case = TRUE)]
    x[ , ztree := grepl("ZTREE|Z\\-TREE", software, ignore.case = TRUE)]
    x[ , GAUSS := grepl("GAUSS", software, ignore.case = TRUE)]

    x[, completed_quarter := zoo::as.yearqtr(date_completed)]
    x[ , software :=NULL]
    x[ , date_completed :=NULL]
    x[ , ms :=NULL]
    x[ , round :=NULL]

    # overall proportions
    d = x[, lapply(.SD, mean,na.rm = TRUE), .SDcols = stata:ztree]
    dd = data.table(Proportion = t(d), Software = names(d))
    data.table::setnames(dd, "Proportion.V1", "Proportion")

    # cutoff other
    if (clean_list$journal == "EJ") {
        cutoff = 0.006
    } else {
        cutoff = 0.0125
    }

    others = data.table(Proportion = dd[Proportion < cutoff, sum(Proportion)], Software = "Other")
    if (others[,Proportion > 0]){
        dd = rbind(dd, data.table(Proportion = dd[Proportion < cutoff, sum(Proportion)], Software = "Other"))
        dd = dd[Proportion >= cutoff]
        dd = dd[order(Proportion, decreasing = TRUE)]
        dd = rbind(dd[-which(Software == "Other")], dd[which(Software == "Other")])
    } else {
        dd = dd[Proportion > 0]
    }

    dd[, Proportion := round(Proportion, 3)]

    # time series of software
    x[ , final := NULL]
    ts = x[, lapply(.SD, mean,na.rm = TRUE), by = completed_quarter]

    data.table::setcolorder(dd, neworder = c("Software","Proportion"))
    data.table::setorder(dd, -Proportion)
    list(table = dd, time_series = ts, papers = x)
}

#' Plot Data Statements
#'
plot_DS <- function(x){

    # group sub cases of DS together somehow:
    x[, ds_A := grepl("^[^(T|S|P)]*[A][^(T|S|P)]*$", data_statement)]
    x[, ds_AS := grepl("^[^(P|T)]*A[^(P|T)]*$", data_statement) * grepl("^[^(P|T)]*S[^(P|T)]*$", data_statement)]
    x[, ds_AT := grepl("^[^(P|S)]*A[^(P|S)]*$", data_statement) * grepl("^[^(P|S)]*T[^(P|S)]*$", data_statement)]
    x[, ds_T := grepl("^[^(A|S|P)]*[T][^(A|S|P)]*$", data_statement)]
    x[, ds_P := grepl("P", data_statement)]  # any P
    # x[, ds_AP := grepl("^[^(P|T)]*A[^(P|T)]*$", data_statement) * grepl("^[^(P|T)]*S[^(P|T)]*$", data_statement)]
    # x[, ds_ATS := grepl("A", data_statement) * grepl("S", data_statement) * grepl("T", data_statement)]
    # x[, ds_ATP := grepl("A", data_statement) * grepl("P", data_statement) * grepl("T", data_statement)]

    x[, completed := status %in% c("AP","NT", "P", "p"), by = ms]
    x[, arrival_quarter := zoo::as.yearqtr(arrival_date)]

    pd = x[(completed), lapply(.SD, mean,na.rm = TRUE), by = arrival_quarter,.SDcols = ds_A:ds_P]
    m = data.table::melt(pd, id.vars = "arrival_quarter", value.name = "Share")

    facet_names = c(
        ds_A = "Data 100% Available",
        ds_AS = "Some Data, Some Simulation",
        ds_AT = "Some Data, Some Temp. Access",
        ds_T = "Temp. Access Only",
        ds_P = "Partial Replication Only"

    )
    ggplot2::ggplot(m, aes(x = arrival_quarter, y = Share)) +
        ggplot2::geom_line(colour = res_cols[["gold"]], linewidth = 0.9) +
        ggplot2::facet_wrap(~variable, ncol = 1, labeller = ggplot2::as_labeller(facet_names)) +
        ggplot2::labs(x = "Arrival quarter", title = "Data Statements Over Time") +
        theme_res()
}



plot_hazard <- function(x){
    x[, round := factor(sround)]
    x[, arrival_date := as.Date(arrival_date)]

    m = x[, .(mh = mean(hazard_smooth, na.rm = TRUE)),by = round]

    ggplot2::ggplot(x, aes(x = arrival_date, y = hazard_smooth, color = round)) +
        ggplot2::geom_line(linewidth = 0.5, alpha = 0.5) +
        ggplot2::geom_line(aes(y = ave(hazard_smooth, round, FUN = function(x){mean(x,na.rm = TRUE)})),
                           linewidth = 1.1) +
        res_vline(as.Date("2023-07-01")) +
        res_vline(as.Date("2025-07-01")) +
        scale_colour_res(type = "qualitative", name = "Round") +
        ggplot2::labs(x = "Arrival date", y = "Rejection hazard",
                      title = "Rejection Hazard by Round of Iteration") +
        theme_res()

}
