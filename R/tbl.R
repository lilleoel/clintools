# ==== DOCUMENTATION ====

#' Create a table (tbl)
#'
#' `tbl()` is a function which create a dataframe, which can be copied directly into
#' word or presented in as a summary table.
#'
#' @name tbl
#'
#' @usage tbl(df,strata,vars,render.numeric,
#' render.factor, tests, test.vars, paired,
#'    digs_n,digs_f, digs_p, digs_s,
#'    only_stats, strata.fixed, strata.random,
#'    time.to, present.missing, conf.level,
#'    zeroonetoyn,
#'    markdown, caption, rd, nnt, nnt.adverse, mcid, mcid.sd, mcid.note, fast)
#'
#' @param df dataframe. (`df`)
#' @param strata Column name of stratification (`string`)
#' @param vars Column names of variables of interest (`list`)
#' @param render.numeric list of presentation of numeric variables (`list`)
#' @param render.factor presentation of factors, with `simple` removing one factor when only two exists
#' @param tests list of tests carried out, currently the following works: `t.test`, `wilcox.test`, `fisher.test`, `auc`, `lm`, and `glm`. (`list`)
#' @param test.vars a list of variable names from vars, where analyses should be carried out. If left NA all variable will be analysed (`list`)
#' @param paired if tests should be paired (`boolean`)
#'
#' @param digs_n digits for numeric (`numeric`)
#' @param digs_f digits for factors (`numeric`)
#' @param digs_p digits for p-values (`numeric`)
#' @param digs_s digits for statistics (`numeric`)
#' @param only_stats if only stats should be presented (`booolean`)
#'
#' @param strata.fixed list of columns which should be used as fixed stratification (`list`)
#' @param strata.random list of columns which should be used as random stratification (`list`)
#' @param time.to Column name of the time column for cox regression (`list`)
#' @param present.missing default is dynamic where non-missing variables are not presented. `FALSE` removes missingness from presentation.
#' @param conf.level confidence intervals which should be presented (`numeric`).
#' @param zeroonetoyn for factor variables which are 0 and 1, convert them to No and Yes (`boolean`)
#' @param markdown default is true and output is pander, while false output is a dataframe (`boolean`)
#' @param caption Table caption only in use when markdown is true (`string`)
#' @param rd if risk difference should be added as an output for logistic regressions (`boolean`)
#' @param nnt if number needed to treat should be added as an output for logistic regressions (`boolean`).
#'   NNT = 1/|RD|, derived from the marginal (standardised) risk difference, rounded up to whole patients.
#'   Always positive and labelled NNTB (benefit) or NNTH (harm) for the second level of `strata`
#'   compared with the first. When the RD confidence interval includes 0, the interval is shown as
#'   in Altman (BMJ 1998): `NNTB a (NNTB b to inf to NNTH c)`. (`boolean`)
#' @param nnt.adverse if the event is undesirable (default), fewer events means benefit (NNTB).
#'   Set to `FALSE` for desirable events, e.g. remission. (`boolean`)
#' @param mcid minimal clinically important difference for numeric variables. `FALSE` (default)
#'   shows no column. `TRUE` shows SD/2 of each numeric variable.
#'   A named list, e.g. `list("GSI (short)" = 0.3, "GSI (long)" = "GSI (baseline)")`, sets
#'   defined values (numeric) or uses SD/2 of another column (character, e.g. baseline, as
#'   recommended by Norman et al. Med Care 2003;41:582-92); variables not in the list get SD/2.
#'   Values calculated as SD/2 are marked with *. (`boolean` or `list`)
#' @param mcid.sd which participants the SD for SD/2 is calculated from: `"pooled"` (default,
#'   both groups) or `"control"` (first level of `strata` only). (`string`)
#' @param mcid.note footnote shown below the table when at least one MCID is calculated as SD/2.
#'   `NULL` (default) uses a standard text citing Norman et al. (Med Care 2003); any string replaces it.
#'   With `markdown = TRUE` it is printed under the table. With `markdown = FALSE` it is kept as
#'   `attr(x, "note")`, survives `rbind()` of several tables, and is printed by `pander::pander()`. (`string`)
#' @param fast If TRUE, uses faster but less exact estimation: glmer is fitted once with
#'   nAGQ = 0 and no derivative checks, and Wald confidence intervals replace profile
#'   likelihood intervals for glm and lmer. Use for exploration; use FALSE for final results. (`boolean`)
#'
#' @return Returns summarised information in dataframe.
#'
#' @examples
#' \dontrun{
#'    hmm <- tbl(df,strata="group",
#'    vars = c("Gestational Age at birth","Maternal preeclampsia"),
#'    tests=c("wilcox.test","glm"),only_stats=F,strata.random = "site",
#'    markdown=F)
#'    pander::pander(hmm, keep.line.breaks = TRUE,split.tables=Inf, row.names = F)
#' }
#'
#' @importFrom stats as.formula na.omit reshape t.test lm fisher.test quasipoisson dbinom pbinom
#' @importFrom parameters p_value
#' @importFrom pROC auc ci.auc
#' @importFrom lme4 lmer glmer fixef glmerControl
#' @importFrom pander pander
#' @export
#
# ==== FUNCTION ====
#
# strata = NULL;
# render.numeric = c("median [IQR]","mean (%CI)");
# render.factor = "simple"; tests = NA; test.vars = NA; paired = F;
# digs_n = 2; digs_f = 1; digs_p = 3; digs_s = 2;
# only_stats = F; strata.fixed = NA; strata.random = NA;
# time.to = NA; present.missing = "dynamic"; conf.level = 0.95;
# zeroonetoyn =T
# markdown=T; caption=""
#
# strata="group"
# vars = c("Primary outcome")
# tests=c("glm")
# strata.random = "site"
# rd = F



tbl <- function(df,strata = NULL,vars,
             render.numeric = c("median [IQR]","mean (%CI)"),
             render.factor = "simple", tests = NA, test.vars = NA, paired = F,
             digs_n = 2, digs_f = 1, digs_p = 3, digs_s = 2,
             only_stats = F, strata.fixed = NA, strata.random = NA,
             time.to = NA, present.missing = "dynamic", conf.level = 0.95,
             zeroonetoyn = T,
             markdown=T, caption="",
             rd=T, nnt=F, nnt.adverse=T, mcid=F, mcid.sd="pooled",
             mcid.note=NULL,
             fast=F){
d <- df
note <- NULL

if(!is.null(strata)){
   d[[strata]] <- as.factor(d[[strata]])
   strata_list <- levels(d[[strata]])
   strata_list <- strata_list[strata_list != ""]
}else{
   strata_list <- "Overall"
}
if(!isFALSE(present.missing)) render.numeric <- c(render.numeric,"missing")

tbl <- NULL
# SUMMARY ----

#   HELPER
numsum <- function(x,ci){
   if(class(x) %in% c("numeric","integer")){
      out <- NULL
      out$number = length(na.omit(x))
      out$missing = paste0(sum(is.na(x))," (",round(sum(is.na(x))/length(x)*100,1),"%)")
      out$mean = mean(x,na.rm=T)
      out$sd = sd(x,na.rm=T)
      out$lcl = tryCatch(
         t.test(na.omit(x), conf.level = conf.level)$conf.int[[1]],
         error = function(e) NA
      )

      out$ucl = tryCatch(
         t.test(na.omit(x), conf.level = conf.level)$conf.int[[2]],
         error = function(e) NA
      )
      out$median = median(x,na.rm=T)
      out$min = quantile(x,na.rm=T)[["0%"]]
      out$max = quantile(x,na.rm=T)[["100%"]]
      out$q1 = quantile(x,na.rm=T)[["25%"]]
      out$q3 = quantile(x,na.rm=T)[["75%"]]
   }else{
      warning("Not numeric or integer as input")
   }
   return(out)
}

# NAMED VARS
if(!is.null(names(vars))){
   for(i in 1:length(vars)){
      if(nchar(names(vars)[i]) > 0){
         d[[names(vars)[i]]] <- d[[vars[i]]]
         vars[i] <- names(vars)[i]
      }
   }
}

# Convert 0 and 1 to No and Yes
if(zeroonetoyn){
   for(i in 1:length(vars)){
      if(!is.null(d[[vars[i]]]) &
         length(na.omit(unique(d[[vars[i]]]))) == 2 &
         levels(as.factor(d[[vars[i]]]))[1] == "0" &
         levels(as.factor(d[[vars[i]]]))[2] == "1" &
         class(d[[vars[i]]]) %in% c("character","factor")){
         d[[vars[i]]] <- as.factor(d[[vars[i]]])
         levels(d[[vars[i]]]) <- c("No","Yes")
      }
   }
}

# ACTUAL
for(i in vars){

   #NUMERIC
   if(class(d[[i]]) %in% c("numeric","integer")){
      for(j in render.numeric){
         tbl$var <- c(tbl$var,i)

         if(grepl("%ci",tolower(j))){
            j_full <- gsub("%ci",paste0(round(conf.level*100,digs_n),"%CI"),tolower(j))
         }else{ j_full <- j }
         tbl$var2 <- c(tbl$var2,j_full)

         for(k in strata_list){
            nmb <- j

            if(!is.null(strata)){
               dt <- d[d[[strata]] == k,]
            }else{ dt <- d }

            nmb <- gsub("iqr","q1;q3",tolower(nmb))
            nmb <- gsub("range","min to max",nmb)

            nmb <- gsub("%ci","lcl;ucl",nmb)
            vrs <- numsum(dt[[i]], ci=conf.level)

            for(l in names(vrs)){
               if(class(vrs[[l]]) %in% "numeric"){
                  nmb <- gsub(l,format(round(vrs[[l]],digs_n),nsmall=digs_n),nmb)
               }else{
                  nmb <- gsub(l,vrs[[l]],nmb)
               }
            }
            tbl[[k]] <- c(tbl[[k]],nmb)

         }
      }

      # FACTOR
   }else if(class(d[[i]]) %in% c("character","factor")){
      d[[i]] <- as.factor(d[[i]])
      if(length(levels(d[[i]])) == 2 & render.factor %in% "simple"){
         lvls <- levels(d[[i]])[[2]]
      }else{ lvls <- levels(d[[i]]) }
      if(!isFALSE(present.missing)) lvls <- c(lvls,"missing")
      for(j in lvls){
         tbl$var <- c(tbl$var,i)
         tbl$var2 <- c(tbl$var2,j)
         for(k in strata_list){
            if(is.null(strata)){
               dt <- d
            }else{
               dt <- d[d[[strata]] == k,]
            }
            if(j != "missing"){
               nmb <- sum(dt[[i]] == j & !is.na(dt[[i]]))
            }else{
               nmb <- sum(is.na(dt[[i]]))
            }
            if(!isFALSE(present.missing)){
               demonit <- nrow(dt)
            }else{
               demonit <- length(na.omit(dt[[i]]))
            }
            nmb <- paste0(nmb, " (",
                          format(round(nmb/demonit*100,digs_f),nsmall=digs_f),
                          "%)")
            tbl[[k]] <- c(tbl[[k]],nmb)
         }

      }
   }
}
tbl <- data.frame(tbl,check.names = F)

if(present.missing == "dynamic"){
   tmp <- tbl[tbl$var2 == "missing",]
   for(m in strata_list){
      tmp[[m]] <- as.numeric(gsub("[^0-9]", "",tmp[[m]]))
   }
   if(length(strata_list) < 2){
      tmp$allmiss <- tmp[,strata_list]
   }else{
      tmp$allmiss <- rowSums(tmp[,strata_list])
   }
   tbl <- tbl[!row.names(tbl) %in% row.names(tmp[tmp$allmiss == 0,]),]
}

#Add subheaders
if(length(vars) > length(unique(tbl$var))){
   tmp <- data.frame(matrix(ncol=ncol(tbl),nrow=0))
   for(i in vars){
      if(!(i %in% tbl$var)){
         i <- paste0("**",i,"**")
         i <- c(i,rep(" ",ncol(tmp)-1))
         tmp <- rbind(tmp,i)
      }else{
         tmp <- rbind(tmp,tbl[tbl$var == i,])
      }
      colnames(tmp) <- colnames(tbl)
   }
   tbl <- tmp
}

#Longify
tmp <- aggregate(tbl$var,by=list(tbl$var),length)
for(i in tmp$Group.1){
   if(all(tbl$var2[tbl$var == i] != " ")){
      if(min(which(tbl$var %in% i)) == 1){
         tbl <- rbind(c(i,rep(" ",ncol(tbl)-1)),
                      tbl[min(which(tbl$var %in% i)):nrow(tbl),])
      }else{
         tbl <- rbind(tbl[1:(min(which(tbl$var %in% i))-1),],
                      c(i,rep(" ",ncol(tbl)-1)),
                      tbl[min(which(tbl$var %in% i)):nrow(tbl),])
      }
   }
}
tbl$var[duplicated(tbl$var)] <- ""

tbl$var[tbl$var == ""] <- paste0("   ", tbl$var2[tbl$var == ""])
tbl$var2 <- NULL

# STATISTICS ----
#   HELPER
numeric2groups <- function(d,var,strata,strata_list,test,digs_s,digs_p,
                           paired,strata.fixed,strata.random,conf.level){
   out <- NULL
   if(test %in% c("t.test","wilcox.test")){
      y <- d[[var]][d[[strata]] == strata_list[1]]
      x <- d[[var]][d[[strata]] == strata_list[2]]

      if(test=="t.test") tst <- suppressWarnings(t.test(x,y,paired=paired,conf.level=conf.level))
      if(test=="wilcox.test") tst <- wilcox.test(x,y,paired=paired,conf.int = T,conf.level=conf.level)

      if(length(tst$estimate) == 2) tst$estimate <- tst$estimate[1]-tst$estimate[2]
      est <- format(round(tst$estimate[[1]],digs_s),nsmall=digs_s)
      lcl <- format(round(tst$conf.int[[1]],digs_s),nsmall=digs_s)
      ucl <- format(round(tst$conf.int[[2]],digs_s),nsmall=digs_s)

      if(test=="t.test" & paired==T) out$txt <- "paired.t.test"
      if(test=="t.test" & paired==F) out$txt <- "unpaired.t.test"
      if(test=="wilcox.test" & paired==T) out$txt <- "paired.wilcox.test"
      if(test=="wilcox.test" & paired==F) out$txt <- "unpaired.wilcox.test"

      out$estci <- paste0(est, " (",lcl,";",ucl,")")
      out$pval <- format(round(tst$p.value,digs_p),nsmall=digs_p)
   }else if(test %in% c("van.elteren") & length(strata_list) == 2){
      # outcome og gruppevariabler
      y <- d[[var]]
      g <- d[[strata]]

      # kræver en stratifikationsvariabel
      if(is.na(strata.fixed) && is.na(strata.random)){
         stop("Van Elteren kræver en stratifikationsvariabel (fx strata.fixed eller strata.random)")
      }

      block <- if(!is.na(strata.fixed)) d[[strata.fixed]] else d[[strata.random]]
      block <- as.factor(block)
      # lav data frame til coin
      dfve <- data.frame(y = y, g = g, block = block)

      # Van Elteren test (asymptotisk fordeling)
      tst <- coin::wilcox_test(y ~ g | block, data = dfve, distribution = "asymptotic")

      # Hodges–Lehmann estimat og CI
      hl <-  wilcox.test(y[g == strata_list[2]], y[g == strata_list[1]],
                         conf.int = T, conf.level = conf.level)

      est <- format(round(hl$estimate[[1]],digs_s),nsmall=digs_s)
      lcl <- format(round(hl$conf.int[[1]],digs_s),nsmall=digs_s)
      ucl <- format(round(hl$conf.int[[2]],digs_s),nsmall=digs_s)

      out$txt <- "van.elteren"
      out$estci <- paste0(est, " (", lcl, ";", ucl, ")")
      out$pval <- sprintf(paste0("%.", digs_p, "f"), round(coin::pvalue(tst), digs_p))
   }else if(test=="auc"){
      y <- d[[var]][d[[strata]] == strata_list[1]]
      x <- d[[var]][d[[strata]] == strata_list[2]]

      dfauc <- data.frame(rbind(cbind("x",x),cbind("y",y)))
      colnames(dfauc) <- c("group","val")
      dfauc$val <- as.numeric(dfauc$val)
      auctest1 <- suppressMessages(pROC::auc(dfauc$group,dfauc$val,direction="<"))
      auctest2 <- suppressMessages(pROC::auc(dfauc$group,dfauc$val,direction=">"))
      if(auctest1 < auctest2) auctest1 <- auctest2
      tst <- pROC::ci.auc(auctest1,conf.level=conf.level)

      est <- format(round(tst[[2]],digs_s),nsmall=digs_s)
      lcl <- format(round(tst[[1]],digs_s),nsmall=digs_s)
      ucl <- format(round(tst[[3]],digs_s),nsmall=digs_s)

      out$txt <- "auroc"
      out$estci <- paste0(est, " (",lcl,";",ucl,")")
      out$pval <- NA
   }else if(test %in% c("lm")){

      formel <- paste0("`",strata,"`")
      if(any(!is.na(strata.fixed))){
         formel <- paste(formel,"+",paste0("`",strata.fixed,"`",collapse=" + "))
      }
      if(!is.na(strata.random)){
         formel <- paste(formel,"+",paste0("(1|`",strata.random,"`)",collapse=" + "))
      }
      formel <- formula(paste0("`",var,"`~",formel))

      if(!is.na(strata.random)){
         m1 <- lme4::lmer(formel,data=d)
         est <- format(round(fixef(m1)[grepl(strata,names(fixef(m1)))],digs_s),nsmall=digs_s)

         if(fast){
            ci <- confint(m1, parm="beta_", method="Wald", level=conf.level)
         }else{
            ci <- tryCatch(confint(m1,level=conf.level)
                           ,error=function(e) e, warning=function(w) w)
         }
         if(any(class(ci) %in% c("error","try-error","warning"))){
            ci <- confint(m1, method="Wald",level=conf.level)
         }

         lcl <- format(round(ci[grepl(strata,rownames(ci)),1],digs_s),nsmall=digs_s)
         ucl <- format(round(ci[grepl(strata,rownames(ci)),2],digs_s),nsmall=digs_s)

         pval <- parameters::p_value(m1)
         pval <- pval[grepl(strata,pval$Parameter),"p"]

         out$txt <- "lmer"

      }else{
         m1 <- lm(formel,data=d)
         est <- format(round(m1$coefficients[grepl(strata,names(m1$coefficients))],digs_s),nsmall=digs_s)
         ci <- confint(m1,level=conf.level)
         lcl <- format(round(ci[grepl(strata,rownames(ci)),1],digs_s),nsmall=digs_s)
         ucl <- format(round(ci[grepl(strata,rownames(ci)),2],digs_s),nsmall=digs_s)

         pval <- parameters::p_value(m1)
         pval <- pval[grepl(strata,pval$Parameter),"p"]

         out$txt <- "lm"
      }

      out$estci <- paste0(est, " (",lcl,";",ucl,")")
      out$pval <- format(round(pval,digs_p),nsmall=digs_p)
   }
   return(out)
}

factorXgroups <- function(d,var,strata,strata_list,test,digs_s,digs_p,
                          paired,strata.fixed,strata.random,time.to,conf.level){
   out <- NULL
   if(test %in% c("fisher.test")){
      x <- d[[strata]]
      y <- d[[var]]

      tst <- tryCatch(fisher.test(table(y,x),conf.level=conf.level)
                      ,error=function(e) e, warning=function(w) w)

      if(any(class(tst) %in% c("error","try-error","warning"))){
         tst <- fisher.test(table(y,x),simulate.p.value=TRUE,B=10^(digs_p+1),conf.level=conf.level)
      }
      if(!is.null(tst$estimate)){
         est <- format(round(tst$estimate[[1]],digs_s),nsmall=digs_s)
         lcl <- format(round(tst$conf.int[[1]],digs_s),nsmall=digs_s)
         ucl <- format(round(tst$conf.int[[2]],digs_s),nsmall=digs_s)
      }else{
         est <- "-"; lcl <- "-"; ucl <- "-";
      }


      out$txt <- "fisher.test"
      out$estci <- paste0(est, " (",lcl,";",ucl,")")
      out$pval <- format(round(tst$p.value,digs_p),nsmall=digs_p)
   }else if(test %in% c("glm") & length(strata_list) == 2){
      formel <- paste0("`",strata,"`")
      if(any(!is.na(strata.fixed))){
         formel <- paste(formel,"+",paste0("`",strata.fixed,"`",collapse=" + "))
      }
      if(!is.na(strata.random)){
         formel <- paste(formel,"+",paste0("(1|`",strata.random,"`)",collapse=" + "))
      }
      formel <- formula(paste0("`",var,"`~",formel))

      m <- d[complete.cases(d[,colnames(d) %in% c(var,strata,strata.fixed,strata.random)]),]

      if(!is.na(strata.random)){
         if(fast){
            # Hurtig: ét forsøg med nAGQ = 0 og uden gradient-tjek
            m1 <- tryCatch(lme4::glmer(formel, data = m, family=binomial(log), nAGQ = 0,
                                       control=glmerControl(optimizer="nloptwrap", calc.derivs=FALSE)),
                           error=function(e) e, warning=function(w) w)
         }else{
         m1 <- tryCatch(lme4::glmer(formel, data = m,
                                    family=binomial(log)),error=function(e) e, warning=function(w) w)

         if(any(class(m1) %in% c("error","try-error","warning"))){
            m1 <- tryCatch(lme4::glmer(formel, data = m,
                                       family=binomial(log), nAGQ = 0),error=function(e) e, warning=function(w) w)
         }
         if(any(class(m1) %in% c("error","try-error","warning"))){
            m1 <- tryCatch(lme4::glmer(formel, data = m,
                                       family=binomial(log), control=glmerControl(optimizer="bobyqa")),error=function(e) e, warning=function(w) w)
         }
         }

         if(!(any(class(m1) %in% c("error","try-error","warning")))){ out$txt <- "glmer" }
         if(any(class(m1) %in% c("error","try-error","warning"))){
            formel <- paste0(deparse(formel),collapse="")
            formel <- gsub("\\(1 \\|","",formel)
            formel <- gsub("\\)","",formel)
            tmp_d <- d
            tmp_d[[var]] <- as.numeric(as.factor(tmp_d[[var]]))-1
            m1 <- glm(as.formula(formel), data = tmp_d, family=poisson(link = "log"))
            out$txt <- "glm"
         }
      }else{
         tmp_d <- d
         tmp_d[[var]] <- as.numeric(as.factor(tmp_d[[var]]))-1

         m1 <- tryCatch(glm(formel, data = tmp_d, family=binomial(log)),error=function(e) e, warning=function(w) w)
         if(any(class(m1) %in% c("error","try-error","warning"))){
            m1 <- glm(formel, data = tmp_d, family = poisson(link = "log"))
         }


         out$txt <- "glm"
      }

      if(out$txt == "glm"){
         est <- format(round(exp(coef(m1))[grepl(strata,names(coef(m1)))],digs_s),nsmall=digs_s)

         if(family(m1)$family == "poisson"){
            # Modified Poisson: robuste (sandwich) SE'er til både CI og p
            Vr   <- sandwich::vcovHC(m1, type = "HC0")
            ci   <- exp(lmtest::coefci(m1, vcov. = Vr, level = conf.level))
            ct   <- lmtest::coeftest(m1, vcov. = Vr)
            pval <- ct[grepl(strata, rownames(ct)), 4]
         }else{
            if(fast){
               ci <- exp(confint.default(m1,level=conf.level))
            }else{
               ci <- try(exp(confint(m1,level=conf.level)),silent=T)
               if("try-error" %in% class(ci)) ci <- exp(confint.default(m1,level=conf.level))
            }
            pval <- parameters::p_value(m1)
            pval <- pval[grepl(strata,pval$Parameter),"p"]
         }

         lcl <- format(round(ci[grepl(strata,rownames(ci)),1],digs_s),nsmall=digs_s)
         ucl <- format(round(ci[grepl(strata,rownames(ci)),2],digs_s),nsmall=digs_s)

      }else if(out$txt == "glmer"){
         res <- exp(cbind(fixef(m1), confint(m1, method = 'Wald',level=conf.level)[-1,]))
         est <- format(round(res[grepl(strata,rownames(res)),1],digs_s),nsmall=digs_s)
         lcl <- format(round(res[grepl(strata,rownames(res)),2],digs_s),nsmall=digs_s)
         ucl <- format(round(res[grepl(strata,rownames(res)),3],digs_s),nsmall=digs_s)
         pval <- summary(m1)$coefficients[grepl(strata,rownames(summary(m1)$coefficients)),4]
      }
      out$estci <- paste0(est, " (",lcl,";",ucl,")")
      out$pval <- format(round(pval,digs_p),nsmall=digs_p)

      # --- RD start ---
      if(length(unique(m[[var]])) == 1){
         out$rdci <- NA
         out$nntci <- NA
      }else{
         mf   <- model.frame(m1)
         sv   <- intersect(names(mf), c(strata, make.names(strata)))[1]
         levs <- levels(as.factor(mf[[sv]]))
         nd0  <- mf; nd0[[sv]] <- factor(levs[1], levels = levs)
         nd1  <- mf; nd1[[sv]] <- factor(levs[2], levels = levs)
         tt   <- delete.response(terms(m1))

         if(out$txt == "glm"){
            b  <- coef(m1)
            X0 <- model.matrix(tt, nd0, xlev = m1$xlevels)
            X1 <- model.matrix(tt, nd1, xlev = m1$xlevels)
            V  <- if(family(m1)$family == "poisson") sandwich::vcovHC(m1, type = "HC0") else vcov(m1)
         }else{
            b  <- fixef(m1)
            X0 <- model.matrix(tt, nd0)
            X1 <- model.matrix(tt, nd1)
            V  <- as.matrix(vcov(m1))
         }
         b  <- b[!is.na(b)]
         X0 <- X0[, names(b), drop = FALSE]
         X1 <- X1[, names(b), drop = FALSE]
         V  <- as.matrix(V)[names(b), names(b)]

         # Marginal (standardiseret) RD: gennemsnit over alle patienters covariater
         p0 <- exp(drop(X0 %*% b))
         p1 <- exp(drop(X1 %*% b))
         rd <- mean(p1) - mean(p0)

         # Delta-metode med fuld kovarians
         g     <- colMeans(p1 * X1) - colMeans(p0 * X0)
         se_rd <- sqrt(drop(t(g) %*% V %*% g))

         z <- qnorm(1 - (1 - conf.level)/2)
         out$rdci <- paste0(
            format(round(rd, digs_s), nsmall = digs_s), " (",
            format(round(rd - z*se_rd, digs_s), nsmall = digs_s), ";",
            format(round(rd + z*se_rd, digs_s), nsmall = digs_s), ")")

         # --- NNT (1/|RD|), Altman 1998 ---
         # Altid positiv. NNTB/NNTH angiver retningen for andet niveau af strata
         # i forhold til første (her Short-term vs Long-term)
         if(nnt){
            inf_sym <- "\u221e"
            nnt_val <- function(x){
               if(!is.finite(x) || x == 0) return(inf_sym)
               lab <- if((x < 0) == nnt.adverse) "NNTB" else "NNTH"
               paste(lab, ceiling(1/abs(x)))
            }
            rd_l <- rd - z*se_rd
            rd_u <- rd + z*se_rd
            if(rd_l > 0 | rd_u < 0){
               # CI udelukker 0: samme retning hele vejen, så label kun på estimatet
               b <- c(rd_l, rd_u)[order(-abs(c(rd_l, rd_u)))]
               out$nntci <- paste0(nnt_val(rd), " (",
                                   sub("^NNT[BH] ", "", nnt_val(b[1])), ";",
                                   sub("^NNT[BH] ", "", nnt_val(b[2])), ")")
            }else{
               # CI inkluderer 0: NNT-intervallet går gennem uendelig
               b1 <- if(rd >= 0) rd_u else rd_l   # samme side som estimatet
               b2 <- if(rd >= 0) rd_l else rd_u
               out$nntci <- paste0(nnt_val(rd), " (", nnt_val(b1), " to ", inf_sym,
                                   " to ", nnt_val(b2), ")")
            }
         }

      }
      # --- RD slut ---

   }else if(test %in% c("midp") & paired == T & length(strata_list) == 2){
      midP <- function(n) {

         if (n[1, 2] == n[2, 1]) {
            midP <- 1 - 0.5 * dbinom(n[1, 2], n[1, 2] + n[2, 1], 0.5)
         } else {
            P <- 2 * pbinom(min(n[1, 2], n[2, 1]), n[1, 2] + n[2, 1], 0.5)
            P <- min(P, 1)
            midP <- P - dbinom(n[1, 2], n[1, 2] + n[2, 1], 0.5)
         }

         return( midP )
      }

      x <- d[[strata]]
      y <- d[[var]]
      res_midp <- midP(table(d[d[[strata]] == strata_list[1],var],
                             d[d[[strata]] == strata_list[2],var]))

      out$txt <- "midp"
      out$estci <- format(round(res_midp,digs_p),nsmall=digs_p)
      out$pval <- ""


   }else if(test %in% c("cox")){
      #COX
      d[[var]] <- as.numeric(d[[var]])-1
      SurvVar <- survival::Surv(d[[time.to]],d[[var]])

      formel <- paste0("`",c(strata,strata.fixed),"`",collapse=" + ")
      formel <- formula(paste0("`SurvVar`~",formel))
      m1 <- survival::coxph(formel, data = d)
      m1est <- exp(m1$coefficients)
      m1ci <- exp(confint(m1,level=conf.level))

      est <- format(round(m1est[[1]],digs_s),nsmall=digs_s)
      lcl <- format(round(m1ci[1,1],digs_s),nsmall=digs_s)
      ucl <- format(round(m1ci[1,2],digs_s),nsmall=digs_s)

      out$txt <- "cox"
      out$estci <- paste0(est, " (",lcl,";",ucl,")")
      out$pval <- format(round(parameters::p_value(m1)[1,2],digs_p),nsmall=digs_p)

   }

   return(out)
}


# ACTUAL ----
if(any(!is.na(tests)) | !isFALSE(mcid)){
   tsts <- NULL
   if(any(is.na(test.vars))){
      tsts$var <- vars[vars %in% colnames(d)]
   }else{
      tsts$var <- test.vars
   }
   tsts <- data.frame(tsts)
   for(i in tests[!is.na(tests)]){
      tmp <- NULL
      for(j in tsts$var){
         # if(is.null(d[[vars[j]]])) next
         res <- NULL
         if(class(d[[j]]) %in% c("numeric","integer") &
            length(strata_list) == 2){
            res <- numeric2groups(d,var=j,strata,strata_list,test=i,digs_s,digs_p,
                                  paired,strata.fixed,strata.random,conf.level)
         }else if(class(d[[j]]) %in% c("factor","character")){
            res <- factorXgroups(d,var=j,strata,strata_list,test=i,digs_s,digs_p,
                                 paired,strata.fixed,strata.random,time.to,conf.level)
         }

         tmp$var <- c(tmp$var,j)
         if(!is.null(res)){
            # Ny kolonne midt i løkken fyldes op med NA for tidligere variabler
            add <- function(nm, val){
               cur <- tmp[[nm]]
               if(is.null(cur)) cur <- rep(NA, length(tmp$var)-1)
               c(cur, if(is.null(val)) NA else val)
            }
            tmp[[res$txt]] <- add(res$txt, res$estci)
            if(rd) tmp[[paste0("rd.",res$txt)]] <- add(paste0("rd.",res$txt), res$rdci)
            if(nnt) tmp[[paste0("nnt.",res$txt)]] <- add(paste0("nnt.",res$txt), res$nntci)
            tmp[[paste0("pval.",res$txt)]] <- add(paste0("pval.",res$txt), res$pval)
         }else{
            for(nm in setdiff(names(tmp),"var")) tmp[[nm]] <- c(tmp[[nm]],NA)
         }
      }
      if(length(unique(lengths(tmp))) > 1) stop("Some statistical analysis did not converge, try to run analyses one at a time!")
      tmp <- data.frame(tmp)
      tsts <- merge(tsts,tmp,by="var",all=T)
   }
   # MCID ----
   # Definerede værdier vises som de er; beregnede (SD/2) markeres med *
   if(!isFALSE(mcid)){
      star <- if(markdown) "\\*" else "*"
      tsts$mcid <- sapply(tsts$var, function(v){
         if(!(class(d[[v]]) %in% c("numeric","integer"))) return(NA)
         spec <- if(!is.null(names(mcid)) && v %in% names(mcid)) mcid[[v]] else NULL
         # Tal gemt som tekst (fx fra c()) tolkes som tal
         if(is.character(spec) && !(spec %in% colnames(d)) &&
            !is.na(suppressWarnings(as.numeric(spec)))) spec <- as.numeric(spec)
         # Tekst der hverken er tal eller en kolonne: stop med en tydelig fejl
         if(is.character(spec) && !(spec %in% colnames(d)))
            stop("mcid: kolonnen '", spec, "' findes ikke (angivet for '", v, "')")
         if(is.numeric(spec)){
            format(round(spec,digs_s),nsmall=digs_s)
         }else{
            x <- if(is.character(spec)) d[[spec]] else d[[v]]
            if(mcid.sd == "control") x <- x[d[[strata]] == strata_list[1]]
            paste0(format(round(sd(x,na.rm=T)/2,digs_s),nsmall=digs_s), star)
         }
      })
      tsts <- tsts[,c("var","mcid",setdiff(colnames(tsts),c("var","mcid"))),drop=FALSE]

      # Fodnote kun hvis mindst én MCID er beregnet som SD/2
      if(any(grepl("\\*$", tsts$mcid))){
         if(is.null(mcid.note)){
            mcid.note <- paste("MCID estimated as half a standard deviation (SD/2),",
                               "a distribution-based method (Norman GR, Sloan JA, Wyrwich KW.",
                               "Med Care. 2003;41(5):582-92).")
         }
         note <- paste0(star, " ", mcid.note)
      }
   }
   tsts[tsts == "- (-;-)"] <- NA
   tsts <- tsts[, colSums(is.na(tsts)) < nrow(tsts), drop = FALSE]
   if(nrow(tsts) > 1){
      tsts <- tsts[rowSums(is.na(tsts)) < ncol(tsts) - 1, , drop = FALSE]
   } else {
      tsts <- tsts[!is.na(tsts[,1]) | rowSums(!is.na(tsts[,-1, drop=FALSE])) > 0, , drop = FALSE]
   }

   # MERGE
   tbl$id <- 1:nrow(tbl)
   tbl <- merge(tbl,tsts,by="var",all=T,)
   tbl <- tbl[order(tbl$id),]
   tbl$id <- NULL
   tbl[is.na(tbl)] <- ""
}

#Shorten for those with only one line apart from missing
for(i in 1:nrow(tbl)){
   if(substr(tbl[i,1],1,2) == "  " & !grepl("missing",tbl[(i),1])){
      if(substr(tbl[(i-1),1],1,2) != "  " &
         (i == nrow(tbl) | substr(tbl[(i+1),1],1,2) != "  " | grepl("missing",tbl[(i+1),1]))){
         tbl[(i-1),1] <- paste(tbl[(i-1),1],"-",gsub("^.{0,3}", "",tbl[(i),1]))
         tbl[(i-1),1] <- gsub(" - Yes","",tbl[(i-1),1])
         tbl[(i),1] <- ""
         for(j in strata_list){
            tbl[(i-1),j] <- tbl[(i),j]
            tbl[(i),j] <- ""
         }
      }
   }
}
tbl <- tbl[rowSums(tbl == "" | is.na(tbl)) != ncol(tbl), ]
tbl <- tbl[ ,colSums(tbl == "" | is.na(tbl)) != nrow(tbl)]


# ADD N to groups
if(only_stats & all(!is.na(tests))){
   tbl <- tbl[,!(colnames(tbl) %in% strata_list)]
   tbl$var2 <- NULL
   tbl <- tbl[rowSums(tbl == " ")<nrow(tbl),]
}else if(!is.null(strata)){
   for(i in strata_list){
      colnames(tbl)[colnames(tbl) == i] <-
         paste0("**",i,"**\\\n*n = ",sum(d[[strata]] == i),"*")
   }
}else{
   colnames(tbl)[colnames(tbl) == strata_list] <-
      paste0("**",strata_list,"**\\\n*n = ",nrow(d),"*")
}


# BEAUTIFY
nmzci <- round(conf.level*100,digs_s)
nmz <- c(`var` = " ",
   `paired.t.test` = paste0("**Paired t-test**\\\n*mean diff. (",nmzci,"%CI)*"),
   `unpaired.t.test` = paste0("**Unpaired t-test**\\\n*mean diff. (",nmzci,"%CI)*"),
   `paired.wilcox.test` = paste0("**Wilcoxon signed rank test**\\\n*median diff. (",nmzci,"%HLCI)*"),
   `unpaired.wilcox.test` = paste0("**Wilcoxon rank sum test**\\\n*median diff. (",nmzci,"%HLCI)*"),
   `van.elteren` = paste0("**Van Elteren**\\\n*median diff. (",nmzci,"%HLCI)*"),
   `fisher.test` = paste0("**Fisher's exact test**\\\n*OR (",nmzci,"%CI)*"),
   `midp` = paste0("**McNemar's test**\\\n*p*-value"),
   `lm` = paste0("**Linear regression**\\\n*estimate (",nmzci,"%CI)*"),
   `lmer` = paste0("**Mixed effects linear regression**\\\n*estimate (",nmzci,"%CI)*"),
   `glm` = paste0("**Log-binomial regression**\\\n*RR (",nmzci,"%CI)*"),
   `glmer` = paste0("**GLMM (binomial, log link)**\\\n*RR (",nmzci,"%CI)*"),
   `rd.glm` = paste0("**Log-binomial regression**\\\n*RD (",nmzci,"%CI)*"),
   `rd.glmer` = paste0("**GLMM (binomial, log link)**\\\n*RD (",nmzci,"%CI)*"),
   `nnt.glm` = paste0("**Log-binomial regression**\\\n*NNT (",nmzci,"%CI)*"),
   `nnt.glmer` = paste0("**GLMM (binomial, log link)**\\\n*NNT (",nmzci,"%CI)*"),
   `auroc` = paste0("**AUROC**\\\n*AUC (",nmzci,"%CI)*"),
   `cox` = paste0("**Cox Proportional-Hazards Model**\\\n*HR (",nmzci,"%CI)*"),
   `mcid` = paste0("*MCID*"))

txt_pval <- "*p*"
colnames(tbl)[grepl("pval\\.",colnames(tbl))] <- txt_pval

for(i in names(nmz)){
   colnames(tbl)[colnames(tbl) == i] <- nmz[names(nmz) == i]
}

rownames(tbl) <- 1:nrow(tbl)
if(sum(colnames(tbl) == "*p*") > 1){
   p_colz <- which(colnames(tbl) == "*p*")
   last_p <- max(p_colz)
   p_colz <- p_colz[p_colz != last_p]
   tmp <- unname(which(rowSums(tbl[,colnames(tbl) == "*p*"] != " ") == 1))
   if(length(tmp) != 0){
      for(i in tmp){
         tbl[i,last_p] <- gsub(" ","",paste0(tbl[i,c(p_colz,last_p)],collapse=""))
         tbl[i,p_colz] <- " "
      }
   }
   tbl <- tbl[,colSums(tbl == " ")<nrow(tbl)]
   colnames(tbl) <- gsub("\\.[[:digit:]]","",colnames(tbl))
}



if(markdown){
   tbl[,1] <- gsub(" ","&nbsp;",tbl[,1])
   out <- pander::pandoc.table.return(tbl, keep.line.breaks = TRUE, split.tables = Inf,
                                      split.cells = Inf,
                                      row.names = FALSE, caption = caption)
   if(!is.null(note)) out <- paste0(out, "\n", note, "\n\n")
   if(isTRUE(getOption("knitr.in.progress"))){
      return(knitr::asis_output(out))
   }else{
      cat(out, "\n")
      return(invisible(out))
   }
}else{
   # Fodnoten følger med som attribut; pander() og rbind() håndterer den
   attr(tbl, "note") <- note
   class(tbl) <- c("clintools_tbl", "data.frame")
   return(tbl)
}
}

#' @export
rbind.clintools_tbl <- function(..., deparse.level = 1){
   args <- list(...)
   notes <- unique(unlist(lapply(args, function(a) attr(a, "note"))))
   args <- lapply(args, function(a){ if(is.data.frame(a)) class(a) <- "data.frame"; a })
   out <- do.call(rbind, args)
   attr(out, "note") <- notes
   class(out) <- c("clintools_tbl", "data.frame")
   out
}

#' @exportS3Method pander::pander
pander.clintools_tbl <- function(x, ...){
   note <- attr(x, "note")
   class(x) <- "data.frame"; attr(x, "note") <- NULL
   # Escape stjerner, så de ikke bliver til kursiv
   colnames(x) <- gsub("(^|\n)\\*SD/2", "\\1\\\\*SD/2", colnames(x))
   x[] <- lapply(x, function(v) sub("([0-9])\\*$", "\\1\\\\*", v))
   args <- list(...)
   if(is.null(args$split.cells)) args$split.cells <- Inf
   out <- do.call(pander::pandoc.table.return, c(list(x), args))
   if(length(note) > 0){
      out <- paste0(out, "\n", paste(sub("^\\*", "\\\\*", note), collapse = "\n\n"), "\n\n")
   }
   # pander() fanger selv output og sender det videre til knitr
   cat(out, "\n")
   return(invisible(out))
}
