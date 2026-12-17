# =============================================================================
# DSCI 726 — PRESCRIPTIVE ANALYSIS: SEOUL BIKE SHARING
# Forecast-driven stochastic mixed-integer linear programming (MILP)
#
# Input: predictive/data/prescriptive_input_validation_predictions.csv
#        (from the completed predictive analysis; may be inside predictive.zip)
#
# Outputs: prescriptive_outputs/{tables,plots,data,report}
#
# IMPORTANT: Fleet size, rental duration, and cost coefficients are ASSUMPTIONS,
# NOT measured by the Seoul dataset. All costs are illustrative cost units.
# This is a system-wide 24-hour planning demonstration, not station routing.
# =============================================================================

install.packages(c('lpSolve','dplyr','ggplot2','tidyr','readr'))
required <- c('lpSolve','dplyr','ggplot2','tidyr','readr')
absent <- setdiff(required, rownames(installed.packages()))
if (length(absent)) stop('Install packages: ', paste(absent,collapse=', '))

library(lpSolve)
library(dplyr)
library(ggplot2)
library(tidyr)
library(readr)
set.seed(726)

root <- 'prescriptive_outputs'
for (sub in c('tables','plots','data','report'))
  dir.create(file.path(root,sub),recursive=TRUE,showWarnings=FALSE)

# -----------------------------------------------------------------------------
# 1. Read out-of-sample predictive demand; do not use in-sample fitted values.
# -----------------------------------------------------------------------------
input.options <- c(
  'predictive/data/prescriptive_input_validation_predictions.csv',
  'outputs/predictive/data/prescriptive_input_validation_predictions.csv',
  'prescriptive_input_validation_predictions.csv'
)
input.path <- input.options[file.exists(input.options)][1]
if (is.na(input.path)) stop(
  'Extract predictive.zip first (so predictive/data/...csv exists), ',
  'or copy prescriptive_input_validation_predictions.csv to your working directory.'
)
raw <- read.csv(input.path,stringsAsFactors=FALSE,check.names=FALSE)
stopifnot(all(c('DateTime','Hour','Actual.Demand','Predicted.Demand') %in% names(raw)))
raw$Date <- as.Date(substr(raw$DateTime,1,10))
raw <- raw[order(raw$Date,raw$Hour),]
stopifnot(all(is.finite(raw$Actual.Demand)),all(is.finite(raw$Predicted.Demand)))

# Preserve the clock-hour grid: incomplete/closed hours are NOT compressed.
# Choose the highest forecast-demand day with >= 20 functioning hours.
rank.days <- raw %>% group_by(Date) %>%
  summarise(n=n(),sum.pred=sum(Predicted.Demand),.groups='drop') %>%
  filter(n>=20) %>% arrange(desc(sum.pred))
if (!nrow(rank.days)) stop('No validation day has >=20 functioning hours.')
plan.day <- rank.days$Date[1]
planning <- data.frame(Date=rep(plan.day,24),Hour=0:23) %>%
  left_join(raw %>% select(Date,Hour,Actual.Demand,Predicted.Demand),
            by=c('Date','Hour')) %>% arrange(Hour)
planning$Operating <- !is.na(planning$Predicted.Demand)
planning$Predicted.Demand[!planning$Operating] <- 0
planning$Actual.Demand[!planning$Operating] <- 0
write.csv(planning,file.path(root,'data','planning_day.csv'),row.names=FALSE)

# Empirical forecast errors use only OUT-OF-SAMPLE validation rows.
raw$Residual <- raw$Actual.Demand-raw$Predicted.Demand
peak.hours <- c(7,8,9,17,18,19)
raw$Peak <- raw$Hour %in% peak.hours

# NOTE: Scenarios reflect empirical validation errors; they are not validated
# probabilistic forecasts. We explicitly preserve upward peak forecast errors.
scenario_demand <- function(planning,errors,n.scenarios=16,peak.multiplier=1) {
  T <- nrow(planning)
  D <- matrix(0,nrow=T,ncol=n.scenarios)
  for (t in seq_len(T)) {
    if (!planning$Operating[t]) next
    pk <- planning$Hour[t] %in% peak.hours
    pool <- errors$Residual[errors$Peak==pk]
    if (length(pool)<10) pool <- errors$Residual
    sampled <- sample(pool,n.scenarios,replace=TRUE)
    # Widen positive peak-error tail without exaggerating negative errors.
    if (pk) sampled <- ifelse(sampled>0,sampled*peak.multiplier,sampled)
    D[t,] <- pmax(0,planning$Predicted.Demand[t]+sampled)
  }
  D
}

# -----------------------------------------------------------------------------
# 2. Stochastic MILP
# -----------------------------------------------------------------------------
# Shared decision: q_t = offered bicycle-availability target (integer)
# Scenario decisions: y_t,w = rentals served, s_t,w = unmet rentals,
#                     e_t,w = bicycles offered but not rented
# Minimize expected c_short*s + c_excess*e.
#
# Demand balance: y_t,w + s_t,w = D_t,w
# Offered capacity: y_t,w + e_t,w = q_t
# Fleet conservation: q_t + sum(y_{t-k,w},k=1,...,L) <= F
#                    where L is assumed deterministic rental duration in hours.
# Closure: q_t = 0 when system is nonfunctioning.
# Thus inventory is reusable: past served rentals rejoin after L hours.
# Initial outstanding rentals = 0 (explicit 24-hour demonstration assumption).
#
# Scenario weights are equal. All q are nonnegative integers; y,s,e continuous.
# In a continuous-flow approximation, fractional scenario rentals can occur;
# q_t is integer. The model is a MILP, not a nonlinear program.
# -----------------------------------------------------------------------------

solve_policy <- function(D,operating,F=5000,L=2,c.short=5,c.excess=1,
                         fixed=FALSE) {
  T <- nrow(D); W <- ncol(D)
  stopifnot(length(operating)==T, F>0,L>=1,c.short>0,c.excess>0)
  # Variable layout [q(1:T), y(T*W), s(T*W), e(T*W)]
  n <- T+3*T*W
  qidx <- seq_len(T)
  iidx <- function(block,t,w) T+(block-1)*T*W+(w-1)*T+t
  obj <- numeric(n)
  for (w in seq_len(W)) for (t in seq_len(T)) {
    obj[iidx(2,t,w)] <- c.short/W
    obj[iidx(3,t,w)] <- c.excess/W
  }
  rows <- list(); dirs <- character(); rhs <- numeric()
  add <- function(idx,coef,dir,value) {
    row <- numeric(n); row[idx] <- coef
    rows[[length(rows)+1L]] <<- row
    dirs <<- c(dirs,dir); rhs <<- c(rhs,value)
  }
  for (t in seq_len(T)) {
    add(qidx[t],1,'<=',if (operating[t]) F else 0)
    if (fixed && operating[t]) {
      t0 <- which(operating)[1]
      if (t != t0) add(c(qidx[t],qidx[t0]),c(1,-1),'=',0)
    }
  }
  for (w in seq_len(W)) for (t in seq_len(T)) {
    yi <- iidx(1,t,w); si <- iidx(2,t,w); ei <- iidx(3,t,w)
    add(c(yi,si),c(1,1),'=',D[t,w])
    add(c(yi,ei,qidx[t]),c(1,1,-1),'=',0)
    # Available fleet at start of hour, after previous outstanding rentals.
    lo <- max(1,t-L); past <- if (t>1) seq.int(lo,t-1) else integer()
    idx <- c(qidx[t],vapply(past, function(j) as.integer(iidx(1, j, w)), integer(1)))
    add(idx,rep(1,length(idx)),'<=',F)
  }
  cm <- do.call(rbind,rows)
  sol <- lpSolve::lp('min',obj,cm,dirs,rhs,
                     int.vec=qidx,all.int=FALSE,compute.sens=FALSE)
  if (sol$status!=0) stop('LP solver failed; status = ',sol$status)
  z <- sol$solution
  q <- z[qidx]
  Y <- S <- E <- matrix(0,T,W)
  for (w in seq_len(W)) for (t in seq_len(T)) {
    Y[t,w] <- z[iidx(1,t,w)]
    S[t,w] <- z[iidx(2,t,w)]
    E[t,w] <- z[iidx(3,t,w)]
  }
  list(q=q,Y=Y,S=S,E=E,cost=sol$objval,status=sol$status,
       F=F,L=L,c.short=c.short,c.excess=c.excess,fixed=fixed)
}

# Policy evaluation uses the SAME demand scenarios for both policies.
# Report expected operational outcomes and actual target curves.
summarize_policy <- function(x,D,label) {
  data.frame(
    Policy=label,Fleet=x$F,Return.Hours=x$L,
    Shortage.Cost=x$c.short,Excess.Cost=x$c.excess,
    Expected.Total.Cost=x$cost,
    Expected.Shortage=mean(colSums(x$S)),
    Expected.Excess=mean(colSums(x$E)),
    Expected.Rentals.Served=mean(colSums(x$Y)),
    Demand=mean(colSums(D)),
    Service.Rate=if(sum(D)>0) sum(x$Y)/sum(D) else 1,
    Mean.Target=mean(x$q)
  )
}

# -----------------------------------------------------------------------------
# 3. Baseline and scenario sensitivity
# -----------------------------------------------------------------------------
N <- 16L
scenarios <- scenario_demand(planning,raw,n.scenarios=N,peak.multiplier=1.25)
base.F <- 5000L
base.L <- 2L
base.c.short <- 5
base.c.excess <- 1
optimized <- solve_policy(scenarios,planning$Operating,base.F,base.L,
                          base.c.short,base.c.excess,fixed=FALSE)
fixed <- solve_policy(scenarios,planning$Operating,base.F,base.L,
                      base.c.short,base.c.excess,fixed=TRUE)
base.results <- bind_rows(
  summarize_policy(optimized,scenarios,'Optimized hourly target'),
  summarize_policy(fixed,scenarios,'Fixed target (optimized single level)'))
write.csv(base.results,file.path(root,'tables','policy_comparison.csv'),row.names=FALSE)

savings <- fixed$cost-optimized$cost
pct.savings <- if(fixed$cost>0)100*savings/fixed$cost else NA_real_
cat(sprintf('Planning day: %s | scenarios: %d\n',as.character(plan.day),N))
cat(sprintf('Optimized cost: %.2f | fixed cost: %.2f | savings: %.1f%%\n',
            optimized$cost,fixed$cost,pct.savings))

policy.hour <- planning %>%
  transmute(Hour,Operating,Forecast=Predicted.Demand,
            Optimized.Target=optimized$q,Fixed.Target=fixed$q,
            Expected.Shortage=rowMeans(optimized$S),
            Expected.Excess=rowMeans(optimized$E))
write.csv(policy.hour,file.path(root,'tables','hourly_targets.csv'),row.names=FALSE)
write.csv(data.frame(Hour=rep(0:23,N),Scenario=rep(1:N,each=24),
                     Demand=as.vector(scenarios)),
          file.path(root,'data','demand_scenarios.csv'),row.names=FALSE)

# Sensitivity settings (not observed system costs, inventory, or durations).
settings <- expand.grid(
  F=c(4000L,5000L,6000L),
  L=c(1L,2L,3L),
  c.short=c(2,5,10)
)
run.sensitivity <- function(settings,D,operating,c.excess=1) {
  out <- vector('list',nrow(settings))
  for (i in seq_len(nrow(settings))) {
    p <- settings[i,]
    a <- solve_policy(D,operating,p$F,p$L,p$c.short,c.excess,FALSE)
    b <- solve_policy(D,operating,p$F,p$L,p$c.short,c.excess,TRUE)
    out[[i]] <- data.frame(
      Fleet=p$F,Return.Hours=p$L,Shortage.Cost=p$c.short,
      Optimized.Cost=a$cost,Fixed.Cost=b$cost,
      Savings.Pct=100*(b$cost-a$cost)/b$cost,
      Optimized.Shortage=mean(colSums(a$S)),
      Fixed.Shortage=mean(colSums(b$S)),
      Optimized.Service=sum(a$Y)/sum(D),
      Fixed.Service=sum(b$Y)/sum(D),
      Mean.Target=mean(a$q))
    cat('Sensitivity scenario ',i,'/',nrow(settings),'\n',sep='')
  }
  bind_rows(out)
}
sensitivity <- run.sensitivity(settings,scenarios,planning$Operating)
write.csv(sensitivity,file.path(root,'tables','sensitivity.csv'),row.names=FALSE)

# Peak-uncertainty sensitivity with independent scenario draws per level.
uncertainty <- bind_rows(lapply(c(1,1.25,1.5),function(mult) {
  set.seed(726)  # same bootstrap draws, altered positive peak residual size
  d <- scenario_demand(planning,raw,N,peak.multiplier=mult)
  a <- solve_policy(d,planning$Operating,base.F,base.L,base.c.short,1,FALSE)
  b <- solve_policy(d,planning$Operating,base.F,base.L,base.c.short,1,TRUE)
  data.frame(Peak.Positive.Error.Multiplier=mult,
             Optimized.Cost=a$cost,Fixed.Cost=b$cost,
             Cost.Savings.Pct=100*(b$cost-a$cost)/b$cost,
             Service.Rate=sum(a$Y)/sum(d))
}))
write.csv(uncertainty,file.path(root,'tables','peak_uncertainty.csv'),row.names=FALSE)

# -----------------------------------------------------------------------------
# 4. Report-ready visuals
# -----------------------------------------------------------------------------
plot.theme <- theme_minimal(base_size=12)
plot.target <- policy.hour %>%
  select(Hour,Forecast,Optimized.Target,Fixed.Target) %>%
  pivot_longer(-Hour,names_to='Series',values_to='Bicycles') %>%
  ggplot(aes(Hour,Bicycles,color=Series,linetype=Series))+
  geom_line(linewidth=1)+geom_point(size=1.4)+
  scale_x_continuous(breaks=0:23)+
  labs(title='Forecast vs. optimized and fixed bicycle availability',
       subtitle=paste('Validation planning day:',plan.day),
       y='Bicycle count (hourly rentals / availability targets)',x='Hour')+plot.theme

ggsave(file.path(root,'plots','fig01_hourly_policy.png'),plot.target,
       width=11,height=5.5,dpi=220)

plot.cost <- base.results %>%
  ggplot(aes(Policy,Expected.Total.Cost,fill=Policy))+
  geom_col(width=.56)+
  labs(title='Expected cost: optimized hourly vs. fixed availability',
       subtitle='Illustrative cost units; identical scenarios and fleet assumptions',
       x=NULL,y='Expected total cost units')+plot.theme+
  theme(legend.position='none')
ggsave(file.path(root,'plots','fig02_policy_cost.png'),plot.cost,
       width=9,height=5,dpi=220)

plot.sens <- sensitivity %>%
  mutate(Return.Hours=factor(Return.Hours),Fleet=factor(Fleet)) %>%
  ggplot(aes(Shortage.Cost,Savings.Pct,color=Return.Hours,group=Return.Hours))+
  geom_line(linewidth=1)+geom_point(size=2)+facet_wrap(~Fleet)+
  labs(title='Cost-savings sensitivity to return duration and shortage penalty',
       subtitle='Optimized policy vs. best fixed target under identical assumptions',
       x='Shortage cost per unmet rental (cost units)',
       y='Cost savings (%)',color='Rental duration (h)')+plot.theme
ggsave(file.path(root,'plots','fig03_sensitivity.png'),plot.sens,
       width=11,height=5,dpi=220)

plot.short <- policy.hour %>%
  ggplot(aes(Hour,Expected.Shortage))+
  geom_col()+scale_x_continuous(breaks=0:23)+
  labs(title='Expected unmet rentals under optimized hourly targets',
       x='Hour',y='Expected unmet rentals')+plot.theme
ggsave(file.path(root,'plots','fig04_shortages.png'),plot.short,
       width=10,height=4.8,dpi=220)

plot.unc <- uncertainty %>%
  ggplot(aes(Peak.Positive.Error.Multiplier,Cost.Savings.Pct))+
  geom_line()+geom_point(size=2)+
  labs(title='Peak-error uncertainty sensitivity',
       subtitle='Positive peak forecast errors magnified in illustrative scenarios',
       x='Multiplier for positive peak forecast errors',y='Optimized cost savings (%)')+plot.theme
ggsave(file.path(root,'plots','fig05_peak_uncertainty.png'),plot.unc,
       width=9,height=4.8,dpi=220)

# A memo-ready results summary; no prescriptive findings are fabricated.
summary.lines <- c(
  'DSCI 726 Prescriptive Optimization — Actual R Output',
  paste('Analysis date:',Sys.Date()),
  paste('Planning day:',plan.day),
  sprintf('Forecast-error demand scenarios: %d, equally weighted',N),
  sprintf('Assumed fleet: %d bikes; return duration: %d hours',base.F,base.L),
  sprintf('Assumed cost: shortage %.2f; excess %.2f (illustrative units)',base.c.short,base.c.excess),
  sprintf('Optimized cost: %.2f; fixed-policy cost: %.2f',optimized$cost,fixed$cost),
  sprintf('Optimized vs fixed savings: %.2f%%',pct.savings),
  sprintf('Optimized service rate: %.2f%%',100*base.results$Service.Rate[1]),
  sprintf('Fixed service rate: %.2f%%',100*base.results$Service.Rate[2]),
  'Assumptions: no geographic station modeling, zero initial overnight outstanding rentals,',
  'deterministic return duration, scenario-based error resampling, no bicycle relocation costs.',
  'These settings are not observed in the Seoul Bike dataset.',
  'Full-day scenario feasibility uses q_t + outstanding rentals <= fleet in every scenario.'
)
writeLines(summary.lines,file.path(root,'report','memo_facts.txt'))
print(base.results)
cat('\nCompleted. Files in: ',normalizePath(root),'\n',sep='')
