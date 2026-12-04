data(bench.result, package="animint2data")
library(animint2)
library(data.table)

(score_dt <- bench.result$score(mlr3::msr("classif.auc"))[
, task_it := paste(task_id, iteration)][])
(gg.auc <- ggplot()+
   theme_bw()+
   facet_grid(task_id ~ ., scales="free")+
   scale_x_continuous(
     "Test set Area Under the ROC Curve")+
   geom_point(aes(
     classif.auc*100, learner_id),
     clickSelects="task_it",
     size=5,
     fill="grey",
     color="black",
     color_off="grey",
     data=score_dt[learner_id!="featureless"]))
(best_dt <- score_dt[grep("knn", learner_id), {
  arch <- learner[[1]]$archive
  arch$best()[, .(neighbors=k, details=list(adata=arch$data))]
}, by=.(task_id, fold=iteration, task_it)])
details_wide <- best_dt[
, details[[1]]
, by=.(task_id, fold, task_it)][, .(
  task_id, fold, task_it, neighbors=k,
  validation=classif.auc,
  subtrain=train.auc
)]
setkey(details_wide, task_id, fold, neighbors)
details_wide
(details_long <- melt(
  details_wide,
  measure.vars=c("validation", "subtrain"),
  value.name="AUC",
  variable.name="set"
)[, status := ifelse(
  AUC==max(AUC), "max", "other")
, by=.(task_id, fold, set)][])
(gg.neighbors.line <- ggplot()+
   scale_y_continuous("Area Under the ROC Curve (AUC)")+
   facet_grid(task_id ~ fold, scales="free")+
   geom_line(aes(
     neighbors, AUC,
     color=set,
     group=set),
     showSelected="task_it",
     data=details_long))
(gg.neighbors.point <- gg.neighbors.line+
  geom_point(aes(
    neighbors, AUC,
    key=paste(set, neighbors), #comment for issue.
    fill=status, color=set, size=set),
    shape=21,
    showSelected="task_it",
    data=details_long)+
  scale_fill_manual(values=c(
    max="black",
    other="white"))+
  scale_size_manual(values=c(
    validation=4,
    subtrain=2)))
(gg.neighbors <- gg.neighbors.point+
  geom_vline(aes(
    xintercept=neighbors),
    size=1,
    showSelected="task_it",
    data=best_dt))

animint(
  testAUC=gg.auc+
    ggtitle("Select data set and cross-validation split"),
  knnDetails=gg.neighbors+
    ggtitle("Nearest neighbors model selection")+
    facet_null()+
    theme_animint(update_axes="y", last_in_row=TRUE))

