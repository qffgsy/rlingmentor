# The table builder is also used by run_task(), including in non-graphical sessions.
plot_zipf <- function(d, by_group=TRUE, min_n=1L) {
  .draw_zipf(.make_zipf(d, by_group, min_n))
}

plot_wordcloud <- function(d, limit=35L, min_n=1L, seed=42L) {
  .draw_cloud(.make_cloud(d, limit, min_n, seed))
}

plot_positions <- function(d,target="\u4e4b",relative=TRUE) {
  .draw_positions(.make_positions(d, target, relative))
}

plot_concordance <- function(d,target="\u4e4b",window=3L,limit=12L) {
  .draw_concordance(.make_concordance(d, target, window, limit))
}

plot_document_distribution <- function(d,target="\u4e4b",scale=10000,level=.95) {
  .draw_register(.make_register(d, target, scale, level))
}

plot_period_trend <- function(d,step=1L,scale=10000,level=.95,reps=1000L,seed=42L) {
  .draw_trend(.make_trend(d, step, scale, level, reps, seed))
}

plot_collocation_network <- function(d,target="\u4e4b",window=2L,min_n=1L,limit=12L,seed=42L) {
  .draw_network(.make_network(d, target, window, min_n, limit, seed))
}

plot_collocation_dots <- function(d,target="\u4e4b",window=2L,min_n=1L,limit=15L) {
  .draw_colloc_dot(.make_colloc_dot(d, target, window, min_n, limit))
}

plot_pos_dots <- function(d) {
  .draw_pos_dot(.make_pos_dot(d))
}

plot_transition_matrix <- function(d,fill_by="proportion",style="classic") {
  .draw_matrix(.make_matrix(d, fill_by, style))
}

plot_transition_flow <- function(d,min_confidence=NULL) {
  .draw_flow(.make_flow(d, min_confidence))
}

plot_vowel_summary <- function(d,normalized=FALSE,level=.95) {
  .draw_vowel_summary(.make_vowel_summary(d, normalized, level))
}

plot_f0 <- function(d,unit="Hz",reference=100,view="speaker",level=.95) {
  .draw_f0(.make_f0(d, unit, reference, view, level))
}

plot_duration <- function(d,level=.95) {
  .draw_duration(.make_duration(d, level))
}

plot_rt_distribution <- function(d,lower=200,upper=2000,log_axis=FALSE,bins=16L) {
  .draw_rt_dist(.make_rt_dist(d, lower, upper, log_axis, bins))
}

plot_accuracy <- function(d,level=.95) {
  .draw_accuracy(.make_accuracy(d, level))
}

plot_variants <- function(d,level=.95) {
  .draw_variants(.make_variants(d, level))
}

plot_likert <- function(d,points=5L,mode="diverging") {
  .draw_likert(.make_likert(d, points, mode))
}

plot_dependency_tree <- function(d,sentence=1L) {
  .draw_tree(.make_tree(d, sentence))
}

plot_dependency_distribution <- function(d,view="relation") {
  .draw_dependency(.make_dependency(d, view))
}

plot_forest <- function(d,ratio=NULL) {
  .draw_forest(.make_forest(d, ratio))
}

plot_predictions <- function(d,continuous=TRUE) {
  .draw_predictions(.make_predictions(d, continuous))
}

plot_diagnostics <- function(d,response="score",predictor="practice",group="course",view="residuals") {
  .draw_diagnostics(.make_diagnostics(d, response, predictor, group, view))
}

plot_dialect_map <- function(d,min_speakers=5L,labels=TRUE, basemap=NULL, source=NULL) {
  .draw_map(.make_map(d, min_speakers, labels), basemap=basemap, source=source)
}

plot_pca <- function(d,relative=TRUE,standardize=TRUE,view="scores",labels=TRUE) {
  .draw_pca(.make_pca(d, relative, standardize, view, labels))
}

plot_correspondence <- function(d,view="both",labels=TRUE) {
  .draw_ca(.make_ca(d, view, labels))
}

plot_clusters <- function(d,k=3L,method="ward.D2",relative=TRUE,standardize=TRUE,view="tree") {
  .draw_cluster(.make_cluster(d, k, method, relative, standardize, view))
}
