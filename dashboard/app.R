# GEOPULSE | Shiny intelligence dashboard
# Run with shiny::runApp(here::here('dashboard')) from the GEOPULSE project.

install.packages(c(
  "shiny",
  "plotly",
  "leaflet"
))

library(shiny)
library(data.table)
library(ggplot2)
library(plotly)
library(leaflet)
library(sf)
library(rnaturalearth)
library(rnaturalearthdata)
library(scales)

# Find project outputs when launched from either root or dashboard/.
roots <- unique(c(getwd(), dirname(getwd())))
root <- roots[file.exists(file.path(roots, 'outputs', 'tables', 'classification_test_summary.csv'))][1]
if (is.na(root)) stop('Cannot find outputs/tables. Place dashboard/ inside GEOPULSE and run from the project.')
tables <- file.path(root, 'outputs', 'tables')
read_table <- function(n) fread(file.path(tables, paste0(n, '.csv')))
annual <- read_table('eda_modern_annual_alignment')
longrun <- read_table('eda_historical_alignment')
rankings <- read_table('eda_country_rankings')
shifts <- read_table('eda_diplomatic_shift')
selected_trends <- read_table('eda_selected_country_trends')
topics <- read_table('eda_topic_alignment')
us_votes <- read_table('eda_us_vote_patterns')
pairs <- read_table('eda_pairwise_similarity')
clusters <- read_table('cluster_country_membership')
profiles <- read_table('cluster_profiles')
cluster_eval <- read_table('cluster_evaluation_summary')
k_eval <- read_table('cluster_k_evaluation')
cluster_topics <- read_table('cluster_topic_profiles')
test <- read_table('classification_test_summary')
validation <- read_table('classification_validation_summary')
by_year <- read_table('classification_test_by_year')
by_topic <- read_table('classification_test_by_topic')
calibration <- read_table('classification_calibration')
intervals <- read_table('classification_bootstrap_intervals')
importance <- read_table('classification_forest_importance')
predictions <- read_table('classification_test_predictions')
resolution_titles <- read_table('resolution_topics')
cleaning <- read_table('cleaning_summary')
stopifnot(all(c('Model','F1','ROC_AUC','Validation_Selected','Threshold','TP','TN','FP','FN') %in% names(test)), all(c('undl_id','ms_code','year','topic','aligned','p_logistic_regression') %in% names(predictions)))
champion <- test[Validation_Selected == TRUE, Model][1]
champ <- test[Model == champion]
stopifnot(nrow(champ) == 1L)
country_names <- unique(rbindlist(list(rankings[, .(ms_code, Country)], clusters[, .(ms_code, Country)]))[, .(Country = Country[1]), by = ms_code])
setorder(country_names, Country)
country_choices <- setNames(country_names$ms_code, paste(country_names$Country, '·', country_names$ms_code))
country_label <- function(code) { x <- country_names$Country[match(code, country_names$ms_code)]; ifelse(is.na(x), code, x) }
num <- function(x) format(x, big.mark = ',', scientific = FALSE, trim = TRUE)
pct <- function(x, digits = 1) ifelse(is.na(x), 'N/A', sprintf(paste0('%.', digits, 'f%%'), 100*x))
fmt <- function(x) ifelse(is.na(x), 'N/A', sprintf('%.3f', x))
metric <- function(n) cluster_eval[Metric == n, Value][1]
model_path <- file.path(root, 'outputs', 'models', 'classification_models.rds')
history_path <- file.path(root, 'data', 'processed', 'alignment_history.rds')
scenario_available <- file.exists(model_path) && file.exists(history_path)
# Lazy-load the larger file only when needed, share across sessions.
history_cache <- NULL
get_history <- function() {
  if (is.null(history_cache) && file.exists(history_path)) history_cache <<- as.data.table(readRDS(history_path))
  history_cache
}
model_cache <- NULL
get_bundle <- function() {
  if (is.null(model_cache)) model_cache <<- readRDS(model_path)
  model_cache
}

# Visual system -------------------------------------------------
navy <- '#0B1726'; panel <- '#122337'; ink <- '#DCE7F4'; muted <- '#96A9BF'; gridcol <- '#273B50'
teal <- '#2DD4BF'; blue <- '#60A5FA'; red <- '#F07883'; amber <- '#E7B85E'
cluster_col <- c('1' = blue, '2' = red, '3' = teal, '4' = amber, '5' = '#C4B5FD', '6' = '#F0ABFC', '7' = '#A3E635', '8' = '#FB923C')
model_col <- c('Majority class' = '#8193AA', 'Historical alignment' = amber, 'Logistic regression' = teal, 'Decision tree' = red, 'Random forest' = blue)
base_layout <- function(p, x = '', y = '', percent_y = FALSE) {
  p %>% layout(paper_bgcolor = panel, plot_bgcolor = panel,
    font = list(color = ink, family = 'Arial', size = 12),
    margin = list(l = 64, r = 24, t = 22, b = 55),
    xaxis = list(title = x, gridcolor = gridcol, zerolinecolor = gridcol),
    yaxis = list(title = y, gridcolor = gridcol, zerolinecolor = gridcol, tickformat = if (percent_y) '.0%' else NULL),
    legend = list(orientation = 'h', x = 0, y = -0.22), hoverlabel = list(bgcolor = navy, font = list(color = ink))) %>%
    config(displaylogo = FALSE, responsive = TRUE, modeBarButtonsToRemove = c('lasso2d','select2d'))
}
plot_series <- function(d, x, y, group = NULL, ylabel = '', percent = TRUE, colors = NULL) {
  if (is.null(group)) {
    p <- plot_ly(d, x = as.formula(paste0('~', x)), y = as.formula(paste0('~', y)), type = 'scatter', mode = 'lines+markers', line = list(color = teal, width = 3), marker = list(size = 5), hovertemplate = if (percent) '%{x}<br>%{y:.1%}<extra></extra>' else '%{x}<br>%{y:.3f}<extra></extra>')
  } else {
    p <- plot_ly(d, x = as.formula(paste0('~', x)), y = as.formula(paste0('~', y)), color = as.formula(paste0('~', group)), colors = colors, type = 'scatter', mode = 'lines+markers', hovertemplate = if (percent) '%{x}<br>%{y:.1%}<extra></extra>' else '%{x}<br>%{y:.3f}<extra></extra>')
  }
  base_layout(p, '', ylabel, percent)
}
bar_plot <- function(d, category, value, percent = TRUE, color = teal) {
  p <- plot_ly(d, x = as.formula(paste0('~', value)), y = as.formula(paste0('~', category)), type = 'bar', orientation = 'h', marker = list(color = color), hovertemplate = if (percent) '%{y}<br>%{x:.1%}<extra></extra>' else '%{y}<br>%{x:.3f}<extra></extra>')
  base_layout(p) %>% layout(margin = list(l = 165, r = 25, t = 15, b = 40), xaxis = list(tickformat = if (percent) '.0%' else '.2f', gridcolor = gridcol), yaxis = list(categoryorder = 'array', categoryarray = d[[category]]))
}
card <- function(title, ..., subtitle = NULL) div(class = 'gp-card', div(class = 'gp-card-head', h3(title), if (!is.null(subtitle)) div(class = 'gp-sub', subtitle)), ...)
kpi <- function(label, value, note = '') div(class = 'gp-kpi', div(class = 'gp-label', label), div(class = 'gp-number', value), div(class = 'gp-sub', note))
section <- function(kicker, title, desc) div(class = 'gp-section', div(class = 'gp-kicker', kicker), h1(title), p(desc))
notice <- function(...) div(class = 'gp-notice', ...)
cols <- function(...) div(class = 'gp-grid', ...)
controls <- function(...) div(class = 'gp-controls', ...)
css <- "
body {background:#0B1726;color:#DCE7F4;font-family:Arial,sans-serif;font-size:14px;} .container-fluid{padding:0 24px 30px;max-width:1600px;margin:auto} .navbar{background:#101F30!important;border:0!important;border-bottom:1px solid #273B50!important;border-radius:0;margin:0 -24px 16px;padding:6px 14px;min-height:64px} .navbar-default .navbar-brand{color:#DCE7F4!important;font-weight:800;letter-spacing:2px}.navbar-default .navbar-nav>li>a{color:#96A9BF!important;font-size:13px;font-weight:600}.navbar-default .navbar-nav>.active>a,.navbar-default .navbar-nav>li>a:hover{background:#1B3549!important;color:#2DD4BF!important;border-radius:7px}.navbar-default .navbar-toggle .icon-bar{background:#DCE7F4}.gp-section{padding:18px 0 13px}.gp-kicker{color:#2DD4BF;letter-spacing:2px;font-size:11px;font-weight:700;text-transform:uppercase}h1{font-size:32px;font-weight:700;margin:7px 0 8px;letter-spacing:-1px}h3{font-size:17px;font-weight:700;margin:0 0 5px}.gp-section p,.gp-sub{color:#96A9BF;line-height:1.5}.gp-section p{max-width:900px}.gp-grid{display:grid;grid-template-columns:repeat(2,minmax(0,1fr));gap:16px;margin-bottom:16px}.gp-kpis{display:grid;grid-template-columns:repeat(4,minmax(0,1fr));gap:12px;margin:0 0 16px}.gp-card,.gp-kpi{background:#122337;border:1px solid #273B50;border-radius:13px;padding:17px;min-width:0;overflow:hidden;margin-bottom:16px}.gp-grid>.gp-card,.gp-kpis>.gp-kpi{margin:0}.gp-card-head{margin-bottom:13px}.gp-label{font-size:11px;color:#96A9BF;text-transform:uppercase;letter-spacing:1.2px;font-weight:700}.gp-number{font-size:28px;font-weight:700;letter-spacing:-.7px;margin:8px 0 5px;color:#E8F4FF}.gp-notice{border-left:3px solid #E7B85E;background:#172A3D;padding:13px 16px;border-radius:5px;margin:0 0 16px;color:#DCE7F4;line-height:1.6}.gp-controls{display:flex;gap:16px;flex-wrap:wrap;align-items:flex-end}.gp-controls .shiny-input-container{flex:1 1 180px;max-width:400px;margin-bottom:10px}.form-control,.selectize-input,.selectize-dropdown{background:#0B1726!important;color:#DCE7F4!important;border:1px solid #38516A!important}.selectize-input input,.selectize-control.single .selectize-input.input-active{color:#DCE7F4!important}.selectize-dropdown .active{background:#23445B!important;color:#fff!important}.selectize-control.multi .selectize-input>div{background:#23445B!important;color:#fff!important;border:0}.btn-default,.btn-primary{background:#146B69!important;border:1px solid #2DD4BF!important;color:white!important;font-weight:600;border-radius:7px}.table{color:#DCE7F4!important;background:transparent!important}.table>thead>tr>th,.table>tbody>tr>td{border-color:#273B50!important;padding:8px!important}.table-striped>tbody>tr:nth-of-type(odd){background:#172A3D!important}.gp-table{overflow-x:auto}.shiny-output-error-validation{color:#E7B85E!important;padding:14px}.leaflet-container{background:#0B1726!important;border-radius:8px}.leaflet-popup-content-wrapper,.leaflet-popup-tip{background:#122337;color:#DCE7F4}.leaflet-control.legend,.leaflet-control.info{background:#122337!important;color:#DCE7F4!important;padding:8px}.gp-footer{border-top:1px solid #273B50;padding:15px 0;color:#96A9BF;font-size:12px}.gp-score{font-size:40px;color:#2DD4BF;font-weight:700}.gp-small{font-size:12px;color:#96A9BF} a{color:#60A5FA} @media(max-width:900px){.gp-grid{grid-template-columns:1fr}.gp-kpis{grid-template-columns:repeat(2,minmax(0,1fr))}.container-fluid{padding:0 12px 20px}.navbar{margin-left:-12px;margin-right:-12px}h1{font-size:25px}} @media(max-width:480px){.gp-kpis{grid-template-columns:1fr}.gp-number{font-size:24px}}"

ui <- navbarPage(title = span('GEOPULSE', span(style='color:#2DD4BF;font-size:11px;letter-spacing:0;margin-left:8px', ' / UN INTELLIGENCE')),
  id = 'nav', collapsible = TRUE,
  header = tags$head(tags$style(HTML(css))),
  footer = div(class='gp-footer', 'GEOPULSE · Academic research prototype · UN voting records · Results are descriptive or conditional estimates, not policy advice.'),
  tabPanel('Overview',
    section('01 / Executive overview', 'Global diplomatic intelligence', 'Explore voting relationships, identify data-driven geopolitical groups and examine the reliability of alignment predictions.'),
    div(class='gp-kpis', kpi('Original voting records', num(cleaning[1, value]), 'Full dataset'), kpi('Voting blocs', num(metric('Selected K')), paste(num(metric('Countries')), 'countries clustered')), kpi('Test ROC-AUC', fmt(champ$ROC_AUC), '2024–2025 · selected model'), kpi('Selected classifier', if (champion == 'Logistic regression') 'Logistic' else champion, champion)),
    notice(strong('Key finding: '), 'The selected classifier identifies many aligned votes, but produces substantial false positives. It is not suitable for standalone diplomatic forecasting.'),
    cols(card('Global alignment trend', plotlyOutput('overview_trend', height='340px'), subtitle='Exact agreement with the US · 2010–2025'), card('Alignment by policy area', plotlyOutput('overview_topics', height='340px'), subtitle='Eligible votes · 2010–2025')),
    cols(card('Voting blocs', plotlyOutput('overview_clusters', height='300px'), subtitle='2016–2025 · eligible countries'), card('Predictive performance', plotlyOutput('overview_performance', height='300px'), subtitle='Independent test set · positive class = aligned'))),
  tabPanel('Global map',
    section('02 / Spatial intelligence', 'Global voting alignment map', 'Select a map layer and click or hover over a country to inspect its observed voting profile.'),
    controls(selectInput('map_layer','Map layer',c('US alignment · 2010–2025'='alignment','Voting blocs · 2016–2025'='cluster','Diplomatic shift · recent vs earlier'='shift'))),
    card('World view', leafletOutput('worldmap',height='580px'), subtitle='Natural Earth modern boundaries; grey = missing or ineligible. Some small states are not represented.'),
    card('Country detail', uiOutput('map_detail'))),
  tabPanel('Voting blocs',
    section('03 / Unsupervised learning', 'Geopolitical voting groups', 'Groups are derived from voting decisions, not manually assigned political alliances.'),
    div(class='gp-kpis', kpi('Selected K',num(metric('Selected K'))),kpi('Silhouette',fmt(metric('K-means silhouette')),'Moderate separation'),kpi('Algorithm agreement',fmt(metric('K-means vs Ward ARI')),'Adjusted Rand Index'),kpi('Participation sensitivity',fmt(metric('Participation sensitivity ARI')),'Threshold sensitivity ARI')),
    cols(card('Country PCA projection', plotlyOutput('pca',height='390px'), subtitle='Hover to identify a country; two components capture part of total variation.'),card('Cluster reference alignment',plotlyOutput('cluster_profile',height='390px'),subtitle='Mean country-level agreement; self comparisons excluded')),
    cols(card('Cluster count evaluation',plotlyOutput('cluster_k',height='320px')),card('Explore membership', selectInput('bloc','Voting group',choices=c('All'= 'all',setNames(as.character(profiles$Cluster),paste('Cluster',profiles$Cluster)))),textInput('bloc_search','Search country',''),div(class='gp-table',tableOutput('bloc_table')),subtitle='First 30 matching countries'))),
  tabPanel('Historical trends',
    section('04 / Temporal intelligence', 'Diplomatic trends through time', 'Track changing agreement rates and the US voting decisions behind those trends.'),
    controls(sliderInput('trend_years','Calendar years',min=min(longrun$year),max=max(longrun$year),value=c(1990,max(longrun$year)),sep=''),selectInput('trend_countries','Country trends (up to 6)',choices=country_choices,selected=c('LKA','IND','CHN','GBR'),multiple=TRUE,selectize=TRUE)),
    card('Global alignment',plotlyOutput('history_trend',height='350px'),subtitle='Pooled country-resolution agreement; composition changes over time'),
    card('Selected country trends',plotlyOutput('country_trend',height='390px'),subtitle='US reference · excludes non-participation and self-comparisons'),
    card('US vote composition',plotlyOutput('us_composition',height='350px'),subtitle='Share of US votes by voting decision · available modern years')),
  tabPanel('Compare',
    section('05 / Country intelligence', 'Compare diplomatic profiles', 'Compare historical agreement, participation and recent shifts for individual countries.'),
    controls(selectInput('country_a','Country A',country_choices,selected='LKA'),selectInput('country_b','Country B',country_choices,selected='IND')),
    cols(card('Country profiles',div(class='gp-table',tableOutput('compare_table')),subtitle='Overall agreement 2010–2025; bloc profiles 2016–2025'),card('Agreement through time',plotlyOutput('compare_trend',height='380px'),subtitle='2010–2025')),
    cols(card('Pairwise vote agreement',uiOutput('pair_result'),subtitle='Exact vote matches among jointly cast votes · 2010–2025'),card('Recent diplomatic shift',plotlyOutput('compare_shift',height='270px'),subtitle='2023–2025 versus 2020–2022 · percentage-point change'))),
  tabPanel('Predictor',
    section('06 / Predictive intelligence', 'Diplomatic alignment predictor', 'Explore actual held-out predictions or estimate a hypothetical resolution using the frozen validation-selected classifier.'),
    notice(strong('Research prototype: '),'Scores are conditional on both countries casting Yes, No or Abstain. The classification threshold was selected on 2022–2023 data; scores are not calibrated guarantees.'),
    card('Historical prediction replay',controls(selectInput('replay_country','Country',country_choices,selected='LKA'),selectInput('replay_year','Test year',c(2024,2025),selected=2025),selectInput('replay_resolution','Recorded resolution',choices=NULL)),uiOutput('replay_result'),subtitle='Real predictions saved during independent testing; no retraining'),
    card('Hypothetical scenario', controls(selectInput('scenario_country','Country',country_choices,selected='LKA'),selectInput('scenario_year','Scenario year',choices=2024:2026,selected=2026),selectInput('scenario_topic','Resolution topic',choices=sort(unique(topics$topic))),actionButton('run_scenario','Estimate alignment')),uiOutput('scenario_result'),subtitle='Uses prior-year voting history and the existing trained model; 2026 is an exploratory scenario, not a fresh validation result.')),
  tabPanel('Model evaluation',
    section('07 / Model assurance', 'Performance and uncertainty', 'Compare the frozen classifiers, inspect errors and identify generalisation limitations.'),
    div(class='gp-kpis',kpi('Test observations',num(champ$Observations)),kpi('Recall',pct(champ$Recall)),kpi('Precision',pct(champ$Precision)),kpi('F1-score',fmt(champ$F1))),
    notice(strong('Model limitation: '),'The majority-class baseline has higher accuracy. High recall comes at the cost of low precision; model usefulness depends on the decision context.'),
    controls(selectInput('eval_model','Inspect model',choices=test$Model,selected=champion),selectInput('eval_metric','Comparison metric',choices=c('F1','ROC_AUC','Average_Precision','Balanced_Accuracy','Accuracy','Precision','Recall','Brier'))),
    cols(card('Model comparison',plotlyOutput('model_compare',height='330px'),subtitle='Independent test results; lower Brier is better'),card('Confusion matrix',plotlyOutput('confusion',height='330px'),subtitle='Frozen validation threshold')),
    cols(card('ROC curves',plotlyOutput('roc',height='350px')),card('Precision–recall curves',plotlyOutput('pr',height='350px'),subtitle='Baseline = test prevalence')),
    cols(card('Performance by year',plotlyOutput('eval_year',height='320px'),subtitle='Validation aggregate and separate test years'),card('Score calibration',plotlyOutput('calibration',height='320px'),subtitle='Observed frequency versus average predicted score')),
    cols(card('Performance by topic',plotlyOutput('eval_topic',height='350px')),card('Random Forest feature importance',plotlyOutput('importance',height='350px'),subtitle='Impurity-based; not causal and not the selected logistic model')),
    card('Bootstrap uncertainty',div(class='gp-table',tableOutput('intervals')),subtitle='95% intervals · 500 resolution-level resamples · conditional on fitted model'))
)

# Recreate training-only preprocessing exactly as in Phase 07.
preprocess <- function(data, pp) {
  result <- data.frame(row.names = seq_len(nrow(data)))
  for (nm in pp$numeric) {
    value <- as.numeric(data[[nm]])
    missing <- !is.finite(value)
    value[missing] <- pp$medians[[nm]]
    result[[nm]] <- value
    result[[paste0(nm, '_missing')]] <- as.integer(missing)
  }
  topic <- as.character(data[['topic']])
  topic[is.na(topic) | !topic %in% pp$topic_levels] <- pp$topic_fallback
  result$topic <- factor(topic, levels = pp$topic_levels)
  if (!is.null(pp$keep)) result <- result[, pp$keep, drop = FALSE]
  result
}
score_column <- function(model) paste0('p_', gsub(' ', '_', tolower(model)))
curves <- rbindlist(lapply(test$Model, function(m) {
  p <- predictions[[score_column(m)]]; y <- predictions$aligned
  o <- order(p, decreasing=TRUE); ends <- cumsum(rle(p[o])$lengths)
  tp <- cumsum(y[o] == 1)[ends]; fp <- ends-tp
  d <- data.table(Model=m,FPR=c(0,fp/sum(y==0)),TPR=c(0,tp/sum(y==1)),Recall=c(0,tp/sum(y==1)),Precision=c(1,tp/ends))
  # Display thinning only, not used to compute any metrics.
  if(nrow(d)>1500) d <- d[unique(round(seq(1,nrow(d),length.out=1500)))]
  d
}))
world <- ne_countries(scale='medium', returnclass='sf')
world <- world[world$adm0_a3 != 'ATA',]
world$map_code <- ifelse(is.na(world$iso_a3) | world$iso_a3 %in% c('', '-99'), world$adm0_a3, world$iso_a3)
world <- st_transform(world, 4326)

server <- function(input, output, session) {
  output$overview_trend <- renderPlotly(plot_series(annual,'year','alignment',ylabel='US agreement'))
  output$overview_topics <- renderPlotly(bar_plot(topics[order(alignment)],'topic','alignment'))
  output$overview_clusters <- renderPlotly({
    d <- copy(profiles); d[, Group := paste('Cluster',Cluster)]
    plot_ly(d, labels=~Group, values=~Countries,type='pie',hole=.63,marker=list(colors=unname(cluster_col[as.character(d$Cluster)])),textinfo='label+value',textfont=list(color=ink),sort=FALSE) %>% layout(paper_bgcolor=panel,font=list(color=ink),showlegend=FALSE,margin=list(l=20,r=20,t=15,b=15)) %>% config(displaylogo=FALSE)
  })
  output$overview_performance <- renderPlotly({
    d <- data.table(metric=c('Precision','F1','Balanced accuracy','ROC-AUC','Recall'),value=c(champ$Precision,champ$F1,champ$Balanced_Accuracy,champ$ROC_AUC,champ$Recall))
    bar_plot(d,'metric','value')
  })

  output$worldmap <- renderLeaflet({
    w <- world
    layer <- input$map_layer
    if (layer == 'alignment') {
      r <- rankings[rank_eligible == TRUE]; w$value <- r$alignment[match(w$map_code,r$ms_code)]
      pal <- colorNumeric(c('#233B58','#3992C5','#2DD4BF'),domain=c(0,1),na.color='#536477')
      labels <- paste0(w$name, ' | US agreement: ',pct(w$value)); legend_title <- 'US agreement'; lab <- labelFormat(transform=function(x) x*100,suffix='%')
    } else if (layer == 'cluster') {
      w$value <- as.character(clusters$Cluster[match(w$map_code,clusters$ms_code)])
      pal <- colorFactor(unname(cluster_col[as.character(profiles$Cluster)]),domain=as.character(profiles$Cluster),na.color='#536477')
      labels <- paste0(w$name,' | Cluster: ',ifelse(is.na(w$value),'not assigned',w$value)); legend_title <- 'Voting group'; lab <- labelFormat(prefix='Cluster ')
    } else {
      w$value <- shifts$diplomatic_shift[match(w$map_code,shifts$ms_code)]
      lim <- max(abs(shifts$diplomatic_shift),na.rm=TRUE)
      pal <- colorNumeric(c('#D75E6B','#D9E2ED','#138B83'),domain=c(-lim,lim),na.color='#536477')
      labels <- paste0(w$name,' | Shift: ',ifelse(is.na(w$value),'N/A',sprintf('%+.1f pp',w$value*100))); legend_title <- 'Shift (pp)'; lab <- labelFormat(transform=function(x) x*100)
    }
    # No external tiles: the vector map works without an internet connection.
    leaflet(w,options=leafletOptions(minZoom=1,worldCopyJump=FALSE)) %>% addPolygons(layerId=~map_code,fillColor=pal(w$value),fillOpacity=.88,color='#0B1726',weight=.6,label=labels,highlightOptions=highlightOptions(weight=2,color='#E8F4FF',bringToFront=TRUE)) %>% addLegend(position='bottomright',pal=pal,values=w$value,title=legend_title,labFormat=lab,opacity=1) %>% setView(12,22,zoom=2)
  })
  map_country <- reactiveVal('LKA')
  observeEvent(input$worldmap_shape_click,{map_country(input$worldmap_shape_click$id)})
  output$map_detail <- renderUI({
    code <- map_country(); r <- rankings[ms_code == code]; cl <- clusters[ms_code == code]; s <- shifts[ms_code == code]
    div(h3(country_label(code)),div(class='gp-kpis',kpi('US agreement',if(nrow(r)) pct(r$alignment) else 'N/A'),kpi('Joint votes',if(nrow(r)) num(r$comparisons) else 'N/A'),kpi('Voting group',if(nrow(cl)) paste('Cluster',cl$Cluster) else 'Not assigned'),kpi('Diplomatic shift',if(nrow(s)) sprintf('%+.1f pp',s$diplomatic_shift*100) else 'N/A')))
  })
  output$pca <- renderPlotly({
    d <- copy(clusters); d[, Group := paste('Cluster',Cluster)]
    p <- plot_ly(d,x=~PC1,y=~PC2,color=~Group,colors=unname(cluster_col[as.character(sort(unique(d$Cluster)))]),type='scatter',mode='markers',text=~paste(Country,ms_code,sep=' · '),hovertemplate='%{text}<br>PC1: %{x:.2f}<br>PC2: %{y:.2f}<extra></extra>',marker=list(size=8,opacity=.85))
    base_layout(p,'Principal component 1','Principal component 2')
  })
  output$cluster_profile <- renderPlotly({
    d <- melt(profiles,id.vars='Cluster',measure.vars=c('us_alignment','china_alignment','russia_alignment'),variable.name='Reference',value.name='Agreement'); d[, Reference:=factor(Reference,levels=c('us_alignment','china_alignment','russia_alignment'),labels=c('USA','China','Russia'))]; d[,Group:=paste('Cluster',Cluster)]
    base_layout(plot_ly(d,x=~Group,y=~Agreement,color=~Reference,colors=c(blue,red,teal),type='bar',hovertemplate='%{x}<br>%{y:.1%}<extra></extra>'),'','Mean agreement',TRUE) %>% layout(barmode='group',yaxis=list(tickformat='.0%',range=c(0,1)))
  })
  output$cluster_k <- renderPlotly({
    d <- melt(k_eval,id.vars='k',measure.vars=c('kmeans_silhouette','ward_silhouette'),variable.name='Method',value.name='Silhouette');d[,Method:=ifelse(Method=='kmeans_silhouette','K-means','Ward')]
    plot_series(d,'k','Silhouette','Method','Mean silhouette',FALSE,c(teal,blue))
  })
  output$bloc_table <- renderTable({
    d <- copy(clusters); if(input$bloc!='all') d <- d[as.character(Cluster)==input$bloc]
    q <- trimws(input$bloc_search); if(nzchar(q)) d <- d[grepl(tolower(q),tolower(paste(Country,ms_code)),fixed=TRUE)]
    setorder(d,Country); head(d[,.(Country,Code=ms_code,Cluster,`US agreement`=pct(us_alignment),Silhouette=fmt(Silhouette))],30)
  },striped=TRUE,spacing='xs')

  filtered_history <- function(codes, years) {
    h <- get_history()
    if (!is.null(h)) {
      d <- h[ms_code %in% codes & year >= years[1] & year <= years[2] & !is.na(aligned),.(alignment=mean(aligned),comparisons=.N),by=.(ms_code,year)]
      d[, Country := country_label(ms_code)]; return(d[order(year)])
    }
    selected_trends[ms_code %in% codes & year >= years[1] & year <= years[2]][order(year)]
  }
  output$history_trend <- renderPlotly({r <- input$trend_years;plot_series(longrun[year>=r[1]&year<=r[2]],'year','alignment',ylabel='US agreement')})
  output$country_trend <- renderPlotly({
    codes <- input$trend_countries;validate(need(length(codes)>0,'Select at least one country.'),need(length(codes)<=6,'Select no more than six countries.'))
    d <- filtered_history(codes,input$trend_years);validate(need(nrow(d)>0,'No available votes in this selection. Full country history requires alignment_history.rds.'))
    plot_series(d,'year','alignment','Country','US agreement',TRUE,c(teal,blue,red,amber,'#C4B5FD','#A3E635')) %>% layout(yaxis=list(tickformat='.0%',range=c(0,1)))
  })
  output$us_composition <- renderPlotly({
    r <- input$trend_years;d <- us_votes[year>=r[1]&year<=r[2]];validate(need(nrow(d)>0,'US vote-composition export is available for modern years only.'))
    base_layout(plot_ly(d,x=~year,y=~share,color=~Vote,colors=c('Abstain'=amber,'No'=red,'Non-voting'=muted,'Yes'=teal),type='bar',hovertemplate='%{x}<br>%{y:.1%}<extra></extra>'),'','Share',TRUE) %>% layout(barmode='stack',yaxis=list(tickformat='.0%',range=c(0,1)))
  })
  output$compare_table <- renderTable({
    codes <- c(input$country_a,input$country_b)
    d <- rbindlist(lapply(codes,function(code){r <- rankings[ms_code==code]; cl <- clusters[ms_code==code];s <- shifts[ms_code==code];data.table(Country=country_label(code),`US agreement`=if(nrow(r))pct(r$alignment)else 'N/A',`Joint votes`=if(nrow(r))num(r$comparisons)else 'N/A',Cluster=if(nrow(cl))as.character(cl$Cluster)else 'N/A',`China agreement`=if(nrow(cl))pct(cl$china_alignment)else 'N/A',`Russia agreement`=if(nrow(cl))pct(cl$russia_alignment)else 'N/A',`Non-voting`=if(nrow(cl))pct(cl$nonvoting_rate)else 'N/A',`Shift (pp)`=if(nrow(s))sprintf('%+.1f',100*s$diplomatic_shift)else 'N/A')}))
    as.data.frame(t(d),stringsAsFactors=FALSE)
  },rownames=TRUE,colnames=FALSE,striped=TRUE)
  output$compare_trend <- renderPlotly({d <- filtered_history(unique(c(input$country_a,input$country_b)),c(2010,2025));validate(need(nrow(d)>0,'No available US-comparison records.'));plot_series(d,'year','alignment','Country','US agreement',TRUE,c(teal,blue)) %>% layout(yaxis=list(tickformat='.0%',range=c(0,1)))})
  output$pair_result <- renderUI({
    a <- input$country_a;b <- input$country_b; if (identical(a,b)) return(notice('Select two different countries for a meaningful comparison.')); h <- get_history()
    if (!is.null(h)) {
      x <- h[ms_code==a & year %in% 2010:2025 & ms_vote %in% c('Y','N','A'),.(undl_id,v1=ms_vote)]
      y <- h[ms_code==b & year %in% 2010:2025 & ms_vote %in% c('Y','N','A'),.(undl_id,v2=ms_vote)]
      j <- merge(x,y,by='undl_id');n <- nrow(j); v <- if(n)mean(j$v1==j$v2)else NA_real_
    } else {
      j <- pairs[Country1==a & Country2==b];n <- if(nrow(j))j$comparisons[1]else 0;v <- if(nrow(j))j$similarity[1]else NA_real_
    }
    div(h3(paste(country_label(a),'×',country_label(b))),div(class='gp-score',pct(v)),p(paste(num(n),'jointly cast votes')),p(class='gp-small','Pairwise agreement measures matching votes, not formal alliances.'))
  })
  output$compare_shift <- renderPlotly({d <- shifts[ms_code %in% c(input$country_a,input$country_b)];validate(need(nrow(d)>0,'No eligible shift estimates.'));bar_plot(d,'Country','diplomatic_shift',TRUE,blue)})

  replay_rows <- reactive({predictions[ms_code==input$replay_country & year==as.integer(input$replay_year)]})
  observeEvent(replay_rows(),{
    d <- replay_rows();d <- merge(d,resolution_titles[,.(undl_id,title)],by='undl_id',all.x=TRUE);setorder(d,date,undl_id)
    labels <- paste(d$date,substr(ifelse(is.na(d$title),d$topic,d$title),1,125),paste0('[',d$undl_id,']'),sep=' | ')
    updateSelectInput(session,'replay_resolution',choices=setNames(as.character(d$undl_id),labels),selected=if(nrow(d))as.character(d$undl_id[1])else character(0))
  })
  output$replay_result <- renderUI({
    req(input$replay_resolution); d <- replay_rows()[as.character(undl_id)==input$replay_resolution];validate(need(nrow(d)==1,'Choose an eligible country and resolution.'))
    p <- d[[score_column(champion)]]; t <- champ$Threshold; actual <- d$aligned
    div(div(class='gp-kpis',kpi('Alignment score',pct(p)),kpi('Model decision',if(p>=t)'Aligned'else 'Not aligned'),kpi('Observed outcome',if(actual==1)'Aligned'else 'Not aligned'),kpi('Result',if(as.integer(p>=t)==actual)'Correct'else 'Incorrect')),p(class='gp-small',paste('Topic:',d$topic,'| Frozen threshold:',t,'| This is a historical test record, not a new forecast.')))
  })
  # Calculate scenario features from exactly the prior calendar years.
  scenario_result <- eventReactive(input$run_scenario,{
    validate(need(scenario_available,'Scenario prediction requires outputs/models/classification_models.rds and data/processed/alignment_history.rds. Historical replay remains available.'))
    code <- input$scenario_country;req(code,input$scenario_year,input$scenario_topic);yr <- as.integer(input$scenario_year);tp <- input$scenario_topic
    validate(need(code!='USA','The USA cannot be compared with itself.'))
    h <- get_history();b <- get_bundle()
    req_cols <- c('ms_code','year','topic','ms_vote','aligned','aligned_china','aligned_russia')
    validate(need(all(req_cols %in% names(h)),'Historical RDS lacks required feature columns. Re-run Phase 3.'))
    d <- h[ms_code==code & year>=2000 & year<yr];validate(need(nrow(d)>0,'No prior voting records for this country.'))
    avg <- function(x) if(any(!is.na(x)))mean(x,na.rm=TRUE)else NA_real_
    recent <- avg(d[year>=yr-3,aligned]);earlier <- avg(d[year>=yr-6 & year<yr-3,aligned]);td <- d[topic==tp]
    x <- data.frame(us_alignment=avg(d$aligned),china_alignment=avg(d$aligned_china),russia_alignment=avg(d$aligned_russia),recent_us_alignment=recent,diplomatic_shift=recent-earlier,abstention_rate=if(any(d$ms_vote %in% c('Y','N','A')))mean(d[ms_vote %in% c('Y','N','A'),ms_vote]=='A')else NA_real_,non_participation_rate=mean(d$ms_vote=='X'),topic_alignment=avg(td$aligned),history_count=sum(!is.na(d$aligned)),topic_history_count=sum(!is.na(td$aligned)),topic=tp)
    validate(need(all(b$preprocessor$numeric %in% names(x)),'Saved model requires a different feature schema.'))
    validate(need(tp %in% b$preprocessor$topic_levels,'This topic was not observed during training.'))
    xx <- preprocess(x,b$preprocessor);m <- b$champion
    p <- switch(m,'Logistic regression'=as.numeric(predict(b$models[[m]],newdata=xx,type='response')),'Decision tree'=as.numeric(predict(b$models[[m]],newdata=xx,type='prob')[,'Aligned']),'Random forest'={requireNamespace('ranger',quietly=TRUE);as.numeric(predict(b$models[[m]],data=xx,num.threads=2)$predictions[,'Aligned'])},stop('Unsupported saved classifier'))
    validate(need(length(p)==1 && is.finite(p),'Model did not return a valid score.'))
    list(code=code,year=yr,topic=tp,p=p,threshold=b$thresholds[[m]],model=m,x=x,missing=sum(!is.finite(unlist(x[b$preprocessor$numeric]))))
  },ignoreInit=TRUE)
  output$scenario_result <- renderUI({
    if(!scenario_available)return(notice('Local model or history file not found. Use historical replay or restore the Phase 3 and Phase 6 RDS outputs.'))
    if(input$run_scenario==0)return(p(class='gp-small','Choose inputs and select Estimate alignment to score a hypothetical resolution.'))
    z <- scenario_result();div(h3(paste(country_label(z$code),'·',z$year,'·',z$topic)),div(class='gp-kpis',kpi('Estimated score',pct(z$p)),kpi('Threshold decision',if(z$p>=z$threshold)'Aligned'else 'Not aligned'),kpi('Prior joint votes',num(z$x$history_count)),kpi('Prior topic votes',num(z$x$topic_history_count))),p(class='gp-small',paste(z$model,'| threshold',z$threshold,'|',z$missing,'missing numeric inputs imputed using training medians. No current-year votes used.')),notice('Exploratory conditional score, not a calibrated probability or a guarantee of diplomatic behaviour.'))
  })

  output$model_compare <- renderPlotly({m <- input$eval_metric;d <- copy(test);setorderv(d,m);bar_plot(d,'Model',m,FALSE,blue)})
  output$confusion <- renderPlotly({
    d <- test[Model==input$eval_model];z <- matrix(c(d$TN,d$FN,d$FP,d$TP),nrow=2)
    labels <- matrix(format(z,big.mark=',',trim=TRUE),nrow=2)
    base_layout(plot_ly(x=c('Not aligned','Aligned'),y=c('Not aligned','Aligned'),z=z,text=labels,type='heatmap',colors=c('#1B3549','#2DD4BF'),showscale=FALSE,hovertemplate='Actual: %{y}<br>Predicted: %{x}<br>Count: %{z}<extra></extra>'),'Predicted','Actual') %>% layout(annotations=unlist(lapply(1:2,function(i)lapply(1:2,function(j)list(x=c('Not aligned','Aligned')[j],y=c('Not aligned','Aligned')[i],text=labels[i,j],showarrow=FALSE,font=list(color='#FFFFFF',size=17)))),recursive=FALSE),margin=list(l=105,r=20,t=15,b=65))
  })
  output$roc <- renderPlotly({p <- plot_ly(curves,x=~FPR,y=~TPR,color=~Model,colors=model_col,type='scatter',mode='lines');p <- add_trace(p,x=c(0,1),y=c(0,1),inherit=FALSE,type='scatter',mode='lines',line=list(color=muted,dash='dash'),name='Chance');base_layout(p,'False positive rate','True positive rate') %>% layout(xaxis=list(range=c(0,1)),yaxis=list(range=c(0,1)))})
  output$pr <- renderPlotly({p <- plot_ly(curves,x=~Recall,y=~Precision,color=~Model,colors=model_col,type='scatter',mode='lines');p <- add_trace(p,x=c(0,1),y=rep(champ$Prevalence,2),inherit=FALSE,type='scatter',mode='lines',line=list(color=muted,dash='dash'),name='Prevalence');base_layout(p,'Recall','Precision') %>% layout(xaxis=list(range=c(0,1)),yaxis=list(range=c(0,1)))})
  output$eval_year <- renderPlotly({
    m <- input$eval_model;d <- rbindlist(list(validation[Model==m,.(Period='2022–23',F1,ROC_AUC)],by_year[Model==m,.(Period=as.character(Year),F1,ROC_AUC)]));d <- melt(d,id.vars='Period',variable.name='Metric',value.name='Score');base_layout(plot_ly(d,x=~Period,y=~Score,color=~Metric,colors=c(teal,blue),type='bar'),'','Score') %>% layout(barmode='group',yaxis=list(range=c(0,1)))
  })
  output$calibration <- renderPlotly({d <- calibration[Model==input$eval_model][order(Mean_Score)];p <- plot_ly(d,x=~Mean_Score,y=~Observed_Alignment,type='scatter',mode='lines+markers',text=~paste('N:',Count),hovertemplate='%{text}<br>Score: %{x:.2f}<br>Observed: %{y:.2f}<extra></extra>',line=list(color=teal));p <- add_trace(p,x=c(0,1),y=c(0,1),inherit=FALSE,type='scatter',mode='lines',line=list(color=muted,dash='dash'),name='Perfect calibration');base_layout(p,'Mean predicted score','Observed alignment') %>% layout(xaxis=list(range=c(0,1)),yaxis=list(range=c(0,1)))})
  output$eval_topic <- renderPlotly({m<-input$eval_metric;d<-copy(by_topic[Model==input$eval_model]);setorderv(d,m);bar_plot(d,'Topic',m,FALSE,teal)})
  output$importance <- renderPlotly(bar_plot(head(importance[order(-Importance)],10)[order(Importance)],'Feature','Importance',FALSE,blue))
  output$intervals <- renderTable(intervals[,.(Model,Metric,Estimate=fmt(Estimate),`Lower 95%`=fmt(Lower_95),`Upper 95%`=fmt(Upper_95),Replicates)],striped=TRUE)
}
shinyApp(ui, server)
