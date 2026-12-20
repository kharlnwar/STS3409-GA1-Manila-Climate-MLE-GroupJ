# Manila Climate Analytics | Interface, styling and controls
library(shiny)
library(plotly)

# Small reusable UI components.
section_card <- function(title, subtitle=NULL, ...) {
  div(class='panelbox', h4(title), if(!is.null(subtitle)) p(class='panel-sub',subtitle), ...)
}

# R 4.0 raw string keeps CSS quotes and backslashes literal.
dashboard_css <- r"---(
:root {
  --ink:#173747;
  --muted:#5c7582;
  --teal:#177c69;
  --line:#e0e9ed;
  --paper:#fff;
  --bg:#edf3f5
}
* {
  box-sizing:border-box
}
body {
  background:var(--bg);
  color:var(--ink);
  font-family:Arial,'Helvetica Neue',sans-serif;
  font-size:14px;
  line-height:1.55
}
.container-fluid {
  max-width:1600px;
  padding-left:26px;
  padding-right:26px
}
h1,h2,h3,h4 {
  letter-spacing:-.025em
}
h3 {
  font-size:26px;
  font-weight:750
}
h4 {
  font-size:16px;
  font-weight:700
}
.hero {
  margin:22px 0 24px;
  border-radius:20px;
  min-height:210px;
  display:flex;
  align-items:center;
  justify-content:space-between;
  overflow:hidden;
  background:linear-gradient(116deg,#112c42 0%,#154c60 62%,#176b70 100%);
  color:#fff;
  padding:30px 36px;
  box-shadow:0 12px 30px #12394c18
}
.hero-copy {
  position:relative;
  z-index:1
}
.eyebrow,.sidebar-kicker {
  font-size:10px;
  letter-spacing:2px;
  font-weight:800;
  color:#8ddbd0
}
.hero h1 {
  font-size:clamp(28px,4vw,48px);
  line-height:1.05;
  margin:12px 0 10px;
  font-weight:800
}
.hero p {
  color:#d5e9ef;
  font-size:15px;
  margin-bottom:20px
}
.hero-tags {
  display:flex;
  flex-wrap:wrap;
  gap:8px
}
.hero-tags span {
  font-size:11px;
  font-weight:600;
  letter-spacing:.3px;
  padding:5px 11px;
  border-radius:30px;
  border:1px solid #ffffff40;
  background:#ffffff12
}
.hero-art {
  width:28%;
  max-width:310px;
  min-width:130px;
  align-self:center
}
.hero-art img {
  width:100%;
  display:block
}
.well {
  background:#fff;
  border:1px solid var(--line);
  border-radius:15px;
  padding:20px;
  box-shadow:0 5px 15px #163d4808
}
.sidebar-kicker {
  color:var(--teal);
  margin:0 0 18px
}
.well h4 {
  margin:12px 0 16px
}
.well hr {
  border-color:var(--line);
  margin:22px 0
}
.control-label {
  font-size:12px;
  color:#425e6d;
  font-weight:700
}
.form-control,.selectize-input {
  border:1px solid #d5e2e6;
  border-radius:8px;
  box-shadow:none;
  min-height:37px
}
.form-control:focus,.selectize-input.focus {
  border-color:#177c69;
  box-shadow:0 0 0 2px #177c6922
}
.preset-row {
  display:flex;
  gap:6px;
  flex-wrap:wrap;
  margin:-2px 0 15px
}
.btn {
  border-radius:8px;
  font-weight:600;
  white-space:normal
}
.btn-default {
  color:var(--ink);
  border-color:#d7e3e8;
  background:#fff
}
.btn-default:hover {
  background:#eaf4f3;
  color:#145d55;
  border-color:#9ccfc5
}
.btn-primary {
  background:#177c69;
  border-color:#177c69
}
.btn-primary:hover {
  background:#126454;
  border-color:#126454
}
.btn-block {
  margin:8px 0
}
.sidebar-foot {
  font-size:11px;
  color:#6b838f;
  margin-top:18px
}
.help-block {
  color:#627a86;
  font-size:12px
}
.irs-bar,.irs-bar-edge,.irs-from,.irs-to,.irs-single {
  background:#177c69!important;
  border-color:#177c69!important
}
.alert {
  border-radius:10px;
  font-size:12px;
  margin:0 0 14px;
  padding:10px 14px
}
.alert-info {
  background:#e5f2ef;
  border:1px solid #c5e5dc;
  color:#235b51
}
.alert-warning {
  background:#fff3e3;
  border-color:#f4d3a8;
  color:#77491e
}
.metric-grid,.overview-grid {
  display:grid;
  grid-template-columns:repeat(4,minmax(0,1fr));
  gap:12px;
  margin:0 0 20px
}
.overview-grid {
  grid-template-columns:repeat(3,minmax(0,1fr));
  margin:0 0 18px
}
.metric {
  --accent:#177c69;
  min-width:0;
  background:#fff;
  border:1px solid var(--line);
  border-top:4px solid var(--accent);
  border-radius:12px;
  padding:14px 14px 16px;
  box-shadow:0 4px 12px #163d4807;
  overflow-wrap:anywhere
}
.metric.blue {
  --accent:#117c9c
}
.metric.orange {
  --accent:#be6237
}
.metric.slate {
  --accent:#57798f
}
.metric small {
  display:block;
  color:#4f6a78;
  font-size:10px;
  letter-spacing:.7px;
  font-weight:700
}
.metric strong {
  display:block;
  font-size:clamp(18px,2.25vw,29px);
  line-height:1.2;
  margin:8px 0 6px;
  color:var(--ink);
  font-variant-numeric:tabular-nums
}
.metric-detail {
  display:block;
  color:#6a818d;
  font-size:11px;
  line-height:1.45
}
.nav-tabs {
  background:#fff;
  padding:5px 6px;
  border:1px solid var(--line);
  border-radius:12px;
  display:flex;
  flex-wrap:wrap;
  gap:2px;
  margin-bottom:12px
}
.nav-tabs>li {
  float:none;
  margin:0
}
.nav-tabs>li>a {
  border:0!important;
  border-radius:8px!important;
  color:#43616f;
  font-size:12px;
  font-weight:700;
  padding:10px 12px;
  margin:0
}
.nav-tabs>li.active>a,.nav-tabs>li.active>a:focus,.nav-tabs>li.active>a:hover {
  background:#174e5d;
  color:#fff
}
.nav-tabs>li>a:hover {
  background:#e8f1f3
}
.tab-intro {
  padding:5px 2px 10px
}
.tab-intro h3 {
  margin:10px 0 4px
}
.tab-intro p {
  color:var(--muted);
  margin:0 0 8px
}
.panelbox {
  background:#fff;
  border:1px solid var(--line);
  border-radius:14px;
  padding:19px 20px;
  margin:0 0 16px;
  box-shadow:0 5px 14px #163d4807;
  overflow-x:auto
}
.panelbox h4 {
  margin:0 0 9px;
  color:var(--ink)
}
.panelbox h4:not(:first-child) {
  margin-top:16px
}
.panel-sub {
  font-size:12px;
  color:var(--muted);
  margin:0 0 13px
}
.table {
  font-size:12px;
  margin-bottom:12px;
  font-variant-numeric:tabular-nums
}
.table>thead>tr>th {
  border-bottom:1px solid #d9e5e8;
  background:#eff5f6;
  color:#315564;
  white-space:nowrap
}
.table>tbody>tr>td {
  border-top:1px solid #e9eff1;
  vertical-align:middle
}
.table-striped>tbody>tr:nth-of-type(odd) {
  background:#f8fafb
}
pre {
  background:#f4f8f9;
  border:1px solid #e0e9ed;
  border-radius:9px;
  font-size:12px;
  color:#244b5a;
  white-space:pre-wrap
}
.app-footer {
  color:#6d8490;
  text-align:center;
  letter-spacing:1px;
  font-size:10px;
  font-weight:600;
  padding:18px 0 26px
}
.shiny-output-error-validation {
  color:#895329
}
.shiny-plot-output,.plotly {
  max-width:100%
}
#timeline,#calendar {
  width:100% !important;
  min-width:0
}
@media(max-width:767px) {
  #timeline { height:360px !important }
  #calendar { height:440px !important }
}
.radio-inline {
  font-size:12px
}
.shiny-input-container:not(.shiny-input-container-inline) {
  width:100%
}
@media(max-width:1200px) {
  .metric-grid {
  grid-template-columns:repeat(2,minmax(0,1fr))
}
.hero {
  padding:26px
}
.nav-tabs>li>a {
  padding:9px 10px
}
}
@media(max-width:767px) {
  .container-fluid {
  padding-left:13px;
  padding-right:13px
}
.hero {
  padding:22px;
  min-height:0;
  margin:13px 0
}
.hero-art {
  display:none
}
.hero h1 {
  font-size:32px
}
.overview-grid {
  grid-template-columns:1fr
}
.metric-grid {
  gap:8px
}
.metric {
  padding:11px
}
.panelbox {
  padding:13px
}
.well {
  padding:16px
}
.nav-tabs>li>a {
  padding:8px 10px
}
.hero p {
  font-size:13px
}
}
.weather-scene {
  position:relative;
  width:100%;
  height:160px;
  overflow:hidden;
  background:radial-gradient(circle at 58% 47%,#ffffff14 0%,transparent 69%)
}
.weather-sun {
  position:absolute;
  width:69px;
  height:69px;
  background:#f4c778;
  border-radius:50%;
  left:57%;
  top:12%;
  box-shadow:0 0 0 10px #f4c77822,0 0 0 20px #f4c77812
}
.weather-cloud {
  position:absolute;
  left:14%;
  top:49%;
  width:65%;
  height:35%;
  border-radius:60px;
  background:#ddf1f0;
  box-shadow:inset 0 -5px 0 #9ec7cc
}
.weather-cloud:before,.weather-cloud:after {
  content:'';
  position:absolute;
  background:#ddf1f0;
  border-radius:50%
}
.weather-cloud:before {
  width:48%;
  height:145%;
  left:10%;
  bottom:20%
}
.weather-cloud:after {
  width:42%;
  height:120%;
  right:12%;
  bottom:12%
}
.weather-rain {
  position:absolute;
  left:25%;
  right:20%;
  top:88%;
  display:flex;
  justify-content:space-around
}
.weather-rain span {
  display:block;
  width:4px;
  height:15px;
  border-radius:4px;
  background:#7bd6d6;
  transform:rotate(23deg)
}

.diagnostic-switch .shiny-input-container {
  width:100%;
  margin-bottom:8px
}
)---"

# Dashboard layout
ui <- fluidPage(
  title='Manila Climate Analytics | Maximum Likelihood Estimation',
  tags$head(
    tags$meta(name = 'viewport', content = 'width=device-width, initial-scale=1'),
    tags$style(HTML(dashboard_css))
  ),
  div(class='hero',
      div(class='hero-copy',div(class='eyebrow','CLIMATE DATA LAB  /  STS3409'),
          h1('Manila Climate Analytics'),
          p('Explore six decades of climate. Fit distributions. Understand uncertainty.'),
          div(class='hero-tags',span('Manila area, Philippines'),span('1950 - 2009'),span('NASA GLDAS 2.0'))),
      div(class = 'hero-art',
          div(class = 'weather-scene',
              div(class = 'weather-sun'),
              div(class = 'weather-cloud'),
              div(class = 'weather-rain', span(), span(), span(), span())
          )
      )
  ),
  sidebarLayout(sidebarPanel(width=3,
    div(class='sidebar-kicker','ANALYSIS CONTROLS'),
    h4('01 / Climate data'),uiOutput('variable_ui'),uiOutput('dates_ui'),
    div(class='preset-row',actionButton('full_period','Full record'),actionButton('last_decade','2000-09')),
    selectInput('resolution','Time-series resolution',c('Daily'='daily','Monthly mean'='monthly','Annual mean'='annual'),selected='monthly'),
    tags$hr(),h4('02 / Inference sample'),
    selectInput('scope','Calendar subset for fitting',
      c('Wet season: June-November'='wet','Dry season: December-May'='dry',
        'All year: pooled baseline'='all'),selected='wet'),
    helpText('Inference uses complete season-year blocks. Explorer charts show all dates in the date filter.'),
    tags$hr(),h4('03 / Statistical model'),
    selectInput('dist','Distribution',c('Normal','Gamma','Weibull','Exponential')),
    checkboxInput('positive','Fit positive values only for positive-support models',TRUE),
    sliderInput('level','Confidence level',min=90,max=99,value=95,step=1,post='%'),
    sliderInput('bins','Histogram bins',min=10,max=100,value=35),
    helpText('Date filters affect the analysis. Resolution changes only the time-series display.'),
    tags$hr(),h4('04 / Dependence-aware intervals'),
    selectInput('boot_B','Season-year resamples',c('199 - explore'=199,'499'=499,'999 - final check'=999),selected=199),
    numericInput('boot_seed','Bootstrap seed',value=3409,min=0,max=2147483647,step=1),
    actionButton('bootstrap','Run season-year bootstrap',class='btn-primary btn-block'),
    helpText('Resamples whole season-years. Assumes years are approximately exchangeable.'),
    tags$hr(),h4('05 / Results'),
    downloadButton('download_fit','Download results',class='btn-block'),
    helpText('CSV includes MLE estimates, confidence intervals and current bootstrap results when available.'),
    div(class='sidebar-foot','Data bundled locally. No browser uploads.')
  ),mainPanel(width=9,
    uiOutput('status'),uiOutput('metrics'),uiOutput('sample_notice'),
    tabsetPanel(id='tabs',
      tabPanel('Overview',div(class='tab-intro',h3('Climate at a glance'),p('Three climate indicators, automatically loaded from the original NASA files.')),
        uiOutput('overview_cards'),
        section_card('Annual climate history','Full record. Each variable is shown in its own units; points are annual means.',plotlyOutput('overview_trends',height='520px')),
        section_card('Data coverage','Assignment audit for all bundled dates, regardless of the current filter.',tableOutput('audit'),textOutput('audit_total'),helpText('PASS checks coverage and counts, not lecturer approval of the regional study area.'))),
      tabPanel('Study design',div(class='tab-intro',h3('Why this model?'),p('Physical support, the analysis population and temporal assumptions.')),
        section_card('Climatological justification',NULL,uiOutput('rationale')),
        section_card('Define the inference sample',NULL,tableOutput('sample_counts'),
          p('Wet and dry subsets use the broad PAGASA convention. They are calendar windows, not estimated monsoon onset dates.'),
          a('PAGASA: Climate of the Philippines',href='https://www.pagasa.dost.gov.ph/information/climate-philippines',target='_blank',rel='noopener'),
          helpText('For a dry block labelled 2000, December 1999 is grouped with January-May 2000. Partial seasons are excluded as whole blocks.')),
        section_card('Season-year audit','Completeness is checked before positive-only rainfall selection.',tableOutput('season_audit')),
        section_card('What the uncertainty estimates mean',NULL,
          p('Wald and profile-likelihood intervals are model-based iid comparators. Profiling handles likelihood asymmetry; it does not automatically correct serial dependence.'),
          p('The additional bootstrap resamples complete calendar/season-year clusters and refits the same marginal distribution. It retains within-block daily sequences and rainfall zeros.'),
          p('Cross-year dependence, long-term trends and remaining within-season distribution changes can still invalidate the interpretation. Inspect residuals and repeat the analysis on shorter stable periods.'),
          p('This implementation studies daily distributions. It does not fit GEV annual extremes or estimate return levels.'))),
      tabPanel('Data explorer',div(class='tab-intro',h3('Explore the climate record'),p('Filter dates, inspect seasons and investigate the distribution of daily observations.')),
        section_card('Climate timeline','Hover for values. Drag to zoom, or use the range slider. Aggregation affects display only.',plotlyOutput('timeline',width='100%',height='440px')),
        fluidRow(column(6,section_card('Daily distribution',NULL,plotOutput('hist',height='280px'))),column(6,section_card('Seasonal patterns','Daily values by calendar month.',plotOutput('season',height='280px')))),
        section_card('Climate calendar','Monthly mean by year. Empty cells represent months outside the selected date range.',plotlyOutput('calendar',width='100%',height='520px')),
        fluidRow(column(6,section_card('Descriptive statistics',NULL,tableOutput('summary'))),column(6,section_card('Data preview','First 12 selected daily records.',tableOutput('preview'))))),
      tabPanel('MLE engine',div(class='tab-intro',h3('Maximum likelihood laboratory'),p('Select a distribution and inspect the estimated parameters and score roots.')),
        uiOutput('fit_cards'),uiOutput('rationale_short'),
        section_card('Model and parameter estimates',NULL,verbatimTextOutput('formula'),tableOutput('estimates'),verbatimTextOutput('fit_summary'),helpText('Normal and Exponential use closed-form solutions; Gamma and Weibull solve a scalar score equation.')),
        section_card('Fitted density','Empirical histogram with the selected probability density.',plotOutput('density',height='340px')),
        section_card('Score functions','The other parameter is held fixed at its MLE; the highlighted root is the estimate.',plotOutput('scores',height='340px'))),
      tabPanel('Likelihood',div(class='tab-intro',h3('Likelihood landscape'),p('Locate the maximum and explore the uncertainty around fitted parameters.')),
        section_card('Relative log-likelihood','Choose a contour or interactive 3D surface for two-parameter models.',radioButtons('surface_mode',NULL,c('2D contour'='contour','3D surface'='surface'),inline=TRUE),plotlyOutput('landscape',height='440px'),helpText('These are iid model-based likelihood-ratio regions. The selected seasonal sample may still be serially dependent. One-parameter models display a curve.')),
        section_card('Profile log-likelihood','Nuisance parameters are re-optimized at each grid point.',plotOutput('profiles',height='380px'),helpText('Dashed lines indicate the confidence cutoff and interval endpoints.'))),
      tabPanel('Inference',div(class='tab-intro',h3('Information and uncertainty'),p('Inspect Fisher information, standard errors and confidence intervals.')),
        section_card('Parameter uncertainty',NULL,plotOutput('ci_plot',height='230px'),helpText('Each row uses its own horizontal parameter scale.')),
        section_card('Wald and profile likelihood confidence intervals',NULL,tableOutput('intervals'),helpText('These are iid model-based comparators. Profiling captures parameter asymmetry, but does not remove temporal dependence. Missing endpoints indicate a failed numerical bracket.')),
        section_card('Profile asymmetry','A ratio near 1 indicates near symmetry; large daily samples may produce nearly symmetric profiles.',tableOutput('asymmetry')),
        section_card('Season-year bootstrap comparison','Run the bootstrap in the sidebar. The MLE point estimate and all three interval methods use the same complete-block sample.',uiOutput('bootstrap_result')),
        section_card('Expected Fisher information',NULL,tableOutput('expected'),h4('Observed information (-Hessian)'),tableOutput('observed'),h4('Inverse expected information (asymptotic covariance)'),tableOutput('covariance'))),
      tabPanel('Diagnostics',
        div(class='tab-intro', h3('How well does the model fit?'),
          p('Compare models, inspect the fitted distribution and check residual patterns.')),
        section_card('Model comparison',
          'Updated automatically. All candidates use the same fitted observations. Lower AIC/BIC indicates a better relative fit; these are descriptive iid rankings under dependence.',
          uiOutput('compare_result')),
        fluidRow(
          column(6, section_card('Q-Q plot',
            'Points near the diagonal indicate agreement. This uses the exact fitted sample, conditional on positive amounts when applicable.',
            plotlyOutput('qq', height='320px'))),
          column(6, section_card('Empirical vs fitted CDF', NULL,
            conditionalPanel(
              condition="input.variable && input.variable.indexOf('precipitation') >= 0 && input.dist !== 'Normal'",
              div(class='diagnostic-switch',
                radioButtons('cdf_view', NULL,
                  c('Positive amounts'='fitted', 'All days, including zeros'='all'),
                  selected='fitted', inline=TRUE))),
            uiOutput('cdf_note'),
            plotlyOutput('cdf', height='320px')))
        ),
        section_card('Residual patterns',
          'Look for changes over time or correlations between days. Rainfall residuals include the observed zero-day frequency when fitting a positive-amount model.',
          div(class='diagnostic-switch',
            radioButtons('residual_view', NULL,
              c('Time plot'='time', 'Autocorrelation'='acf'),
              selected='time', inline=TRUE)),
          conditionalPanel("input.residual_view === 'time'",
            plotlyOutput('residual_timeline', height='320px'),
            helpText('Residuals should remain roughly centred on zero without persistent patterns.')),
          conditionalPanel("input.residual_view === 'acf'",
            plotlyOutput('residual_acf', height='320px'),
            helpText('Pairs use exact calendar-day offsets within the same season-year. Larger correlations indicate remaining temporal dependence.')))
      ),
      tabPanel('Methods & source',div(class='tab-intro',h3('Methods and data provenance'),p('Reproducibility and statistical assumptions.')),
        section_card('NASA data workflow',NULL,p('NASA Giovanni GLDAS_CLSM025_D v2.0, daily area averages, 1950-01-01 to 2009-12-31. Requested bounds (W,S,E,N): 120.75, 14.35, 121.25, 14.85. Giovanni data bounds: 120.875, 14.375, 121.125, 14.625. This is a regional gridded estimate, not a station or nationwide series.'),p('Precipitation: daily mean rate (kg/m2/s) x 86400 = mm/day. Temperature: K - 273.15 = degrees C. Wind speed: m/s. Positive-support distributions fit strictly positive values; when zeros are excluded the model is conditional on positive days.'),p('Original NASA CSV metadata is preserved.'),a('Open NASA Giovanni',href='https://giovanni.gsfc.nasa.gov/',target='_blank',rel='noopener')),
        section_card('Statistical assumptions',NULL,p('The log-likelihood is the sum of log densities, the score is its gradient, and Fisher information is the expected negative Hessian. Profile likelihood fixes one parameter and maximizes over nuisance parameters.'),p('A profile interval satisfies 2 * (maximum log-likelihood - profile log-likelihood) <= the chi-square(1) quantile.'),p('Wald and profile intervals assume iid observations. The whole season-year cluster bootstrap is a separate dependence-aware sensitivity analysis; it assumes approximately exchangeable years and does not eliminate climate trends. AIC/BIC here are descriptive rankings of the same marginal daily sample, not calibrated evidence under dependence.'),
          h4('Primary references'),
          tags$ul(
            tags$li(a('PAGASA: Climate of the Philippines',href='https://www.pagasa.dost.gov.ph/information/climate-philippines',target='_blank')),
            tags$li(a('Martinez-Villalobos & Neelin (2019): physical basis for gamma-like precipitation',href='https://doi.org/10.1175/JAS-D-18-0343.1',target='_blank')),
            tags$li(a('Richardson (1981): stochastic daily weather models',href='https://doi.org/10.1029/WR017i001p00182',target='_blank')),
            tags$li(a('Justus et al. (1978): wind-speed frequency distributions',href='https://journals.ametsoc.org/view/journals/apme/17/3/1520-0450_1978_017_0350_mfewsf_2_0_co_2.xml',target='_blank')),
            tags$li(a('Dunn & Smyth (1996): randomized quantile residuals',href='https://gksmyth.github.io/pubs/residual.pdf',target='_blank')),
            tags$li(a('Dudek et al. (2014): seasonal block bootstrap theory',href='https://mathweb.ucsd.edu/~politis/PAPER/periodicBB.pdf',target='_blank'))),
          helpText('Our whole-year cluster resampling is simpler than the generalized seasonal block-bootstrap algorithm in Dudek et al.; their paper motivates care with seasonality, not a proof of this app for every climate process.')))
    ),div(class='app-footer','MANILA CLIMATE ANALYTICS  /  NASA Giovanni GLDAS v2.0  /  STS3409')
  ))
)

ui
