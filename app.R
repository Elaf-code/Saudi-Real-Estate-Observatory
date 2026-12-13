# ==============================================================================
# app.R : مرصد السوق العقاري السعودي (النسخة الثانية)
# تطوير: إيلاف المنيع (Elaf Almania) - https://github.com/Elaf-code
# ==============================================================================

options(scipen = 999)

library(shiny)
library(bslib)
library(dplyr)
library(plotly)
library(leaflet)
library(DT)
library(ranger)

bundle <- if (file.exists("aqar_bundle.rds")) readRDS("aqar_bundle.rds") else NULL
if (is.null(bundle) || !identical(bundle$version, 8)) {
  stop("شغّل أولاً: source('prep_data.R') لإنشاء ملف البيانات الجديد.")
}
df <- bundle$data
meta <- bundle$meta
models <- bundle$models
cents <- bundle$centroids

GITHUB_URL <- "https://github.com/Elaf-code"
SALE <- "بيع"
RENT <- "إيجار"
NO_DIST <- "غير محدد"
GREEN <- "#1B4332"; CLAY <- "#B5533C"; SAND <- "#E9C46A"
HEAT <- c("#2D6A4F", "#95B46A", "#E9C46A", "#DD8A4B", "#A63A2B")

# ---------------------------------------------------------------- أدوات مساعدة
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a
num <- function(x) if (is.null(x) || length(x) == 0) NA_real_ else suppressWarnings(as.numeric(x[1]))
# رقم داخل المدى المقبول، وإلا يُعتبر فارغاً
in_range <- function(x, lo, hi) { v <- num(x); if (is.na(v) || v < lo || v > hi) NA_real_ else v }
fmt <- function(x) formatC(round(x), format = "f", digits = 0, big.mark = ",")

CITY_EN <- c(
  "الرياض" = "Riyadh", "جدة" = "Jeddah", "الدمام" = "Dammam", "الخبر" = "Al Khobar",
  "مكة المكرمة" = "Makkah", "المدينة المنورة" = "Madinah", "أبها" = "Abha", "الطائف" = "Taif",
  "خميس مشيط" = "Khamis Mushait", "جازان" = "Jazan", "أبو عريش" = "Abu Arish",
  "الظهران" = "Dhahran", "الجبيل" = "Jubail", "بريدة" = "Buraidah", "عنيزة" = "Unaizah",
  "تبوك" = "Tabuk", "حائل" = "Hail", "نجران" = "Najran", "الباحة" = "Al Baha",
  "الهفوف" = "Hofuf", "الدرعية" = "Diriyah", "الزلفي" = "Zulfi", "المجمعة" = "Majmaah",
  "حفر الباطن" = "Hafr Al Batin", "الخرج" = "Al Kharj", "المزاحمية" = "Al Muzahimiyah",
  "احد المسارحة" = "Ahad Al Masarihah", "تاروت" = "Tarout", "رماح" = "Rumah",
  "الهياثم" = "Al Hayathim", "سيهات" = "Saihat", "شقراء" = "Shaqra", "صفوى" = "Safwa",
  "ثول" = "Thuwal", "رياض الخبراء" = "Riyadh Al Khabra", "حوطة بني تميم" = "Hawtat Bani Tamim",
  "القنفذة" = "Al Qunfudhah", "ثادق" = "Thadiq", "العيون" = "Al Oyoun", "رابغ" = "Rabigh",
  "البكيرية" = "Al Bukayriyah", "الغزالة" = "Al Ghazalah", "صامطة" = "Samtah",
  "الدوادمي" = "Al Dawadmi", "الليث" = "Al Lith", "الرس" = "Al Rass", "محايل" = "Mahayel",
  "السليل" = "Al Sulayyil", "تثليث" = "Tathlith"
)
PROP_EN <- c("فيلا" = "Villa", "شقة" = "Apartment", "دور" = "Floor",
             "عمارة" = "Building", "استراحة" = "Rest House", "أخرى" = "Other")

tr_map <- function(x, map, lang) {
  if (lang != "en") return(x)
  out <- unname(map[x]); ifelse(is.na(out), x, out)
}
dist_lookup <- df %>% distinct(district, district_en)
dist_name <- function(x, lang) {
  if (lang != "en") return(x)
  out <- dist_lookup$district_en[match(x, dist_lookup$district)]
  ifelse(is.na(out), x, out)
}

# نص بلغتين داخل الواجهة: التبديل يتم في المتصفح بدون إعادة بناء الصفحة
bi <- function(ar, en) tagList(span(class = "l-ar", ar), span(class = "l-en", en))

# ------------------------------------------------------------- ملخصات الأحياء
dist_stats <- df %>%
  filter(district != NO_DIST) %>%
  group_by(listing_type, city, district) %>%
  summarise(n = n(), med_price = median(price), med_sqm = median(price_per_sqm),
            med_area = median(area), .groups = "drop")

city_stats <- df %>%
  group_by(listing_type, city) %>%
  summarise(n = n(), med_price = median(price), med_sqm = median(price_per_sqm), .groups = "drop")

cities_of <- function(lt) city_stats %>% filter(listing_type == lt) %>% arrange(desc(n)) %>% pull(city)
districts_of <- function(lt, cty) dist_stats %>% filter(listing_type == lt, city == cty) %>% arrange(desc(n)) %>% pull(district)

# ------------------------------------------------------------------- التقدير
predict_band <- function(lt, cty, dst, prop, area, bed, bath, extra = list()) {
  m <- if (lt == SALE) models$sale else models$rent
  def <- m$defaults[match(prop, m$defaults$property_type), ]
  pick <- function(v, name) if (!is.na(v)) v else num(def[[name]])
  cen <- cents[cents$city == cty & cents$district == dst, ]
  x <- tibble(city = cty, district = dst, property_type = prop,
              log_area = log(area), bedrooms = pick(bed, "bedrooms"), bathrooms = pick(bath, "bathrooms"),
              c_grp = factor(cty, levels = m$city_levels), p_grp = factor(prop, levels = m$prop_levels),
              dlat = if (nrow(cen)) cen$dlat[1] else 0, dlon = if (nrow(cen)) cen$dlon[1] else 0)
  for (v in m$extra) x[[v]] <- pick(num(extra[[v]]), v)
  enc <- m$encoder
  cm <- enc$ct$cm[enc$ct$city == cty & enc$ct$property_type == prop]
  cm <- if (length(cm)) cm[1] else enc$global
  d <- enc$dt[enc$dt$city == cty & enc$dt$district == dst, ]
  x$dn <- if (nrow(d)) d$dn[1] else 0L
  x$dte <- cm + if (nrow(d)) d$dr[1] * d$dn[1] / (d$dn[1] + 8) else 0
  q <- predict(m$model, data = x, type = "quantiles", quantiles = c(0.25, 0.5, 0.75))$predictions
  p <- exp(as.numeric(q[1, ])) * area
  list(low = round(p[1], -2), mid = round(p[2], -2), high = round(p[3], -2),
       n_district = x$dn, metrics = m$metrics)
}

# ---------------------------------------------------------------- عناصر الرسم
style_plot <- function(p, dark, ...) {
  fg <- if (dark) "#E8ECE9" else "#1E1E1E"
  grid <- if (dark) "#2C3631" else "#EEEAE2"
  p %>%
    layout(paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
           font = list(color = fg, family = "IBM Plex Sans Arabic, sans-serif"),
           margin = list(t = 10, r = 10, b = 45, l = 10),
           xaxis = list(gridcolor = grid, automargin = TRUE, zeroline = FALSE),
           yaxis = list(gridcolor = grid, automargin = TRUE, zeroline = FALSE), ...) %>%
    config(displayModeBar = FALSE, responsive = TRUE)
}

stat_box <- function(label, value, note = NULL) {
  div(class = "stat", div(class = "stat-label", label), div(class = "stat-value", value),
      if (!is.null(note)) div(class = "stat-note", note))
}

empty_box <- function(msg) div(class = "empty", msg)

open_js <- function(lt, cty, dst) {
  sprintf("Shiny.setInputValue('open_district', %s, {priority: 'event'})",
          jsonlite::toJSON(c(lt, cty, dst)))
}

deal_gauge <- function(ask, res, lang) {
  t <- function(ar, en) if (lang == "en") en else ar
  lo <- min(res$low * 0.7, ask * 0.95); hi <- max(res$high * 1.3, ask * 1.05)
  pos <- function(v) round((v - lo) / (hi - lo) * 100, 2)
  verdict <- if (ask < res$low) {
    list("good", t("أقل من النطاق العادل، تأكد من حالة العقار", "Below the fair range, check the property's condition"))
  } else if (ask <= res$high) {
    list("fair", t("ضمن النطاق العادل", "Within the fair range"))
  } else list("high", t("أعلى من النطاق العادل", "Above the fair range"))
  diff <- round((ask - res$mid) / res$mid * 100)
  diff_txt <- if (diff == 0) t("مطابق للتقدير المركزي", "Equal to the central estimate") else
    paste0(abs(diff), "% ", if (diff > 0) t("فوق التقدير المركزي", "above the central estimate") else t("تحت التقدير المركزي", "below the central estimate"))
  div(class = "gauge-wrap",
    div(class = paste("verdict", verdict[[1]]), verdict[[2]]),
    div(class = "gauge", dir = "ltr",
      div(class = "gauge-zone z-good", style = sprintf("left:0;width:%s%%", pos(res$low))),
      div(class = "gauge-zone z-fair", style = sprintf("left:%s%%;width:%s%%", pos(res$low), pos(res$high) - pos(res$low))),
      div(class = "gauge-zone z-high", style = sprintf("left:%s%%;width:%s%%", pos(res$high), 100 - pos(res$high))),
      div(class = "gauge-mid", style = sprintf("left:%s%%", pos(res$mid))),
      div(class = "gauge-pin", style = sprintf("left:%s%%", pos(ask)))
    ),
    div(class = "gauge-legend", dir = "ltr",
      span(class = "key k-good", t("أقل", "Below")), span(class = "key k-fair", t("عادل", "Fair")),
      span(class = "key k-high", t("أعلى", "Above")), span(class = "key k-pin", t("سعرك", "Your price"))),
    div(class = "small-muted", diff_txt)
  )
}

installment <- function(loan, rate, years) {
  r <- rate / 100 / 12; n <- years * 12
  if (r == 0) loan / n else loan * r / (1 - (1 + r)^-n)
}

# ==============================================================================
# الواجهة
# ==============================================================================
css <- "
:root { --green:#1B4332; --clay:#B5533C; --card:#FFFFFF; --line:#E7E2D9; --soft:#F2EFE8; --muted:#66665F; --ink:#16241D; --accent:#1B4332; }
[data-bs-theme=dark] { --card:#1A221E; --line:#2C3631; --soft:#202A25; --muted:#A9B3AD; --ink:#EEF3F0; --accent:#6FCF9F; }
html[lang=ar] .l-en { display:none !important; }
html[lang=en] .l-ar { display:none !important; }
html { scroll-behavior:smooth; }
body { font-family:'IBM Plex Sans Arabic',sans-serif; line-height:1.7; overflow-x:hidden; }
[data-bs-theme=light] body { background:#F9F8F6; }
h1,h2,h3,h4,h5 { color:var(--ink); font-weight:700; }
.navbar { border-bottom:1px solid var(--line); background:var(--bs-body-bg) !important; position:sticky; top:0; z-index:1030; }
.navbar-brand { font-weight:700; color:var(--accent) !important; margin-inline-end:24px; }
.navbar .nav-link { border-bottom:2px solid transparent; transition:color .2s, border-color .2s; }
.navbar .nav-link.active { color:var(--accent) !important; border-bottom-color:var(--clay); }
.container-fluid { max-width:1200px; }
.tab-content > .tab-pane { padding:28px 0 8px; }
.tab-content > .active { animation:rise .35s ease both; }
@keyframes rise { from { opacity:0; transform:translateY(10px); } to { opacity:1; transform:none; } }
@media (prefers-reduced-motion:reduce) { .tab-content > .active { animation:none; } html { scroll-behavior:auto; } }
.page-title { font-size:1.6rem; margin-bottom:2px; }
.page-sub { color:var(--muted); margin-bottom:20px; }
.card { background:var(--card); border:1px solid var(--line); border-radius:16px; box-shadow:0 2px 12px rgba(20,40,30,.05); }
.card-header { background:transparent; border-bottom:1px solid var(--line); font-weight:700; }
.grid { display:grid; gap:16px; grid-template-columns:repeat(auto-fit,minmax(230px,1fr)); margin-bottom:18px; }
.split { display:grid; gap:18px; grid-template-columns:minmax(280px,360px) minmax(0,1fr); align-items:start; }
.split > * { min-width:0; }
@media (max-width:860px) { .split { grid-template-columns:minmax(0,1fr); } }
.hero { padding:26px 0 30px; }
.hero h1 { font-size:clamp(1.7rem,3.6vw,2.6rem); max-width:760px; line-height:1.35; }
.hero p { font-size:1.08rem; color:var(--muted); max-width:640px; }
.action, .action:hover, .action strong, .action span { text-decoration:none !important; }
.action { display:block; width:100%; text-align:start; background:var(--card); border:1px solid var(--line); border-radius:16px; padding:22px; color:inherit; transition:transform .18s, border-color .18s, box-shadow .18s; }
.action:hover, .action:focus-visible { transform:translateY(-4px); border-color:var(--accent); box-shadow:0 10px 24px rgba(20,40,30,.10); color:inherit; }
.action strong { display:block; font-size:1.12rem; color:var(--accent); margin-bottom:6px; }
.action span { color:var(--muted); font-size:.93rem; }
.stat { background:var(--card); border:1px solid var(--line); border-radius:14px; padding:16px 18px; }
.stat-label { color:var(--muted); font-size:.85rem; }
.stat-value { font-size:1.45rem; font-weight:700; color:var(--accent); direction:ltr; text-align:start; }
html[lang=ar] .stat-value { text-align:right; }
.stat-note { color:var(--muted); font-size:.82rem; }
.d-card { cursor:pointer; background:var(--card); border:1px solid var(--line); border-radius:14px; padding:14px 16px; text-align:start; color:inherit; width:100%; transition:transform .15s, border-color .15s; }
.d-card:hover, .d-card:focus-visible { transform:translateY(-3px); border-color:var(--accent); }
.d-card h6 { font-weight:700; margin:0 0 4px; color:var(--accent); font-size:1.02rem; }
.meter { height:8px; border-radius:6px; background:var(--soft); overflow:hidden; margin:6px 0; }
.meter > div { height:100%; background:var(--accent); border-radius:6px; transition:width .5s ease; }
.small-muted { color:var(--muted); font-size:.85rem; }
.note { background:var(--soft); border-inline-start:4px solid var(--accent); border-radius:10px; padding:12px 16px; margin-bottom:16px; }
.empty { border:1px dashed var(--line); border-radius:14px; padding:34px; text-align:center; color:var(--muted); }
.result { background:linear-gradient(135deg,#1B4332,#24573F); color:#F9F8F6; border-radius:16px; padding:22px; margin-bottom:16px; }
.result .range { font-size:clamp(1.4rem,3vw,1.9rem); font-weight:700; color:#F4E3C1; }
.badge-conf { display:inline-block; background:rgba(255,255,255,.14); border-radius:20px; padding:2px 12px; font-size:.82rem; }
.verdict { font-weight:700; font-size:1.05rem; margin-bottom:14px; }
.verdict.good { color:#2F8F5B; } .verdict.fair { color:#B7862B; } .verdict.high { color:#C4472F; }
.gauge { position:relative; height:18px; margin:10px 6px; }
.gauge-zone { position:absolute; top:0; height:18px; }
.z-good { background:#74B88F; border-radius:9px 0 0 9px; } .z-fair { background:#E9C46A; } .z-high { background:#D9775F; border-radius:0 9px 9px 0; }
.gauge-mid { position:absolute; top:0; width:2px; height:18px; background:#4A3B12; }
.gauge-pin { position:absolute; top:-7px; width:6px; height:32px; margin-left:-3px; border-radius:4px; background:var(--ink); border:1px solid var(--card); transition:left .5s ease; }
.gauge-legend { display:flex; gap:14px; justify-content:center; font-size:.8rem; flex-wrap:wrap; }
.key::before { content:''; display:inline-block; width:10px; height:10px; border-radius:3px; margin-right:5px; }
.k-good::before { background:#74B88F; } .k-fair::before { background:#E9C46A; } .k-high::before { background:#D9775F; } .k-pin::before { background:var(--ink); }
.btn-primary { background:#1B4332; border-color:#1B4332; }
.btn-ghost { border:1px solid var(--line); background:var(--card); color:inherit; border-radius:10px; }
table.cmp { width:100%; } table.cmp th, table.cmp td { padding:10px; border-bottom:1px solid var(--line); text-align:start; }
table.cmp td.best { color:var(--accent); font-weight:700; }
.table-scroll { overflow-x:auto; }
.leaflet-container { border-radius:12px; z-index:1; direction:ltr; }
[data-bs-theme=dark] .leaflet-tile-pane { filter:invert(1) hue-rotate(180deg) brightness(.9) contrast(.9); }
.irs { direction:ltr; }
html[dir=rtl] .selectize-control, html[dir=rtl] .form-control { text-align:right; }
input.shiny-input-number { direction:ltr; }
.recalculating { opacity:.55; transition:opacity .2s; }
.gh-link { display:inline-block; margin-top:6px; color:var(--accent); text-decoration:none; font-weight:600; }
footer { text-align:center; color:var(--muted); border-top:1px solid var(--line); padding:22px; margin-top:30px; font-size:.9rem; }
"

js <- "
function westernDigits(v) {
  return v.replace(/[\\u0660-\\u0669]/g, function(d) { return d.charCodeAt(0) - 1632; }).replace(/\\u066B/g, '.').replace(/[\\u066C,]/g, '');
}
document.addEventListener('input', function(e) {
  if (e.target.matches && e.target.matches('input.shiny-input-number')) {
    var v = westernDigits(e.target.value);
    if (v !== e.target.value) e.target.value = v;
  }
}, true);
$(function() {
  $('input.shiny-input-number').attr({type: 'text', inputmode: 'decimal'});
});
Shiny.addCustomMessageHandler('lang', function(l) {
  var h = document.documentElement;
  h.setAttribute('lang', l); h.setAttribute('dir', l === 'en' ? 'ltr' : 'rtl');
  document.title = l === 'en' ? 'Saudi Real Estate Observatory' : 'مرصد السوق العقاري السعودي';
});
$(document).on('shown.bs.tab', function() {
  window.scrollTo({top: 0, behavior: 'smooth'});
});
$(document).on('click', '.navbar .nav-link', function() {
  var menu = document.querySelector('.navbar-collapse.show');
  if (menu) bootstrap.Collapse.getOrCreateInstance(menu).hide();
});
"

lt_radio <- function(id) radioButtons(id, bi("نوع العملية", "Transaction"), inline = TRUE,
  choiceNames = list(bi("شراء", "Buy"), bi("إيجار سنوي", "Annual rent")), choiceValues = list(SALE, RENT))
sel <- function(id, ar, en, ...) selectInput(id, bi(ar, en), choices = NULL, ...)
page_head <- function(ar, en, sub_ar, sub_en) tagList(h2(class = "page-title", bi(ar, en)), div(class = "page-sub", bi(sub_ar, sub_en)))
panel <- function(value, ar, en, ...) nav_panel(title = bi(ar, en), value = value, ...)

ui <- function(request) page_navbar(
  id = "nav", fillable = FALSE,
  title = bi("مرصد العقار السعودي", "Saudi Real Estate"),
  window_title = "مرصد السوق العقاري السعودي",
  theme = bs_theme(version = 5, primary = GREEN, secondary = CLAY,
                   base_font = font_collection(font_google("IBM Plex Sans Arabic", local = FALSE), "sans-serif")),
  header = tags$head(tags$style(HTML(css)), tags$script(HTML(js)),
                     tags$script(HTML("document.documentElement.lang='ar';document.documentElement.dir='rtl';"))),
  footer = tags$footer(
    div(bi("© 2026 تم التطوير بواسطة إيلاف المنيع | جميع الحقوق محفوظة",
           "© 2026 Developed by Elaf Almania | All rights reserved")),
    tags$a(href = GITHUB_URL, target = "_blank", rel = "noopener", class = "gh-link", dir = "ltr",
           icon("github"), " github.com/Elaf-code")),

  # ---------------------------------------------------------------- الرئيسية
  panel("home", "الرئيسية", "Home",
    div(class = "hero",
      h1(bi("وين تسكن، وكم السعر المعقول؟", "Where can you live, and what is a fair price?")),
      p(bi("أداة تقرأ آلاف عروض البيع والإيجار في السعودية وتساعدك تقرر.",
           "A tool that reads thousands of sale and rental listings in Saudi Arabia to help you decide."))),
    div(class = "grid",
      actionLink("go_salary", class = "action", label = tagList(strong(bi("وين أقدر أسكن براتبي؟", "Where can my salary take me?")), span(bi("أدخل راتبك وشوف الأحياء المناسبة", "Enter your salary and see matching districts")))),
      actionLink("go_estimate", class = "action", label = tagList(strong(bi("هل السعر معقول؟", "Is this price fair?")), span(bi("قدّر السعر العادل وقيّم العرض", "Estimate a fair price and check a deal")))),
      actionLink("go_explore", class = "action", label = tagList(strong(bi("استكشف الخريطة", "Explore the map")), span(bi("خريطة حرارية لسعر المتر", "A heat map of price per m²")))),
      actionLink("go_compare", class = "action", label = tagList(strong(bi("قارن الأحياء", "Compare districts")), span(bi("حتى ثلاثة أحياء جنب بعض", "Up to three districts side by side"))))
    ),
    uiOutput("home_stats")
  ),

  # ------------------------------------------------------------------ الراتب
  panel("salary", "ميزانيتي", "My budget",
    page_head("وين أقدر أسكن براتبي؟", "Where can my salary take me?",
              "نحسب سقف ميزانيتك ثم نعرض الأحياء التي تناسبه.", "We work out your ceiling, then list the districts that fit it."),
    div(class = "split",
      card(card_body(
        lt_radio("s_lt"),
        numericInput("s_salary", bi("الراتب الشهري (ريال)", "Monthly salary (SAR)"), 15000, min = 0, step = 500),
        sliderInput("s_pct", bi("أقصى نسبة من الراتب للسكن", "Max share of salary for housing"), 10, 60, 33, step = 1, post = "%"),
        conditionalPanel("input.s_lt == 'بيع'",
          numericInput("s_oblig", bi("التزامات شهرية أخرى", "Other monthly obligations"), 0, min = 0, step = 500),
          numericInput("s_down", bi("الدفعة الأولى المتوفرة (ريال)", "Down payment available (SAR)"), 150000, min = 0, step = 10000),
          numericInput("s_rate", bi("هامش الربح السنوي (%)", "Annual profit rate (%)"), 4.5, min = 0, max = 20, step = 0.1),
          numericInput("s_years", bi("مدة التمويل (سنوات)", "Term (years)"), 25, min = 1, max = 30)),
        sel("s_city", "المدينة", "City"),
        sel("s_prop", "نوع العقار", "Property type"),
        numericInput("s_area", bi("أقل مساحة تناسبك (م²)", "Minimum area (m²)"), 0, min = 0, step = 25)
      )),
      div(uiOutput("s_summary"),
          div(style = "max-width:260px", sel("s_sort", "ترتيب الأحياء", "Sort districts")),
          uiOutput("s_districts"))
    )
  ),

  # ----------------------------------------------------------------- استكشاف
  panel("explore", "استكشف", "Explore",
    page_head("استكشف السوق", "Explore the market", "اضغط أي حي على الخريطة أو في الجدول لفتح بطاقته.", "Click any district on the map or table to open its profile."),
    card(card_body(
      lt_radio("x_lt"),
      div(class = "grid",
        sel("x_city", "المدينة", "City"), sel("x_prop", "نوع العقار", "Property type"), sel("x_dist", "الحي", "District"),
        numericInput("x_max", bi("أقصى سعر (اتركه فارغاً للكل)", "Max price (blank for all)"), NA, min = 0, step = 50000),
        numericInput("x_area", bi("أقل مساحة (م²)", "Min area (m²)"), 0, min = 0, step = 25)),
      actionButton("x_reset", bi("إعادة ضبط", "Reset"), class = "btn-ghost")
    )),
    uiOutput("x_summary"),
    navset_card_underline(id = "x_tabs",
      nav_panel(bi("الخريطة الحرارية", "Heat map"), value = "map",
        radioButtons("x_layer", NULL, inline = TRUE, choiceValues = list("district", "listing"),
                     choiceNames = list(bi("حسب الحي", "By district"), bi("كل عرض", "Each listing"))),
        uiOutput("map_note"), leafletOutput("map", height = "500px")),
      nav_panel(bi("التوزيع", "Distribution"), value = "dist", plotlyOutput("x_hist", height = "400px")),
      nav_panel(bi("العروض", "Listings"), value = "table", DTOutput("x_table"))
    )
  ),

  # ----------------------------------------------------------------- التقدير
  panel("estimate", "قدّر السعر", "Estimate",
    page_head("هل السعر معقول؟", "Is this price fair?", "النتيجة تتحدث تلقائياً مع كل تغيير.", "The result updates as you change the inputs."),
    div(class = "split",
      card(card_body(
        lt_radio("e_lt"),
        sel("e_city", "المدينة", "City"), sel("e_dist", "الحي", "District"), sel("e_prop", "نوع العقار", "Property type"),
        numericInput("e_area", bi("المساحة (م²)", "Area (m²)"), 250, min = 20, step = 10),
        numericInput("e_bed", bi("غرف النوم", "Bedrooms"), 4, min = 0, max = 20),
        numericInput("e_bath", bi("دورات المياه", "Bathrooms"), 3, min = 0, max = 20),
        conditionalPanel("input.e_lt == 'إيجار'",
          accordion(open = FALSE, accordion_panel(bi("تفاصيل أكثر (تزيد الدقة)", "More details (better accuracy)"), value = "more",
            numericInput("e_age", bi("عمر العقار (سنوات)", "Property age (years)"), NA, min = 0, max = 60),
            numericInput("e_living", bi("عدد الصالات", "Living rooms"), NA, min = 0, max = 10),
            checkboxGroupInput("e_has", bi("المواصفات الموجودة", "Features present"), choiceValues = as.list(c("furnished", "ac", "elevator", "pool", "duplex", "kitchen", "garage", "maid", "driver", "basement")),
              choiceNames = list(bi("مؤثث", "Furnished"), bi("مكيفات", "AC"), bi("مصعد", "Elevator"), bi("مسبح", "Pool"), bi("دوبلكس", "Duplex"), bi("مطبخ", "Kitchen"), bi("كراج", "Garage"), bi("غرفة خادمة", "Maid room"), bi("غرفة سائق", "Driver room"), bi("قبو", "Basement")))))),
        hr(),
        numericInput("e_ask", bi("السعر المعروض عليك (ريال)", "Asking price (SAR)"), NA, min = 0, step = 10000)
      )),
      div(uiOutput("e_result"), uiOutput("e_deal"), uiOutput("e_similar"), uiOutput("e_drivers"))
    )
  ),

  # ------------------------------------------------------------------ مقارنة
  panel("compare", "قارن", "Compare",
    page_head("قارن الأحياء", "Compare districts", "اختر من حيين إلى ثلاثة.", "Pick two or three."),
    card(card_body(
      lt_radio("c_lt"),
      div(class = "grid", sel("c_city", "المدينة", "City"),
          selectizeInput("c_dists", bi("الأحياء", "Districts"), choices = NULL, multiple = TRUE, options = list(maxItems = 3)))
    )),
    uiOutput("c_table"),
    conditionalPanel("input.c_dists && input.c_dists.length > 1", card(card_body(plotlyOutput("c_plot", height = "320px"))))
  ),

  # -------------------------------------------------------------------- السوق
  panel("insights", "السوق والمنهجية", "Market & method",
    page_head("قراءة في السوق", "Reading the market", "لقطة مقطعية من العروض المعلنة، وليست سلسلة زمنية.", "A snapshot of asking prices, not a time series."),
    div(class = "grid", style = "grid-template-columns:repeat(auto-fit,minmax(320px,1fr))",
      card(card_header(bi("أعلى المدن في وسيط سعر متر البيع", "Cities by median sale price per m²")), plotlyOutput("i_city", height = "340px")),
      card(card_header(bi("العائد الإيجاري التقريبي للفلل", "Indicative gross rental yield, villas")), plotlyOutput("i_yield", height = "340px"),
           card_body(div(class = "small-muted", bi("إيجار المتر السنوي ÷ سعر متر البيع، فلل مقابل فلل، للمدن التي فيها 20 عرضاً على الأقل في كل جانب. لا يشمل المصاريف.",
                                              "Annual rent per m² ÷ sale price per m², villas only, cities with at least 20 listings on each side. Before costs."))))),
    uiOutput("method")
  ),

  nav_spacer(),
  nav_item(actionLink("lang_btn", bi("English", "العربية"), class = "nav-link")),
  nav_item(tags$a(href = GITHUB_URL, target = "_blank", rel = "noopener", class = "nav-link", title = "GitHub", `aria-label` = "GitHub", icon("github"))),
  nav_item(input_dark_mode(id = "mode", mode = "light"))
)

# ==============================================================================
# الخادم
# ==============================================================================
server <- function(input, output, session) {
  lang <- reactiveVal("ar")
  t <- function(ar, en) if (lang() == "en") en else ar
  dark <- reactive(identical(input$mode, "dark"))
  sar <- function() t("ريال", "SAR")
  sqm <- function() t("ريال/م²", "SAR/m²")

  observeEvent(input$lang_btn, {
    lang(if (lang() == "ar") "en" else "ar")
    session$sendCustomMessage("lang", lang())
  })
  observeEvent(input$go_salary, nav_select("nav", "salary"))
  observeEvent(input$go_estimate, nav_select("nav", "estimate"))
  observeEvent(input$go_explore, nav_select("nav", "explore"))
  observeEvent(input$go_compare, nav_select("nav", "compare"))

  # ------------------------------------------- القوائم (تحتفظ بالاختيار دائماً)
  fill <- function(id, values, labels, keep = isolate(input[[id]]), default = values[1]) {
    selected <- if (length(keep) && all(keep %in% values)) keep else default
    updateSelectInput(session, id, choices = setNames(values, labels), selected = selected)
  }
  city_select <- function(id, lt) {
    cs <- cities_of(lt)
    fill(id, cs, tr_map(cs, CITY_EN, lang()), default = if ("الرياض" %in% cs) "الرياض" else cs[1])
  }
  prop_select <- function(id, lt, cty, with_all = TRUE) {
    p <- df %>% filter(listing_type == lt, city == cty) %>% count(property_type, sort = TRUE) %>% pull(property_type)
    if (with_all) fill(id, c("all", p), c(t("الكل", "All"), tr_map(p, PROP_EN, lang())))
    else fill(id, p, tr_map(p, PROP_EN, lang()))
  }

  observe({ city_select("s_city", req(input$s_lt)) })
  observe({ prop_select("s_prop", req(input$s_lt), req(input$s_city)) })
  observe({ fill("s_sort", c("count", "cheap", "large"),
                 c(t("الأكثر خيارات", "Most choices"), t("الأرخص للمتر", "Lowest price per m²"), t("الأكبر مساحة", "Largest area"))) })
  observe({ city_select("x_city", req(input$x_lt)) })
  observe({ prop_select("x_prop", req(input$x_lt), req(input$x_city)) })
  observe({
    d <- districts_of(req(input$x_lt), req(input$x_city))
    fill("x_dist", c("all", d), c(t("الكل", "All"), dist_name(d, lang())))
  })
  observe({ city_select("e_city", req(input$e_lt)) })
  observe({ d <- districts_of(req(input$e_lt), req(input$e_city)); fill("e_dist", d, dist_name(d, lang())) })
  observe({ prop_select("e_prop", req(input$e_lt), req(input$e_city), with_all = FALSE) })
  observe({ city_select("c_city", req(input$c_lt)) })

  pending_compare <- reactiveVal(NULL)
  observe({
    lt <- req(input$c_lt); cty <- req(input$c_city)
    d <- districts_of(lt, cty)
    keep <- isolate(pending_compare() %||% input$c_dists)
    keep <- intersect(keep, d)
    updateSelectizeInput(session, "c_dists", choices = setNames(d, dist_name(d, lang())),
                         selected = if (length(keep)) keep else head(d, 2))
  })

  # ---------------------------------------------------------------- الرئيسية
  output$home_stats <- renderUI({
    med <- function(lt, col) median(df[[col]][df$listing_type == lt & df$city == "الرياض"])
    div(class = "grid",
      stat_box(t("عقار بعد التنظيف", "Clean listings"), fmt(meta$n_final_rows), t(paste("من", fmt(meta$n_raw_total), "سجل"), paste("from", fmt(meta$n_raw_total), "records"))),
      stat_box(t("وسيط متر البيع في الرياض", "Riyadh median sale per m²"), fmt(med(SALE, "price_per_sqm")), sar()),
      stat_box(t("وسيط الإيجار السنوي في الرياض", "Riyadh median annual rent"), fmt(med(RENT, "price")), sar()),
      stat_box(t("خطأ التقدير الوسيط للبيع", "Median sale estimate error"), paste0(models$sale$metrics$mdape, "%"), t("مقاس على بيانات لم يرها النموذج", "Measured on unseen data")))
  })

  # ------------------------------------------------------------------ الراتب
  budget <- reactive({
    lt <- req(input$s_lt); salary <- num(input$s_salary); pct <- num(input$s_pct)
    validate(need(!is.na(salary) && salary > 0, t("أدخل راتبك الشهري.", "Enter your monthly salary.")))
    if (lt == RENT) return(list(lt = lt, max = salary * 12 * pct / 100, monthly = salary * pct / 100))
    oblig <- num(input$s_oblig); down <- num(input$s_down); rate <- num(input$s_rate); years <- num(input$s_years)
    validate(need(all(!is.na(c(oblig, down, rate, years))) && oblig >= 0 && down >= 0 && rate >= 0 && rate <= 30 && years >= 1 && years <= 40,
                  t("تأكد من قيم التمويل.", "Check the financing values.")))
    monthly <- max(salary * pct / 100 - oblig, 0)
    loan <- monthly / installment(1, rate, years)
    list(lt = lt, max = loan + down, monthly = monthly, loan = loan, down = down)
  })

  salary_pool <- reactive({
    cty <- req(input$s_city); prop <- req(input$s_prop)
    d <- df %>% filter(listing_type == input$s_lt, city == cty)
    if (prop != "all") d <- d %>% filter(property_type == prop)
    a <- num(input$s_area); if (!is.na(a) && a > 0) d <- d %>% filter(area >= a)
    d
  })

  affordable <- reactive({
    b <- budget(); d <- salary_pool()
    d %>% filter(district != NO_DIST) %>% group_by(district) %>%
      summarise(total = n(), n = sum(price <= b$max),
                med_price = median(price[price <= b$max]), med_area = median(area[price <= b$max]),
                med_sqm = median(price_per_sqm[price <= b$max]), .groups = "drop") %>%
      filter(n >= 2) %>% mutate(share = n / total)
  })

  output$s_summary <- renderUI({
    b <- budget(); d <- salary_pool(); k <- sum(d$price <= b$max)
    tagList(
      div(class = "grid",
        stat_box(if (b$lt == SALE) t("أقصى سعر عقار تقريبي", "Approximate max property price") else t("أقصى إيجار سنوي", "Max annual rent"), fmt(b$max), sar()),
        stat_box(if (b$lt == SALE) t("القسط الشهري المتاح", "Available monthly installment") else t("ما يعادله شهرياً", "Monthly equivalent"), fmt(b$monthly), sar()),
        stat_box(t("عروض تناسبك", "Listings within reach"), fmt(k), paste0(if (nrow(d)) round(100 * k / nrow(d)) else 0, "% ", t("من المعروض بنفس المواصفات", "of matching listings")))),
      if (b$lt == SALE) div(class = "note small-muted", t("حساب تقديري وليس عرض تمويل. لكل جهة تمويلية شروطها ورسومها.", "An estimate, not a financing offer. Each lender has its own rules and fees.")))
  })

  output$s_districts <- renderUI({
    b <- budget(); a <- affordable()
    if (!nrow(a)) return(empty_box(t("لا يوجد حي فيه عرضان على الأقل ضمن ميزانيتك. جرّب مدينة أخرى أو نوعاً آخر أو مساحة أقل.",
                                     "No district has at least two listings within reach. Try another city, type or a smaller area.")))
    a <- switch(req(input$s_sort), cheap = arrange(a, med_sqm), large = arrange(a, desc(med_area)), arrange(a, desc(n)))
    tagList(
      div(class = "grid", lapply(seq_len(min(nrow(a), 12)), function(i) {
        r <- a[i, ]
        tags$button(class = "d-card", type = "button", onclick = open_js(b$lt, input$s_city, r$district),
          h6(dist_name(r$district, lang())),
          div(class = "meter", div(style = sprintf("width:%d%%", round(100 * r$share)))),
          div(class = "small-muted", paste0(r$n, " ", t("من", "of"), " ", r$total, " ", t("عرض ضمن ميزانيتك", "listings within reach"))),
          div(paste0(t("وسيط السعر ", "Median price "), fmt(r$med_price), " ", sar())),
          div(class = "small-muted", paste0(t("وسيط المساحة ", "Median area "), fmt(r$med_area), t(" م²", " m²"))))
      })),
      if (nrow(a) > 12) div(class = "small-muted", t(paste("يظهر 12 حياً من", nrow(a)), paste("Showing 12 of", nrow(a), "districts"))))
  })

  # ----------------------------------------------------------------- استكشاف
  observeEvent(input$x_reset, {
    updateSelectInput(session, "x_prop", selected = "all")
    updateSelectInput(session, "x_dist", selected = "all")
    updateNumericInput(session, "x_max", value = NA)
    updateNumericInput(session, "x_area", value = 0)
  })

  explore <- reactive({
    d <- df %>% filter(listing_type == req(input$x_lt), city == req(input$x_city))
    prop <- req(input$x_prop); if (prop != "all") d <- d %>% filter(property_type == prop)
    dst <- req(input$x_dist); if (dst != "all") d <- d %>% filter(district == dst)
    m <- num(input$x_max); if (!is.na(m) && m > 0) d <- d %>% filter(price <= m)
    a <- num(input$x_area); if (!is.na(a) && a > 0) d <- d %>% filter(area >= a)
    d
  })

  output$x_summary <- renderUI({
    d <- explore()
    if (!nrow(d)) return(empty_box(t("لا توجد عروض بهذه المعايير.", "No listings match these filters.")))
    div(class = "grid",
      stat_box(t("عدد العروض", "Listings"), fmt(nrow(d))),
      stat_box(t("وسيط السعر", "Median price"), fmt(median(d$price)), sar()),
      stat_box(t("وسيط سعر المتر", "Median price per m²"), fmt(median(d$price_per_sqm)), sqm()),
      stat_box(t("وسيط المساحة", "Median area"), fmt(median(d$area)), t("م²", "m²")))
  })

  map_data <- reactive({
    d <- explore()
    if (identical(input$x_layer, "listing")) {
      d %>% filter(has_valid_coords) %>% transmute(lat = lat_plot, lon = lon_plot, district, value = price_per_sqm, price, n = 1L)
    } else {
      d %>% filter(district != NO_DIST) %>% group_by(city, district) %>%
        summarise(value = median(price_per_sqm), price = median(price), n = n(), .groups = "drop") %>%
        inner_join(cents, by = c("city", "district")) %>% rename(lat = dlat, lon = dlon)
    }
  })

  output$map_note <- renderUI({
    d <- explore(); shown <- sum(map_data()$n)
    txt <- paste0(t("على الخريطة ", "On the map: "), fmt(shown), t(" من ", " of "), fmt(nrow(d)), t(" عرض.", " listings."))
    if (input$x_lt == RENT) txt <- paste(txt, if (input$x_layer == "listing") t("عروض الإيجار بلا إحداثيات، اختر «حسب الحي».", "Rental listings have no coordinates; choose \"By district\".") else t("مواقع أحياء الإيجار تقريبية ومأخوذة من عروض البيع.", "Rental district positions are approximate, taken from sale listings."))
    div(class = "small-muted", txt)
  })

  # الخريطة تُنشأ مرة واحدة ثم تُحدَّث طبقاتها فقط، فلا تومض ولا تظهر أخطاء عند التنقل
  output$map <- renderLeaflet(
    leaflet(options = leafletOptions(maxZoom = 16, zoomAnimation = FALSE, markerZoomAnimation = FALSE)) %>% setView(45, 24, 5))

  map_ready <- reactiveVal(FALSE)
  observeEvent(input$map_zoom, map_ready(TRUE), once = TRUE)

  observe({
    req(map_ready(), identical(input$nav, "explore"), identical(input$x_tabs, "map"))
    m <- map_data()
    proxy <- leafletProxy("map") %>% clearTiles() %>% clearMarkers() %>% clearControls() %>%
      addProviderTiles(providers$Esri.WorldGrayCanvas, options = providerTileOptions(maxZoom = 16))
    if (!nrow(m)) return(invisible())
    limits <- as.numeric(quantile(m$value, c(0.05, 0.95)))
    if (diff(limits) <= 0) limits <- limits + c(-1, 1)
    pal <- colorNumeric(HEAT, domain = limits)
    clipped <- pmin(pmax(m$value, limits[1]), limits[2])
    single <- identical(input$x_layer, "listing")
    label <- paste0(dist_name(m$district, lang()), " | ", fmt(m$value), " ", sqm(),
                    if (single) paste0(" | ", fmt(m$price), " ", sar()) else paste0(" | ", m$n, t(" عرض", " listings")))
    proxy <- proxy %>%
      addCircleMarkers(lng = m$lon, lat = m$lat, radius = if (single) 5 else pmin(7 + sqrt(m$n) * 1.6, 24),
                       stroke = TRUE, weight = 1, color = "#FFFFFF", fillColor = pal(clipped), fillOpacity = 0.85,
                       label = label, layerId = paste(seq_len(nrow(m)), m$district, sep = "::")) %>%
      addLegend("bottomright", pal = pal, values = clipped, title = sqm(), opacity = 0.9)
    if (nrow(m) == 1) proxy %>% setView(m$lon, m$lat, 13) else proxy %>% fitBounds(min(m$lon), min(m$lat), max(m$lon), max(m$lat))
  })

  observeEvent(input$map_marker_click, {
    dst <- sub("^[0-9]+::", "", input$map_marker_click$id)
    if (dst != NO_DIST) show_profile(input$x_lt, input$x_city, dst)
  })

  output$x_hist <- renderPlotly({
    d <- explore(); validate(need(nrow(d) >= 3, t("يلزم 3 عروض على الأقل.", "At least 3 listings are needed.")))
    plot_ly(x = d$price, type = "histogram", nbinsx = 30, marker = list(color = if (dark()) "#6FCF9F" else GREEN),
            hovertemplate = paste0("%{x}<br>%{y} ", t("عرض", "listings"), "<extra></extra>")) %>%
      style_plot(dark()) %>% layout(xaxis = list(title = paste0(t("السعر", "Price"), " (", sar(), ")"), tickformat = ","),
                                    yaxis = list(title = t("عدد العروض", "Listings")), bargap = 0.06)
  })

  table_rows <- reactive(explore() %>% arrange(price))
  output$x_table <- renderDT({
    d <- table_rows(); validate(need(nrow(d) > 0, t("لا توجد عروض.", "No listings.")))
    out <- data.frame(dist_name(d$district, lang()), tr_map(d$property_type, PROP_EN, lang()), round(d$price), round(d$area), round(d$price_per_sqm), d$bedrooms)
    names(out) <- c(t("الحي", "District"), t("النوع", "Type"), t("السعر", "Price"), t("المساحة", "Area"), t("سعر المتر", "Price/m²"), t("الغرف", "Beds"))
    ar <- list(search = "بحث:", lengthMenu = "عرض _MENU_", info = "_START_ إلى _END_ من _TOTAL_", paginate = list(previous = "السابق", `next` = "التالي"))
    datatable(out, rownames = FALSE, selection = "single", options = c(list(pageLength = 10, scrollX = TRUE), if (lang() == "ar") list(language = ar))) %>%
      formatCurrency(c(3, 5), currency = "", digits = 0)
  })
  observeEvent(input$x_table_rows_selected, {
    r <- table_rows()[input$x_table_rows_selected, ]
    if (r$district != NO_DIST) show_profile(r$listing_type, r$city, r$district)
  })

  # --------------------------------------------------------------- بطاقة الحي
  profile_dist <- reactiveVal(NULL)
  show_profile <- function(lt, cty, dst) {
    s <- dist_stats %>% filter(listing_type == lt, city == cty, district == dst)
    if (!nrow(s)) return(invisible())
    profile_dist(c(lt, cty, dst))
    cm <- city_stats %>% filter(listing_type == lt, city == cty)
    ranked <- dist_stats %>% filter(listing_type == lt, city == cty, n >= 5) %>% arrange(med_sqm)
    pos <- match(dst, ranked$district)
    diff <- round((s$med_sqm / cm$med_sqm - 1) * 100)
    other <- dist_stats %>% filter(listing_type == setdiff(c(SALE, RENT), lt), city == cty, district == dst)
    d <- df %>% filter(listing_type == lt, city == cty, district == dst)
    mix <- d %>% count(property_type, sort = TRUE)
    similar_type <- function(type) {
      sale <- df$price_per_sqm[df$listing_type == SALE & df$city == cty & df$district == dst & df$property_type == type]
      rent <- df$price_per_sqm[df$listing_type == RENT & df$city == cty & df$district == dst & df$property_type == type]
      if (length(sale) >= 5 && length(rent) >= 5) round(100 * median(rent) / median(sale), 1) else NA
    }
    yld <- similar_type("فيلا")
    showModal(modalDialog(
      title = paste0(dist_name(dst, lang()), "، ", tr_map(cty, CITY_EN, lang())),
      size = "l", easyClose = TRUE,
      div(class = "note", paste0(
        if (diff == 0) t("سعر المتر مساوٍ لوسيط المدينة.", "Price per m² matches the city median.") else
          paste0(t("سعر المتر ", "Price per m² is "), if (diff > 0) t("أعلى", "") else t("أقل", ""), t(" من وسيط المدينة بنسبة ", ""), abs(diff), "%", if (lang() == "en") paste0(if (diff > 0) " above" else " below", " the city median.") else "."),
        if (!is.na(pos)) paste0(" ", t("ترتيبه ", "Ranked "), pos, t(" من ", " of "), nrow(ranked), t(" من الأرخص للأغلى.", " from cheapest to priciest.")) else paste0(" ", t("عروضه أقل من 5 فلا يدخل في الترتيب.", "Fewer than 5 listings, so it is not ranked.")))),
      div(class = "grid",
        stat_box(t("وسيط سعر المتر", "Median per m²"), fmt(s$med_sqm), sqm()),
        stat_box(if (lt == SALE) t("وسيط سعر البيع", "Median sale price") else t("وسيط الإيجار السنوي", "Median annual rent"), fmt(s$med_price), sar()),
        stat_box(t("وسيط المساحة", "Median area"), fmt(s$med_area), t("م²", "m²")),
        stat_box(t("عدد العروض", "Listings"), fmt(s$n), if (s$n < 5) t("عينة صغيرة، اقرأها بحذر", "Small sample, read with care")),
        if (nrow(other)) stat_box(if (lt == SALE) t("وسيط الإيجار السنوي", "Median annual rent") else t("وسيط سعر البيع", "Median sale price"), fmt(other$med_price), paste(sar(), "·", other$n, t("عرض", "listings"))),
        if (!is.na(yld)) stat_box(t("عائد إيجاري تقريبي للفلل", "Indicative villa yield"), paste0(yld, "%"), t("قبل المصاريف", "Before costs"))),
      h6(t("أنواع العقار المعروضة", "Property mix")),
      lapply(seq_len(nrow(mix)), function(i) {
        share <- round(100 * mix$n[i] / sum(mix$n))
        div(div(class = "small-muted", paste0(tr_map(mix$property_type[i], PROP_EN, lang()), " · ", mix$n[i], " (", share, "%)")),
            div(class = "meter", div(style = sprintf("width:%d%%", share))))
      }),
      footer = tagList(actionButton("to_compare", t("أضف للمقارنة", "Add to compare"), class = "btn-primary"), modalButton(t("إغلاق", "Close")))
    ))
  }
  observeEvent(input$open_district, show_profile(input$open_district[[1]], input$open_district[[2]], input$open_district[[3]]))

  compare_list <- reactiveVal(NULL)
  observeEvent(input$to_compare, {
    p <- req(profile_dist()); removeModal()
    same <- identical(input$c_lt, p[1]) && identical(input$c_city, p[2])
    prev <- if (!is.null(compare_list()) && identical(compare_list()$key, p[1:2])) compare_list()$d else if (same) input$c_dists else NULL
    chosen <- tail(unique(c(prev, p[3])), 3)
    compare_list(list(key = p[1:2], d = chosen))
    if (same) {
      updateSelectizeInput(session, "c_dists", selected = chosen)
    } else {
      pending_compare(chosen)
      updateRadioButtons(session, "c_lt", selected = p[1])
      cs <- cities_of(p[1])
      updateSelectInput(session, "c_city", choices = setNames(cs, tr_map(cs, CITY_EN, lang())), selected = p[2])
    }
    showNotification(t("أضيف الحي للمقارنة", "District added to comparison"), type = "message", duration = 3)
    nav_select("nav", "compare")
  })
  observeEvent(input$c_dists, {
    if (!is.null(pending_compare()) && setequal(input$c_dists, pending_compare())) pending_compare(NULL)
    compare_list(list(key = c(input$c_lt, input$c_city), d = input$c_dists))
  })

  # ----------------------------------------------------------------- التقدير
  estimate <- reactive({
    lt <- req(input$e_lt); cty <- req(input$e_city); dst <- req(input$e_dist); prop <- req(input$e_prop)
    req(dst %in% districts_of(lt, cty), prop %in% df$property_type[df$listing_type == lt & df$city == cty])
    area <- num(input$e_area); bed <- in_range(input$e_bed, 0, 20); bath <- in_range(input$e_bath, 0, 20)
    validate(need(!is.na(area) && area >= 20 && area <= 5000, t("أدخل مساحة بين 20 و5000 م².", "Enter an area between 20 and 5000 m².")))
    extra <- list()
    if (lt == RENT) {
      opened <- length(input$e_has) > 0
      extra <- list(age = in_range(input$e_age, 0, 60), living = in_range(input$e_living, 0, 10))
      if (opened) for (v in setdiff(models$rent$extra, c("age", "living"))) extra[[v]] <- as.numeric(v %in% input$e_has)
    }
    res <- predict_band(lt, cty, dst, prop, area, bed, bath, extra)
    c(res, list(lt = lt, city = cty, district = dst, prop = prop, area = area))
  }) %>% debounce(350)

  output$e_result <- renderUI({
    r <- estimate()
    m <- if (r$lt == SALE) models$sale else models$rent
    conf <- if (r$n_district >= 15) t("ثقة جيدة: الحي له عروض كافية", "Good confidence: enough district listings") else if (r$n_district >= 5) t("ثقة متوسطة: عروض الحي قليلة", "Medium confidence: few district listings") else t("ثقة منخفضة: عروض الحي قليلة جداً", "Low confidence: very few district listings")
    outside <- r$area < m$area_range[1] || r$area > m$area_range[2]
    div(class = "result",
      div(paste0(if (r$lt == SALE) t("نطاق سعر البيع المتوقع", "Expected sale price range") else t("نطاق الإيجار السنوي المتوقع", "Expected annual rent range"), " · ", tr_map(r$prop, PROP_EN, lang()), " · ", dist_name(r$district, lang()))),
      div(class = "range", dir = "ltr", style = if (lang() == "ar") "text-align:right", paste(fmt(r$low), "–", fmt(r$high))),
      div(paste0(t("التقدير المركزي ", "Central estimate "), fmt(r$mid), " ", sar(), " (", fmt(r$mid / r$area), " ", sqm(), ")")),
      div(style = "margin-top:10px", span(class = "badge-conf", conf)),
      if (outside) div(style = "margin-top:8px", t("تنبيه: المساحة خارج المعتاد في البيانات، فالتقدير أقل موثوقية.", "Note: this area is unusual in the data, so the estimate is less reliable.")))
  })

  output$e_deal <- renderUI({
    r <- estimate(); ask <- num(input$e_ask)
    pay <- function(price) {
      down <- num(input$s_down); rate <- num(input$s_rate); years <- num(input$s_years)
      if (r$lt != SALE || any(is.na(c(down, rate, years))) || years < 1 || rate < 0) return(NULL)
      div(class = "small-muted", paste0(t("القسط الشهري التقريبي: ", "Approximate monthly installment: "), fmt(installment(max(price - down, 0), rate, years)), " ", sar(),
                                         t(" (حسب إعدادات التمويل في «ميزانيتي»)", " (using the financing settings in \"My budget\")")))
    }
    card(card_header(t("مؤشر الصفقة", "Deal meter")), card_body(
      if (!is.na(ask) && ask > r$high * 20) div(class = "small-muted", t("الرقم أكبر بكثير من المعقول، تأكد من عدد الأصفار.", "That figure is far too large. Check the number of zeros.")) else
      if (is.na(ask) || ask <= 0) div(class = "small-muted", t("أدخل السعر المعروض عليك لترى موقعه من النطاق العادل.", "Enter the asking price to see where it falls.")) else tagList(deal_gauge(ask, r, lang()), pay(ask))))
  })

  output$e_similar <- renderUI({
    r <- estimate()
    s <- df %>% filter(listing_type == r$lt, city == r$city, district == r$district, property_type == r$prop) %>%
      arrange(abs(area - r$area)) %>% head(4)
    card(card_header(t("عروض مشابهة في نفس الحي", "Similar listings in this district")), card_body(
      if (!nrow(s)) div(class = "small-muted", t("لا توجد عروض من نفس النوع في هذا الحي.", "No listings of this type in this district.")) else
        div(class = "table-scroll", tags$table(class = "cmp",
          tags$tr(tags$th(t("المساحة", "Area")), tags$th(t("السعر", "Price")), tags$th(t("الغرف", "Beds"))),
          lapply(seq_len(nrow(s)), function(i) tags$tr(tags$td(paste(fmt(s$area[i]), t("م²", "m²"))), tags$td(paste(fmt(s$price[i]), sar())), tags$td(if (is.na(s$bedrooms[i])) "–" else s$bedrooms[i])))))))
  })

  output$e_drivers <- renderUI({
    imp <- (if (req(input$e_lt) == SALE) models$sale else models$rent)$importance
    names_ar <- c(location = "الموقع", area = "المساحة", type = "نوع العقار", rooms = "الغرف", features = "المواصفات")
    names_en <- c(location = "Location", area = "Area", type = "Property type", rooms = "Rooms", features = "Features")
    card(card_header(t("وش يأثر على السعر في النموذج؟", "What drives the model?")), card_body(lapply(seq_len(nrow(imp)), function(i) {
      div(div(class = "small-muted", paste0((if (lang() == "en") names_en else names_ar)[[imp$group[i]]], " ", imp$share[i], "%")),
          div(class = "meter", div(style = sprintf("width:%d%%", imp$share[i]))))
    })))
  })

  # ------------------------------------------------------------------ مقارنة
  compared <- reactive({
    lt <- req(input$c_lt); cty <- req(input$c_city)
    d <- dist_stats %>% filter(listing_type == lt, city == cty, district %in% input$c_dists)
    d[match(intersect(input$c_dists, d$district), d$district), ]
  })

  output$c_table <- renderUI({
    d <- compared()
    if (nrow(d) < 2) return(empty_box(t("اختر حيين على الأقل للمقارنة.", "Pick at least two districts to compare.")))
    other_lt <- setdiff(c(SALE, RENT), input$c_lt)
    other <- dist_stats %>% filter(listing_type == other_lt, city == input$c_city)
    other_price <- other$med_price[match(d$district, other$district)]
    row <- function(label, v, shown, best) {
      b <- if (is.null(best) || all(is.na(v))) rep(FALSE, length(v)) else v %in% best(v, na.rm = TRUE)
      tags$tr(tags$th(label), lapply(seq_along(v), function(i) tags$td(class = if (b[i]) "best", if (is.na(v[i])) "–" else shown[i])))
    }
    card(card_body(div(class = "table-scroll", tags$table(class = "cmp",
      tags$tr(tags$th(""), lapply(d$district, function(x) tags$th(tags$button(type = "button", class = "btn btn-link p-0 fw-bold", onclick = open_js(input$c_lt, input$c_city, x), dist_name(x, lang()))))),
      row(paste0(t("سعر المتر", "Price per m²"), " (", sar(), ")"), d$med_sqm, fmt(d$med_sqm), min),
      row(t("وسيط السعر", "Median price"), d$med_price, fmt(d$med_price), min),
      row(t("وسيط المساحة (م²)", "Median area (m²)"), d$med_area, fmt(d$med_area), max),
      row(if (other_lt == RENT) t("وسيط الإيجار السنوي", "Median annual rent") else t("وسيط سعر البيع", "Median sale price"), other_price, fmt(other_price), NULL),
      row(t("عدد العروض", "Listings"), d$n, fmt(d$n), max))),
      div(class = "small-muted", t("المميّز بالأخضر: الأرخص، أو الأكبر مساحة، أو الأكثر خيارات.", "Highlighted: cheapest, largest, or most choices."))))
  })

  output$c_plot <- renderPlotly({
    d <- compared(); req(nrow(d) >= 2)
    all <- df %>% filter(listing_type == input$c_lt, city == input$c_city, district %in% d$district)
    colors <- if (dark()) c("#6FCF9F", "#E9C46A", "#E08A74") else c(GREEN, "#C9962F", CLAY)
    p <- plot_ly()
    for (i in seq_len(nrow(d))) p <- add_trace(p, y = all$price_per_sqm[all$district == d$district[i]], type = "box", name = dist_name(d$district[i], lang()), marker = list(color = colors[i]), line = list(color = colors[i]))
    p %>% style_plot(dark()) %>% layout(showlegend = FALSE, yaxis = list(title = sqm(), tickformat = ","))
  })

  # -------------------------------------------------------------------- السوق
  output$i_city <- renderPlotly({
    s <- city_stats %>% filter(listing_type == SALE, n >= 10) %>% arrange(desc(med_sqm)) %>% head(10) %>% arrange(med_sqm)
    lbl <- tr_map(s$city, CITY_EN, lang())
    plot_ly(x = s$med_sqm, y = factor(lbl, levels = lbl), type = "bar", orientation = "h", marker = list(color = if (dark()) "#6FCF9F" else GREEN),
            hovertemplate = paste0("%{y}: %{x:,.0f} ", sqm(), "<extra></extra>")) %>% style_plot(dark()) %>% layout(margin = list(l = 110))
  })

  output$i_yield <- renderPlotly({
    v <- df %>% filter(property_type == "فيلا") %>% group_by(city) %>%
      summarise(ns = sum(listing_type == SALE), nr = sum(listing_type == RENT),
                s = median(price_per_sqm[listing_type == SALE]), r = median(price_per_sqm[listing_type == RENT]), .groups = "drop") %>%
      filter(ns >= 20, nr >= 20) %>% mutate(y = 100 * r / s) %>% arrange(desc(y))
    validate(need(nrow(v) > 0, t("العينات غير كافية.", "Not enough data.")))
    lbl <- tr_map(v$city, CITY_EN, lang())
    plot_ly(x = factor(lbl, levels = lbl), y = v$y, type = "bar", marker = list(color = CLAY), hovertemplate = "%{x}: %{y:.2f}%<extra></extra>") %>%
      style_plot(dark()) %>% layout(yaxis = list(ticksuffix = "%"), margin = list(l = 45))
  })

  output$method <- renderUI({
    s <- models$sale$metrics; r <- models$rent$metrics
    row <- function(label, a, b) tags$tr(tags$th(label), tags$td(a), tags$td(b))
    tagList(
      card(card_header(t("دقة النموذج", "Model accuracy")), card_body(div(class = "table-scroll", tags$table(class = "cmp",
        row("", t("البيع", "Sale"), t("الإيجار", "Rent")),
        row(t("عدد السجلات", "Records"), fmt(s$n), fmt(r$n)),
        row("R² (log)", s$r2, r$r2),
        row(t("الخطأ النسبي الوسيط", "Median relative error"), paste0(s$mdape, "%"), paste0(r$mdape, "%")),
        row(t("الخطأ بدون نموذج (متوسط الحي فقط)", "Error without the model (district average only)"), paste0(s$baseline$mdape, "%"), paste0(r$baseline$mdape, "%")),
        row(t("تقديرات خطؤها 20% أو أقل", "Estimates within 20%"), paste0(s$within20, "%"), paste0(r$within20, "%")),
        row(t("أسعار وقعت داخل النطاق المعروض (المستهدف 50%)", "Prices inside the shown range (target 50%)"), paste0(s$coverage, "%"), paste0(r$coverage, "%")))),
        div(class = "small-muted", t("كل الأرقام مقاسة بالتحقق المتقاطع (5 طيات) على سجلات لم يتدرب عليها النموذج.", "All figures come from 5-fold cross-validation on records the model did not train on.")))),
      card(card_header(t("كيف تعاملنا مع البيانات", "How the data was handled")), card_body(tags$ul(
        tags$li(t(paste0("دمجنا ثلاثة ملفات بإجمالي ", fmt(meta$n_raw_total), " سجل."), paste0("Three files merged, ", fmt(meta$n_raw_total), " records."))),
        tags$li(t(paste0("حذفنا ", fmt(meta$n_duplicates_removed), " سجلاً مكرراً، و", fmt(meta$n_outliers_removed), " سجلاً بقيم ناقصة أو غير منطقية."), paste0(fmt(meta$n_duplicates_removed), " duplicates and ", fmt(meta$n_outliers_removed), " incomplete or implausible records removed."))),
        tags$li(t("وحّدنا أسماء الأحياء بالعربي والإنجليزي.", "District names unified across Arabic and English.")),
        tags$li(t("النموذج غابة عشوائية كمية تتوقع سعر المتر، ومن مدخلاتها مستوى أسعار الحي وموقعه.", "A quantile random forest predicts price per m², using the district's price level and position."))),
        tags$h6(t("حدود التحليل", "Limits")),
        tags$ul(
          tags$li(t("الأسعار معلنة وليست صفقات منفذة.", "These are asking prices, not completed deals.")),
          tags$li(t("لا تتوفر بيانات عن التشطيب والواجهة لكل العقارات، وعمر العقار متوفر للإيجار فقط.", "Finishing is not recorded, and property age exists for rentals only.")),
          tags$li(t("تقديرات الإيجار أقل دقة من البيع.", "Rent estimates are less accurate than sale estimates."))))))
  })
}

shinyApp(ui, server)
