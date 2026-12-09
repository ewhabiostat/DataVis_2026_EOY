# ------------------------------------------------------------
#  Thank You, Class of Fall 2026!
#  39209-01 Statistical Graphics with Big Data (Ewha)
#  Last class: 2026-12-10
#  Packages: shiny, ggplot2 only
# ------------------------------------------------------------
library(shiny)
library(ggplot2)

EWHA <- "#00462A"   # Ewha green
PINK <- "#E86A92"

# ---------- 1. What we learned (one step = one topic) ----------
journey <- data.frame(
  short = c("Intro to DV", "Intro to R", "dplyr & data.table", "Types of Viz",
            "AI + Viz", "Flourish", "Regression & Confounding",
            "Project 1",
            "PCA", "Ridge & Lasso", "ggplot2",
            "Midterm",
            "R Shiny", "Deploy",
            "Project 2",
            "Streamlit",
            "Project 3",
            "Thank you!"),
  kind  = c(rep("topic", 7), "milestone", rep("topic", 3), "milestone",
            rep("topic", 2), "milestone", "topic", "milestone", "end"),
  title = c("Intro to Data Visualization",
            "Intro to R",
            "Pipe, dplyr & data.table",
            "Types of Visualization",
            "AI-Powered Data Visualization",
            "Flourish: interactive charts",
            "Regression, Confounding & Simpson's paradox",
            "Project 1: Proposal",
            "Principal Component Analysis",
            "Regularization: Ridge & Lasso",
            "ggplot2",
            "The Midterm",
            "R Shiny: interactive apps",
            "Deploying your app",
            "Project 2: Shoe Search",
            "Python Streamlit",
            "Project 3: Two apps, real analysis",
            "The last class"),
  desc  = c("EDA first. Gapminder, vaccine heatmaps, and why regional averages can fool you (ecological fallacy).",
            "Vectors, data frames, functions - the first lines of code of the semester.",
            "Tidy data, |>, filter / mutate / summarize, and data.table for really big files.",
            "Nominal, ordinal, discrete, continuous, temporal - pick the chart that fits the data and the question.",
            "AI writes code fast. You check it, you measure it, you take responsibility for it.",
            "No-code interactive and animated charts: scatter over time, bar chart races, stories.",
            "lm() and glm(), Berkeley admissions, Simpson's paradox: Y ~ X can lie, Y ~ X + Z tells the story.",
            "Your own raw data, three data types, a real question - and your first team presentation.",
            "Iris, the turtle image, eigen-images. Loadings, scores, SVD - seeing big data in 2D.",
            "When p > n: ridge shrinks, lasso selects. Lambda, paths, and sparsity.",
            "The grammar of graphics: aes, geoms, facets, scales, color-blind friendly palettes.",
            "Confounders, PCA and ridge on paper - no calculator. You survived it!",
            "ui + server, reactive(), eventReactive() - charts that answer when you ask.",
            "shinyapps.io, startup errors, logs - and the joy of a public link.",
            "PCA on 2,000 shoe photos, a live Shiny app, and presentations in every room.",
            "The same app in Python, with AI as your pair programmer.",
            "An R Shiny app and a Streamlit app, a full analysis, and data you had never touched.",
            "15 weeks, 10 teams, 49 of you. Thank you for every chart, every question, every app."),
  stringsAsFactors = FALSE
)
NJ <- nrow(journey)
journey$step  <- seq_len(NJ)
journey$skill <- 100 * (journey$step / NJ)^0.8

teams <- c("InSighters", "Prism", "Tiny Data", "Chipmunk", "BigPicture",
           "CartToChart", "Five Guys", "Decaf", "빅데시", "TAFS")
members <- list(
  "InSighters"  = c("Kang Mingyeong", "Koo Gahyun", "Kim Jiyu", "Seo Eunseo", "Cho Gahee"),
  "Prism"       = c("Lee Juwon", "Yoo Seungyeon", "Hyung Jiwon", "Cho Moon A", "Kamelia Daddi"),
  "Tiny Data"   = c("Seo Gayeon", "Yang Yunseo", "Khairullina Afina", "Alex Arnaud Barriol"),
  "Chipmunk"    = c("Song Hyeonjung", "Park Seonwoo", "Shin Yujin", "Florian Moritz Urthaler", "Han Wooyoung"),
  "BigPicture"  = c("Jang Aerim", "Kim Yehyun", "Kim Namhee", "Lee Chaehyeon", "Kim Seeyeon"),
  "CartToChart" = c("Ahn Seoyeon", "Nam Jiwon", "Kim Jiwoo", "Jung Seeun", "Kim Dabin"),
  "Five Guys"   = c("Kim Seoyun", "Kim Tae Eun", "Lee Eunseo", "Yang Yoonyeong", "Keng Kit Wayne Wee"),
  "Decaf"       = c("Kim Hyemin", "Park Chae Min", "Lee Doyeon", "Lee Daeun", "Byun Jieun"),
  "빅데시" = c("Lee Nakyeong", "Kim Eunseong", "Park Jeayeun", "Yu Yikyeong", "Lee Boyoon"),
  "TAFS"        = c("Yoo Naan", "Park Chaebin", "Chung Yeeun", "Cho Yunseo", "Im Seo Won"))
N_STUDENTS <- sum(lengths(members))
# image file keys in www/p1 (first slide of P1 proposal) and www/p3 (P3 app screenshot)
team_files <- c("InSighters", "Prism", "TinyData", "Chipmunk", "BigPicture",
                "CartToChart", "FiveGuys", "Decaf", "BigDaSi", "TAFS")

gallery <- function(folder, suffix) {
  div(class = "gallery",
    lapply(seq_along(teams), function(t) {
      src <- paste0(folder, "/", team_files[t], suffix)
      div(class = "shot", onclick = sprintf("openShot('%s', '%s')", src, teams[t]),
          tags$img(src = src, alt = teams[t], loading = "lazy"),
          div(class = "shot-name", teams[t]))
    }))
}
team_cols <- c("#00462A", "#2A9D8F", "#E9C46A", "#F4A261", "#E76F51",
               "#8DB3E2", "#B59AD9", "#7FB77E", "#E86A92", "#6C8EAD")

# ---------- 2. The class as a heart (in "PC space") ----------
tt <- seq(0, 2 * pi, length.out = 400)
hx <- 16 * sin(tt)^3
hy <- 13 * cos(tt) - 5 * cos(2 * tt) - 2 * cos(3 * tt) - cos(4 * tt)
in_poly <- function(px, py, vx, vy) {
  inside <- FALSE; j <- length(vx)
  for (i in seq_along(vx)) {
    if (((vy[i] > py) != (vy[j] > py)) &&
        (px < (vx[j] - vx[i]) * (py - vy[i]) / (vy[j] - vy[i]) + vx[i])) inside <- !inside
    j <- i
  }
  inside
}
set.seed(20261210)
grid <- expand.grid(x = seq(-17, 17, by = 1.15), y = seq(-17, 13, by = 1.15))
grid <- grid[mapply(in_poly, grid$x, grid$y, MoreArgs = list(vx = hx, vy = hy)), ]
grid$x <- grid$x + runif(nrow(grid), -0.3, 0.3)
grid$y <- grid$y + runif(nrow(grid), -0.3, 0.3)
grid$team <- factor(sample(teams, nrow(grid), replace = TRUE), levels = teams)

# ---------- 3. Classroom illustration (pure SVG) ----------
f <- function(...) sprintf(...)

blossom_def <- '
<symbol id="blossom" viewBox="-10 -10 20 20">
  <g fill="#FFFFFF" stroke="#F3C6D3" stroke-width="0.6">
    <ellipse cx="0" cy="-5" rx="3.6" ry="4.6"/>
    <ellipse cx="0" cy="-5" rx="3.6" ry="4.6" transform="rotate(72)"/>
    <ellipse cx="0" cy="-5" rx="3.6" ry="4.6" transform="rotate(144)"/>
    <ellipse cx="0" cy="-5" rx="3.6" ry="4.6" transform="rotate(216)"/>
    <ellipse cx="0" cy="-5" rx="3.6" ry="4.6" transform="rotate(288)"/>
  </g>
  <circle r="2" fill="#F7B7C8"/>
</symbol>'

student <- function(x, y, s, skin, hair, shirt, style, wave = FALSE,
                    glasses = FALSE, beat = 0) {
  back <- switch(style,
    long = f('<path d="M-23,-4 Q-25,-29 0,-29 Q25,-29 23,-4 L27,44 Q0,50 -27,44 Z" fill="%s"/>', hair),
    bob  = f('<path d="M-24,-4 Q-25,-29 0,-29 Q25,-29 24,-4 L26,17 Q0,22 -26,17 Z" fill="%s"/>', hair),
    pony = f('<ellipse cx="25" cy="-4" rx="7" ry="17" transform="rotate(18 25 -4)" fill="%s"/>
              <path d="M-22,-4 Q-23,-27 0,-27 Q23,-27 22,-4 Z" fill="%s"/>', hair, hair),
    bun  = f('<circle cx="0" cy="-30" r="10" fill="%s"/>
              <path d="M-22,-4 Q-23,-27 0,-27 Q23,-27 22,-4 Z" fill="%s"/>', hair, hair))
  arm <- if (wave) f('
    <g><animateTransform attributeName="transform" type="rotate"
        values="-10 20 36;14 20 36;-10 20 36" dur="0.9s" begin="%.1fs" repeatCount="indefinite"/>
      <path d="M20,36 L38,-8" stroke="%s" stroke-width="10" stroke-linecap="round"/>
      <circle cx="39" cy="-13" r="6.5" fill="%s"/></g>', beat, shirt, skin) else ""
  gl <- if (glasses) '<g fill="none" stroke="#333" stroke-width="1.6">
      <circle cx="-8" cy="1" r="6"/><circle cx="8" cy="1" r="6"/><path d="M-2,1 L2,1"/></g>' else ""
  f('<g transform="translate(%.1f %.1f) scale(%.2f)"><g>
     <animateTransform attributeName="transform" type="translate" values="0 0;0 -2.5;0 0"
        dur="2.2s" begin="%.1fs" repeatCount="indefinite"/>
     %s
     <rect x="-5" y="16" width="10" height="12" fill="%s"/>
     <path d="M-29,66 Q-29,29 0,26 Q29,29 29,66 Z" fill="%s"/>
     %s
     <circle cx="0" cy="0" r="20.5" fill="%s"/>
     <path d="M-21,-3 Q-21,-25 0,-25 Q21,-25 21,-3 Q13,-15 3,-13 Q-8,-17 -21,-3 Z" fill="%s"/>
     <g fill="none" stroke="#3B2B25" stroke-width="2" stroke-linecap="round">
       <path d="M-11,2 q3.5,-4.5 7,0"/><path d="M4,2 q3.5,-4.5 7,0"/>
       <path d="M-6,9 q6,6 12,0"/></g>
     <circle cx="-13" cy="9" r="3.4" fill="#F49A9A" opacity="0.55"/>
     <circle cx="13" cy="9" r="3.4" fill="#F49A9A" opacity="0.55"/>
     %s
   </g></g>', x, y, s, beat / 2, back, skin, shirt, arm, skin, hair, gl)
}

laptop <- function(x, y, sticker) {
  f('<g transform="translate(%.1f %.1f)">
       <path d="M-24,0 L-20,-30 L20,-30 L24,0 Z" fill="#C9D1D8" stroke="#9AA5AE"/>
       %s</g>', x, y,
    switch(sticker,
      R  = '<circle cx="0" cy="-15" r="8" fill="#2369BD"/><text x="0" y="-11" font-size="11" fill="#fff" text-anchor="middle" font-weight="bold">R</text>',
      py = '<circle cx="0" cy="-15" r="8" fill="#F2C14E"/><text x="0" y="-11" font-size="9" fill="#2B5B84" text-anchor="middle" font-weight="bold">py</text>',
      pc = '<g stroke="#00462A" stroke-width="2"><path d="M-8,-9 L8,-21"/><path d="M-3,-22 L3,-8"/></g>',
      heart = '<path d="M0,-8 C-10,-15 -7,-24 0,-19 C7,-24 10,-15 0,-8 Z" fill="#E86A92"/>'))
}

bubble <- function(x, y, txt, w) {
  f('<g transform="translate(%.1f %.1f)">
       <rect x="%.1f" y="-17" width="%.1f" height="26" rx="13" fill="#FFFFFF" stroke="#00462A" stroke-width="1.5"/>
       <path d="M-4,9 L0,18 L5,9 Z" fill="#FFFFFF" stroke="#00462A" stroke-width="1.5"/>
       <path d="M-3,8 L5,8" stroke="#FFFFFF" stroke-width="2.5"/>
       <text x="0" y="1" font-size="13" text-anchor="middle" fill="#00462A" font-weight="bold">%s</text></g>',
    x, y, -w / 2, w, txt)
}

bubble_cycle <- function(x, y, words, offset, w = 104) {
  n <- length(words)
  kt <- paste(sprintf("%.3f", (seq_len(n) - 1) / n), collapse = ";")
  paste(sapply(seq_len(n), function(k) {
    v <- paste(ifelse(seq_len(n) == k, 1, 0), collapse = ";")
    f('<g opacity="%d"><animate attributeName="opacity" values="%s" keyTimes="%s"
         calcMode="discrete" dur="%.1fs" begin="-%.1fs" repeatCount="indefinite"/>%s</g>',
      as.integer(k == 1), v, kt, 2.6 * n, offset, bubble(x, y, words[k], w))
  }), collapse = "\n")
}

classroom_svg <- function() {
  skins  <- c("#F6D7B8", "#EFC9A4", "#F3D2B3", "#E8BE96", "#F8DCC2", "#E2B48C")
  hairs  <- c("#2B1D16", "#3A2A20", "#4A3426", "#1E1A18", "#6B4A35", "#8A5A3C")
  # back row (6), front row (5)
  back  <- data.frame(x = c(175, 295, 415, 545, 665, 785), y = 318, s = 0.82,
                      skin = skins[c(1, 3, 2, 5, 4, 6)], hair = hairs[c(1, 5, 2, 4, 6, 3)],
                      shirt = c("#8DB3E2", "#FFFFFF", "#F2C14E", "#B59AD9", EWHA, "#F4A261"),
                      style = c("long", "bun", "bob", "pony", "long", "bob"),
                      wave = c(FALSE, TRUE, FALSE, FALSE, TRUE, FALSE),
                      glasses = c(FALSE, FALSE, TRUE, FALSE, FALSE, TRUE),
                      stringsAsFactors = FALSE)
  front <- data.frame(x = c(230, 355, 480, 605, 730), y = 405, s = 1.0,
                      skin = skins[c(2, 6, 1, 3, 5)], hair = hairs[c(3, 1, 6, 2, 4)],
                      shirt = c(EWHA, "#E58F8F", "#7FB77E", "#FFFFFF", "#8DB3E2"),
                      style = c("pony", "long", "bob", "long", "bun"),
                      wave = c(TRUE, FALSE, TRUE, FALSE, TRUE),
                      glasses = c(FALSE, TRUE, FALSE, FALSE, FALSE),
                      stringsAsFactors = FALSE)
  draw <- function(d) paste(mapply(student, d$x, d$y, d$s, d$skin, d$hair, d$shirt,
                                   d$style, d$wave, d$glasses,
                                   beat = seq(0, by = 0.35, length.out = nrow(d))),
                            collapse = "\n")

  petals <- paste(sapply(1:16, function(i) {
    x0 <- 20 + (i * 61) %% 940; dur <- 7 + (i %% 5); sz <- 12 + (i %% 3) * 4
    f('<use href="#blossom" width="%d" height="%d" x="%d" y="-30" opacity="0.95">
         <animateTransform attributeName="transform" type="translate"
           values="0 0; %d 300; %d 620" dur="%ds" begin="-%ds" repeatCount="indefinite"/></use>',
      sz, sz, x0, (i %% 2) * 40 - 20, (i %% 3) * 30 - 30, dur, i)
  }), collapse = "\n")

  bars <- paste(sapply(1:5, function(i) {
    h <- c(18, 32, 48, 66, 88)[i]; col <- c("#FFFFFF", "#FFE58A", "#F7B7C8", "#B9F0C9", "#FFFFFF")[i]
    f('<rect x="%d" y="%d" width="22" height="%d" fill="none" stroke="%s" stroke-width="2.4"/>',
      222 + (i - 1) * 32, 205 - h, h, col)
  }), collapse = "")
  set.seed(7)
  pts <- paste(sapply(1:28, function(i) {
    a <- rnorm(1); b <- rnorm(1, sd = 0.35)
    f('<circle cx="%.1f" cy="%.1f" r="2.6" fill="#FFFFFF" opacity="0.85"/>',
      655 + 34 * a * 0.8 - 12 * b, 160 - 18 * a * 0.8 - 22 * b)
  }), collapse = "")

  paste0('
<svg viewBox="0 0 960 540" xmlns="http://www.w3.org/2000/svg" class="classroom"
     font-family="Segoe UI, Malgun Gothic, sans-serif">
<defs>', blossom_def, '</defs>
<rect width="960" height="540" fill="#F7F2E8"/>
<rect y="470" width="960" height="70" fill="#D8C09A"/>
<path d="M0,470 L960,470" stroke="#BFA57C" stroke-width="3"/>

<!-- window with pear blossoms (Ewha = pear blossom) -->
<rect x="22" y="58" width="140" height="190" rx="4" fill="#CFE9F6" stroke="#A47C52" stroke-width="7"/>
<path d="M92,58 L92,248 M22,153 L162,153" stroke="#A47C52" stroke-width="5"/>
<path d="M22,110 Q70,95 110,120 T162,100" stroke="#6B4A35" stroke-width="4" fill="none"/>
<use href="#blossom" x="40" y="88" width="22" height="22"/>
<use href="#blossom" x="78" y="100" width="18" height="18"/>
<use href="#blossom" x="112" y="104" width="22" height="22"/>
<use href="#blossom" x="138" y="86" width="16" height="16"/>

<!-- chalkboard -->
<rect x="186" y="34" width="588" height="196" rx="6" fill="#8B5A2B"/>
<rect x="198" y="44" width="564" height="176" rx="3" fill="#2E5E4E"/>
<g font-family="Segoe Print, Comic Sans MS, cursive" fill="#FFFFFF">
  <text x="480" y="92" font-size="31" text-anchor="middle">Thank you, Class of Fall 2026!</text>
  <text x="480" y="120" font-size="14" text-anchor="middle" opacity="0.85">39209-01 &#183; Statistical Graphics with Big Data</text>
  <text x="480" y="152" font-size="18" text-anchor="middle" fill="#FFE58A">Y ~ X + Z</text>
  <text x="480" y="180" font-size="12.5" text-anchor="middle" opacity="0.85">tidy &#8594; ggplot &#8594; PCA</text>
  <text x="480" y="202" font-size="12.5" text-anchor="middle" opacity="0.85">lasso &#8594; Shiny &#8594; Streamlit</text>
  <text x="275" y="216" font-size="11" text-anchor="middle" opacity="0.8">our skills</text>
  <text x="655" y="216" font-size="11" text-anchor="middle" opacity="0.8">PC1 = teamwork</text>
</g>', bars, pts, '
<g stroke="#FFE58A" stroke-width="2.4" fill="none" stroke-linecap="round">
  <path d="M655,160 L702,136"/><path d="M655,160 L644,135"/></g>
<rect x="430" y="222" width="100" height="6" fill="#B07A45"/>
<rect x="446" y="218" width="22" height="5" rx="2" fill="#FFFFFF"/>

<!-- clock -->
<circle cx="880" cy="70" r="24" fill="#FFFFFF" stroke="#00462A" stroke-width="4"/>
<path d="M880,70 L880,56 M880,70 L891,76" stroke="#333" stroke-width="2.5" stroke-linecap="round"/>

', draw(back), '
<rect x="125" y="352" width="720" height="14" rx="3" fill="#B98556"/>
<rect x="135" y="366" width="700" height="34" fill="#A06E45"/>
', laptop(235, 352, "R"), laptop(480, 352, "pc"), laptop(725, 352, "py"), '
', draw(front), '
<rect x="160" y="448" width="640" height="16" rx="3" fill="#C4915F"/>
<rect x="170" y="464" width="620" height="76" fill="#A9744F"/>
', laptop(292, 448, "R"), laptop(542, 448, "heart"), '

<!-- professor -->
<g transform="translate(888 0)">
  <rect x="-15" y="420" width="11" height="52" fill="#3A3A48"/>
  <rect x="4" y="420" width="11" height="52" fill="#3A3A48"/>
  <path d="M-30,430 Q-32,350 0,342 Q32,350 30,430 Z" fill="', EWHA, '"/>
  <path d="M-8,344 L0,372 L8,344 Z" fill="#FFFFFF"/>
  <g><animateTransform attributeName="transform" type="rotate"
      values="-6 -24 356;8 -24 356;-6 -24 356" dur="1.4s" repeatCount="indefinite"/>
    <path d="M-24,356 L-58,318" stroke="', EWHA, '" stroke-width="11" stroke-linecap="round"/>
    <circle cx="-61" cy="314" r="7" fill="#F3D2B3"/></g>
  <path d="M24,356 L30,412" stroke="', EWHA, '" stroke-width="11" stroke-linecap="round"/>
  <circle cx="0" cy="314" r="24" fill="#2B1D16"/>
  <circle cx="0" cy="284" r="11" fill="#2B1D16"/>
  <circle cx="0" cy="318" r="21" fill="#F3D2B3"/>
  <path d="M-21,314 Q-20,294 0,293 Q20,294 21,314 Q8,302 -4,305 Q-14,304 -21,314 Z" fill="#2B1D16"/>
  <g fill="none" stroke="#3B2B25" stroke-width="2" stroke-linecap="round">
    <path d="M-11,320 q3.5,-4.5 7,0"/><path d="M4,320 q3.5,-4.5 7,0"/><path d="M-6,328 q6,6 12,0"/></g>
  <circle cx="-13" cy="327" r="3.4" fill="#F49A9A" opacity="0.55"/>
  <circle cx="13" cy="327" r="3.4" fill="#F49A9A" opacity="0.55"/>
</g>
', bubble(855, 262, "Thank you, all!", 128),
     bubble_cycle(175, 262, c("ggplot2!", "dplyr!", "|> pipe!"), 0),
     bubble_cycle(295, 262, c("PCA!", "SVD!", "Y ~ X + Z"), 1.2),
     bubble_cycle(415, 262, c("고마워요!", "Thank you!", "감사합니다!"), 2.4),
     bubble_cycle(545, 262, c("Shiny!", "reactive()", "Deployed!"), 0.6),
     bubble_cycle(665, 262, c("Streamlit!", "Flourish!", "lasso!"), 1.8), '
', petals, '
</svg>')
}

# ---------- UI ----------
css <- paste0("
body { background:#FBF8F2; font-family:'Segoe UI','Malgun Gothic',sans-serif; color:#24312B; }
.hero { background:", EWHA, "; color:#fff; padding:26px 30px 18px; border-radius:0 0 22px 22px;
        margin:0 -15px 22px; text-align:center; }
.hero h1 { font-weight:800; margin:0 0 6px; font-size:40px; letter-spacing:.5px; }
.hero p  { margin:0; opacity:.9; font-size:16px; }
.cardx { background:#fff; border-radius:18px; padding:20px 24px; margin-bottom:22px;
         box-shadow:0 4px 18px rgba(0,70,42,.08); }
.cardx h3 { color:", EWHA, "; font-weight:800; margin-top:0; }
.classroom { width:100%; height:auto; border-radius:14px; display:block; }
.chip { display:inline-block; background:#E8F2EC; color:", EWHA, "; border-radius:14px;
        padding:3px 11px; margin:3px; font-size:13px; font-weight:600; }
.chip.ms { background:#FCE4EC; color:", PINK, "; }
.chip.now { background:", EWHA, "; color:#fff; }
.chip.ms.now { background:", PINK, "; color:#fff; }
.topic-now { font-size:22px; font-weight:800; color:", EWHA, "; margin:4px 0; }
.sky { width:100%; height:auto; display:block; border-radius:12px; }
.sky .nm { font-size:13px; fill:#E8EEF5; }
.sky .tn { font-size:19px; font-weight:800; text-anchor:middle; }
.sky .st, .sky .nm, .sky .tn, .sky .msg { opacity:0; transition:opacity 1.2s ease; }
.sky .ln { stroke-dasharray:1; stroke-dashoffset:1; transition:stroke-dashoffset 1.4s ease; }
.sky.lit .st, .sky.lit .nm, .sky.lit .tn, .sky.lit .msg { opacity:1; }
.sky.lit .ln { stroke-dashoffset:0; }
.sky:not(.lit) .st, .sky:not(.lit) .nm, .sky:not(.lit) .tn, .sky:not(.lit) .msg,
.sky:not(.lit) .ln { transition:none !important; }
.sky.lit .tw { animation:twinkle 2.4s ease-in-out infinite alternate; }
.sky .bgst { animation:twinkle 3.2s ease-in-out infinite alternate; }
@keyframes twinkle { from { opacity:1; } to { opacity:.35; } }
.sky .shoot { animation:shoot 9s linear infinite; animation-delay:4s; }
@keyframes shoot { 0% { transform:translate(-120px,60px); opacity:0; }
                   2% { opacity:.9; } 10% { transform:translate(700px,280px); opacity:0; }
                   100% { transform:translate(700px,280px); opacity:0; } }
.btn-sky { background:transparent; color:#FFE58A; border:1.5px solid #FFE58A; border-radius:22px;
           padding:7px 22px; font-weight:700; }
.btn-sky:hover { background:#FFE58A; color:#081626; }
.gallery { display:grid; grid-template-columns:repeat(5, 1fr); gap:14px; }
.shot { cursor:zoom-in; border-radius:10px; overflow:hidden; background:#F4F1EA;
        box-shadow:0 2px 10px rgba(0,0,0,.10); transition:transform .18s, box-shadow .18s; }
.shot:hover { transform:translateY(-4px) scale(1.03); box-shadow:0 8px 22px rgba(0,70,42,.22); }
.shot img { width:100%; display:block; aspect-ratio:16/9.5; object-fit:cover; object-position:top; }
.shot-name { text-align:center; font-weight:800; font-size:14px; color:", EWHA, "; padding:6px 0 7px; }
.era { color:#8A968F; font-size:15px; margin:-6px 0 14px; }
#lightbox { display:none; position:fixed; inset:0; background:rgba(8,22,38,.88); z-index:9000;
            align-items:center; justify-content:center; flex-direction:column; cursor:zoom-out; }
#lightbox img { max-width:88vw; max-height:80vh; border-radius:10px; box-shadow:0 10px 40px rgba(0,0,0,.5); }
#lightbox div { color:#fff; font-size:24px; font-weight:800; margin-top:14px; }
@media (max-width: 900px) { .gallery { grid-template-columns:repeat(2, 1fr); } }
.btn-party { background:", PINK, "; color:#fff; border:none; font-weight:700; font-size:17px;
             padding:10px 26px; border-radius:24px; }
.btn-party:hover { background:#D4527B; color:#fff; }
.confetti { position:fixed; top:-12px; width:10px; height:14px; z-index:9999; pointer-events:none;
            animation:fall linear forwards; }
@keyframes fall { to { transform:translateY(110vh) rotate(720deg); } }
.irs--shiny .irs-bar { background:", EWHA, "; border-color:", EWHA, "; }
.irs--shiny .irs-single { background:", EWHA, "; }
")

js_sky <- "
var skyTimer = null;
function lightSky() {
  var s = document.getElementById('sky');
  if (!s) return;
  s.classList.remove('lit');
  void s.getBoundingClientRect();
  setTimeout(function() { s.classList.add('lit'); }, 60);
  clearTimeout(skyTimer);
  skyTimer = setTimeout(function() { window.confetti(200); }, %d);
}
var skyStarted = false;
function checkSky() {
  var s = document.getElementById('sky');
  if (skyStarted || !s) return;
  var r = s.getBoundingClientRect(), h = window.innerHeight;
  var seen = Math.min(r.bottom, h) - Math.max(r.top, 0);
  if (seen > Math.min(r.height, h) * 0.5) { skyStarted = true; lightSky(); }
}
window.addEventListener('scroll', checkSky, { passive: true });
window.addEventListener('resize', checkSky);
setInterval(checkSky, 500);"

js <- "
window.confetti = function(n) {
  var cols = ['#00462A','#E86A92','#FFFFFF','#F2C14E','#7FB77E','#8DB3E2'];
  for (var i = 0; i < n; i++) {
    var d = document.createElement('div');
    d.className = 'confetti';
    d.style.left = (Math.random() * 100) + 'vw';
    d.style.background = cols[i % cols.length];
    d.style.border = '1px solid rgba(0,0,0,.06)';
    d.style.borderRadius = (Math.random() < .4) ? '50%' : '2px';
    d.style.animationDuration = (2.5 + Math.random() * 2.5) + 's';
    d.style.animationDelay = (Math.random() * 0.8) + 's';
    document.body.appendChild(d);
    setTimeout(function(el){ return function(){ el.remove(); }; }(d), 6000);
  }
};
Shiny.addCustomMessageHandler('confetti', function(n) { window.confetti(n); });"

# ---------- 4. Finale: every student is a star ----------
sky_cols <- c("#7FE0B0", "#6FD3C6", "#F6D365", "#F7B267", "#F59E8B",
              "#A9C9F5", "#C9B3F2", "#A8E6A1", "#F7A1C0", "#9FC1E0")

# Each team's constellation is one letter; together: E W H A / G R A P H S.
# stars = one per member (in member order), paths = lines (may pass through non-star points).
P <- function(...) matrix(c(...), ncol = 2, byrow = TRUE)
letters_def <- list(
  E  = list(stars = P(1,0, 0,0, 0.75,0.5, 0,1, 1,1),
            paths = list(P(1,0, 0,0, 0,1, 1,1), P(0,0.5, 0.75,0.5))),
  W  = list(stars = P(0,0, 0.25,1, 0.5,0.35, 0.75,1, 1,0),
            paths = list(P(0,0, 0.25,1, 0.5,0.35, 0.75,1, 1,0))),
  H4 = list(stars = P(0,0, 0,1, 1,0, 1,1),
            paths = list(P(0,0, 0,1), P(1,0, 1,1), P(0,0.5, 1,0.5))),
  H5 = list(stars = P(0,0, 0,1, 0.5,0.5, 1,0, 1,1),
            paths = list(P(0,0, 0,1), P(1,0, 1,1), P(0,0.5, 1,0.5))),
  A  = list(stars = P(0,1, 0.25,0.5, 0.5,0, 0.75,0.5, 1,1),
            paths = list(P(0,1, 0.5,0, 1,1), P(0.25,0.5, 0.75,0.5))),
  G  = list(stars = P(1,0.12, 0.35,0, 0,0.55, 0.45,1, 1,0.62),
            paths = list(P(1,0.12, 0.35,0, 0,0.55, 0.45,1, 1,0.62, 0.55,0.62))),
  R  = list(stars = P(0,1, 0,0, 0.9,0.22, 0,0.5, 1,1),
            paths = list(P(0,1, 0,0, 0.7,0, 0.9,0.22, 0.7,0.5, 0,0.5), P(0.4,0.5, 1,1))),
  Pp = list(stars = P(0,1, 0,0, 0.9,0.22, 0.65,0.5, 0,0.5),
            paths = list(P(0,1, 0,0, 0.7,0, 0.9,0.22, 0.65,0.5, 0,0.5))),
  S  = list(stars = P(1,0.05, 0,0.25, 0.5,0.5, 1,0.75, 0,0.95),
            paths = list(P(1,0.05, 0.35,0, 0,0.25, 0.5,0.5, 1,0.75, 0.65,1, 0,0.95))))
letters_def$D  <- list(stars = P(0,0, 0.6,0.03, 1,0.5, 0.6,0.97, 0,1),
                       paths = list(P(0,0, 0.6,0.03, 0.9,0.25, 1,0.5, 0.9,0.75, 0.6,0.97, 0,1, 0,0)))
letters_def$T4 <- list(stars = P(0,0, 0.5,0, 1,0, 0.5,1),
                       paths = list(P(0,0, 1,0), P(0.5,0, 0.5,1)))
letters_def$V  <- list(stars = P(0,0, 0.25,0.5, 0.5,1, 0.75,0.5, 1,0),
                       paths = list(P(0,0, 0.5,1, 1,0)))
letters_def$I  <- list(stars = P(0.15,0, 0.85,0, 0.5,0.5, 0.15,1, 0.85,1),
                       paths = list(P(0.15,0, 0.85,0), P(0.5,0, 0.5,1), P(0.15,1, 0.85,1)))
letters_def$U  <- list(stars = P(0,0, 0,0.7, 0.5,1, 1,0.7, 1,0),
                       paths = list(P(0,0, 0,0.7, 0.15,0.92, 0.5,1, 0.85,0.92, 1,0.7, 1,0)))
letters_def$L  <- list(stars = P(0,0, 0,0.5, 0,1, 0.5,1, 1,1),
                       paths = list(P(0,0, 0,1, 1,1)))
# D A T A / V I S U A L
team_letter <- c("D", "A", "T4", "A", "V", "I", "S", "U", "A", "L")

sky_svg <- function() {
  cx  <- c(337.5, 512.5, 687.5, 862.5, 162.5, 337.5, 512.5, 687.5, 862.5, 1037.5)
  top <- c(rep(125, 4), rep(420, 6))
  W <- 110; H <- 130
  out <- character(0)
  set.seed(42)
  bg <- paste(sprintf('<circle cx="%.0f" cy="%.0f" r="%.1f" fill="#FFFFFF" opacity="%.2f" class="bgst" style="animation-delay:-%.1fs"/>',
                      runif(170, 0, 1200), runif(170, 0, 820), runif(170, 0.5, 1.6),
                      runif(170, 0.25, 0.8), runif(170, 0, 4)), collapse = "")
  for (t in seq_along(teams)) {
    nm <- members[[teams[t]]]; n <- length(nm)
    L  <- letters_def[[team_letter[t]]]
    stopifnot(nrow(L$stars) == n)
    col <- sky_cols[t]; x0 <- cx[t] - W / 2; y0 <- top[t]
    d0 <- 0.8 + (t - 1) * 1.1
    i  <- seq_len(n)
    xs <- x0 + L$stars[, 1] * W; ys <- y0 + L$stars[, 2] * H
    lines <- paste(sapply(L$paths, function(p)
      f('<path class="ln" pathLength="1" d="M%s" fill="none" stroke="%s" stroke-width="1.8" stroke-linejoin="round" opacity="0.8" style="transition-delay:%.2fs"/>',
        paste(sprintf("%.1f,%.1f", x0 + p[, 1] * W, y0 + p[, 2] * H), collapse = " L"), col, d0 + 0.55)),
      collapse = "")
    stars <- paste(sprintf(
      '<g class="st" style="transition-delay:%.2fs"><circle cx="%.1f" cy="%.1f" r="11" fill="%s" opacity="0.4" filter="url(#glow)"/><circle class="tw" cx="%.1f" cy="%.1f" r="4.2" fill="#FFFFFF" style="animation-delay:-%.1fs"/></g>',
      d0 + 0.1 * i, xs, ys, col, xs, ys, i * 0.7), collapse = "")
    label <- f('<text class="tn" x="%.1f" y="%.0f" fill="%s" style="transition-delay:%.2fs">%s</text>',
               cx[t], y0 + H + 32, col, d0 + 0.8, teams[t])
    names <- paste(sprintf(
      '<text class="nm" x="%.1f" y="%.0f" text-anchor="middle" style="transition-delay:%.2fs">%s</text>',
      cx[t], y0 + H + 52 + (i - 1) * 16, d0 + 0.9 + 0.08 * i, nm), collapse = "")
    out <- c(out, lines, stars, label, names)
  }
  t_end <- 0.8 + length(teams) * 1.1 + 0.8
  paste0('
<svg id="sky" class="sky" viewBox="0 0 1200 830" xmlns="http://www.w3.org/2000/svg"
     font-family="Segoe UI, Malgun Gothic, sans-serif">
<defs>
  <linearGradient id="night" x1="0" y1="0" x2="0" y2="1">
    <stop offset="0" stop-color="#081626"/><stop offset="0.7" stop-color="#0E2A33"/>
    <stop offset="1" stop-color="#0F3B2C"/></linearGradient>
  <filter id="glow" x="-1" y="-1" width="3" height="3"><feGaussianBlur stdDeviation="4"/></filter>
</defs>
<rect width="1200" height="830" fill="url(#night)"/>
', bg, '
<line class="shoot" x1="0" y1="0" x2="90" y2="28" stroke="#FFFFFF" stroke-width="2" stroke-linecap="round" opacity="0"/>
<text x="600" y="58" text-anchor="middle" font-size="26" fill="#FFFFFF" opacity="0.92" font-weight="700">The Fall 2026 sky</text>
<text x="600" y="86" text-anchor="middle" font-size="15" fill="#B8C7D6">one star for each of you</text>
', paste(out, collapse = "\n"), '
<text class="msg" x="600" y="718" text-anchor="middle" font-size="16" fill="#B8C7D6" letter-spacing="3"
      style="transition-delay:', t_end, 's">EWHA · STATISTICAL GRAPHICS WITH BIG DATA · FALL 2026</text>
<text class="msg" x="600" y="752" text-anchor="middle" font-size="18" fill="#E8EEF5"
      style="transition-delay:', t_end + 1.4, 's">', N_STUDENTS, ' students, 10 teams, one class. You made this semester shine.</text>
<text class="msg" x="600" y="800" text-anchor="middle" font-size="28" fill="#F7A1C0" font-weight="800"
      style="transition-delay:', t_end + 3.2, 's">Thank You, 수고하셨습니다.</text>
</svg>')
}
SKY_END_MS <- round((0.8 + length(teams) * 1.1 + 0.8 + 3.8) * 1000)

# ---------- UI ----------
ui <- fluidPage(
  title = "Thank You, Class of Fall 2026",
  tags$head(tags$style(HTML(css)), tags$script(HTML(js)),
            tags$script(HTML(sprintf(js_sky, SKY_END_MS)))),

  div(class = "hero",
      h1("Thank You, Class of Fall 2026!"),
      p("39209-01 Statistical Graphics with Big Data · Ewha Womans University · December 2026")),

  fluidRow(column(10, offset = 1,
    div(class = "cardx", style = "padding:12px;", HTML(classroom_svg())),
    div(style = "text-align:center; margin:-6px 0 22px;",
        actionButton("party", "\U0001F389  Celebrate!", class = "btn-party"),
        div(style = "margin-top:8px; color:#5D6B64;", textOutput("cheers", inline = TRUE)))
  )),

  fluidRow(column(10, offset = 1,
    div(class = "cardx",
      h3("What we learned this semester"),
      p("Press ▶ under the slider and watch the semester grow.",
        span(class = "chip", "topic"), span(class = "chip ms", "milestone")),
      sliderInput("step", NULL, min = 1, max = NJ, value = 1, step = 1, ticks = FALSE,
                  width = "100%",
                  animate = animationOptions(interval = 1300, loop = FALSE)),
      fluidRow(
        column(8, plotOutput("journey_plot", height = "400px")),
        column(4, uiOutput("journey_card"))
      ))
  )),

  fluidRow(column(10, offset = 1,
    div(class = "cardx",
      h3("Our class, after PCA"),
      fluidRow(
        column(4,
          p("Every dot is one of you. Projected onto the two most important directions,",
            "all ten teams land in the same shape."),
          selectInput("team", "Highlight a team", choices = c("All teams", teams)),
          uiOutput("team_note")),
        column(8, plotOutput("heart_plot", height = "420px"))
      ))
  )),

  fluidRow(column(10, offset = 1,
    div(class = "cardx",
      h3("Project 1: Where it all began"),
      p(class = "era", "October · your first slides, your first questions"),
      gallery("p1", "-01.png"))
  )),

  fluidRow(column(10, offset = 1,
    div(class = "cardx",
      h3("Project 3: What you built"),
      p(class = "era", "December · R Shiny and Streamlit apps, live on the web"),
      gallery("p3", ".jpg"))
  )),

  div(id = "lightbox", onclick = "this.style.display='none'",
      tags$img(id = "lb-img", src = ""), div(id = "lb-cap")),
  tags$script(HTML("function openShot(src, cap) {
    document.getElementById('lb-img').src = src;
    document.getElementById('lb-cap').textContent = cap;
    document.getElementById('lightbox').style.display = 'flex'; }")),

  fluidRow(column(10, offset = 1,
    div(class = "cardx", style = "padding:12px; background:#081626;",
        HTML(sky_svg()),
        div(style = "text-align:center; padding:10px 0 4px;",
            tags$button(class = "btn-sky", onclick = "lightSky()",
                        "✨  Light up the sky again"))),
    div(style = "text-align:center; color:#8A968F; margin:6px 0 30px; font-size:13px;",
        "Built with R Shiny + ggplot2 — the same tools you now know how to use.")
  ))
)

# ---------- Server ----------
server <- function(input, output, session) {

  session$onFlushed(function() session$sendCustomMessage("confetti", 120), once = TRUE)

  n_cheers <- reactiveVal(0)
  observeEvent(input$party, {
    n_cheers(n_cheers() + 1)
    session$sendCustomMessage("confetti", 160)
  })
  output$cheers <- renderText({
    if (n_cheers() == 0) "Click to celebrate the end of the semester!"
    else paste0("Thank-yous sent: ", n_cheers(), " \U0001F49A")
  })

  output$journey_plot <- renderPlot({
    k  <- input$step
    d  <- journey
    d$state <- ifelse(d$step > k, "later", d$kind)
    done <- d[d$step <= k, ]
    done$ny <- ifelse(done$step %% 2 == 0, 1, -1) * ifelse(done$kind == "topic", 8, 11)
    top  <- done[done$kind == "topic", ]
    big  <- done[done$kind != "topic", ]
    ggplot(d, aes(step, skill)) +
      geom_line(colour = "grey85", linewidth = 1, linetype = "dashed") +
      geom_area(data = done, fill = EWHA, alpha = 0.12) +
      geom_line(data = done, colour = EWHA, linewidth = 1.6) +
      geom_point(data = d[d$state == "later", ], colour = "grey80", size = 3) +
      geom_point(data = top, colour = "white", fill = EWHA, shape = 21, size = 4, stroke = 1.2) +
      geom_point(data = big, colour = "white", fill = PINK, shape = 23, size = 7, stroke = 1.2) +
      geom_point(data = done[done$step == k, ], colour = PINK, shape = 21, size = 11,
                 stroke = 1.6, fill = NA) +
      geom_label(data = top, aes(y = skill + ny, label = short),
                 size = 3.3, label.size = 0, fill = "#F2F7F4", colour = EWHA, fontface = "bold") +
      geom_label(data = big, aes(y = skill + ny, label = short),
                 size = 3.8, label.size = 0, fill = PINK, colour = "white", fontface = "bold") +
      scale_x_continuous(breaks = NULL, expand = expansion(add = 1.2)) +
      scale_y_continuous(limits = c(-6, 116), breaks = NULL) +
      labs(x = "September  →  December", y = "Your data-viz superpowers") +
      theme_minimal(base_size = 15) +
      theme(panel.grid = element_blank(),
            axis.title = element_text(colour = "#5D6B64"))
  })

  output$journey_card <- renderUI({
    k <- input$step
    tagList(
      div(style = "color:#8A968F; font-size:13px;", paste0("Step ", k, " of ", NJ)),
      div(class = "topic-now",
          style = if (journey$kind[k] != "topic") paste0("color:", PINK, ";"),
          journey$title[k]),
      p(journey$desc[k]),
      tags$hr(),
      div(style = "font-size:13px; color:#5D6B64; margin-bottom:4px;", "Our semester so far:"),
      lapply(seq_len(k), function(i)
        span(class = paste("chip", if (journey$kind[i] != "topic") "ms", if (i == k) "now"),
             journey$short[i]))
    )
  })

  output$heart_plot <- renderPlot({
    sel <- input$team
    g <- grid
    g$hl <- if (sel == "All teams") TRUE else g$team == sel
    ggplot(g, aes(x, y)) +
      geom_path(data = data.frame(x = hx, y = hy), colour = PINK, linewidth = 1.2, alpha = 0.5) +
      geom_point(data = g[!g$hl, ], colour = "grey85", size = 3) +
      geom_point(data = g[g$hl, ], aes(colour = team), size = if (sel == "All teams") 3.4 else 4.6) +
      scale_colour_manual(values = setNames(team_cols, teams), guide = "none") +
      coord_equal() +
      labs(x = "PC1: Participation", y = "PC2: Teamwork",
           caption = "Proportion of Variance explained by you: 100%") +
      theme_minimal(base_size = 15) +
      theme(panel.grid = element_blank(), axis.text = element_blank(),
            axis.title = element_text(colour = EWHA, face = "bold"),
            plot.caption = element_text(colour = PINK, face = "bold", size = 13))
  })

  output$team_note <- renderUI({
    if (input$team == "All teams")
      p(style = "color:#5D6B64;", "10 teams, one class. Pick a team to see where they are.")
    else {
      col <- team_cols[match(input$team, teams)]
      tagList(
        p(style = paste0("color:", col, "; font-weight:800; font-size:18px; margin-bottom:4px;"),
          paste0("Thank you, ", input$team, "!")),
        lapply(members[[input$team]], function(m)
          div(style = "font-size:16px; padding:2px 0;", "♥ ", m)))
    }
  })
}

shinyApp(ui, server)
