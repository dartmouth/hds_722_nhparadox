# ============================================================
# A NH Paradox
# Author: Pritish
# ============================================================

# ============================================================
# Libraries
# ============================================================
library(shiny)
library(bslib)
library(ggiraph)
library(tidyverse)
library(biscale)
library(cowplot)
library(sf)
library(ggrepel)
library(grid)
library(shinyWidgets)
library(fontawesome)
library(ggbump)
library(shinyjs)
library(glue)
library(magick)
library(base64enc)

source("global.R", local = TRUE)

nhdata <- readRDS("data/nhdata.rds")
usdata <- readRDS("data/usdata.rds")

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0) y else x


# ============================================================
# Theme
# ============================================================
app_theme <- bs_theme(
    bg = "#F8F9FA",
    fg = "#2C3E50",
    primary = "#2C3E50",
    secondary = "#E8E8E8",
    base_font = font_google("Source Sans Pro"),
    heading_font = font_google("Montserrat")
)

nh_colors <- c(
    "All Cancer Types" = "#6baed6",
    "Brain Cancer" = "#5f586d",
    "Bladder Cancer" = "#a03800",
    "Breast Cancer (Female - Invasive)" = "#f472a8"
)

cancer_types <- names(nh_colors)


# ============================================================
# Helpers
# ============================================================
anno_box <- function(emoji, title, body, bg, border) {
    div(
        style = glue(
            "font-size:.82rem;color:#555;padding:10px 12px;background:{bg}; 
       border-left:3px solid {border};border-radius:6px;"
        ),
        tags$b(paste(emoji, title)),
        tags$p(body, style = "margin:4px 0 0 0;")
    )
}

make_stat <- function(label, value, icon, color) {
    div(
        style = glue(
            "background:{color}15;border-radius:8px;padding:12px; 
       border-left:3px solid {color};margin-bottom:12px;"
        ),
        tags$small(label, style = "color:gray;"),
        div(
            style = "display:flex;align-items:center;gap:8px;margin:4px 0;",
            HTML(fontawesome::fa(icon, fill = color, height = "1.2em")),
            tags$b(value)
        ),
        tags$small("2013-2022", style = "color:gray;")
    )
}


# ============================================================
# CSS
# ============================================================
app_css <- glue("
  @import url('https://fonts.googleapis.com/css2?family=Montserrat:wght@600;700;800&family=Source+Sans+Pro&display=swap');

  *, *::before, *::after {{ box-sizing: border-box; }}
  body, p, .card-body, .shiny-text-output {{ font-family: 'Source Sans Pro', sans-serif; }}
  h1,h2,h3,h4,.card-header {{ font-family:'Montserrat',sans-serif !important; font-weight:700; }}

  :root {{
    --navy-900: #061c38;
    --navy-800: #08274d;
    --navy-700: #0A3161;
    --gold: #F2B400;
    --gold-dk: #DAA520;
    --white: #ffffff;
    --gray-50: #f9fafb;
    --gray-100: #f3f4f6;
    --gray-200: #e5e7eb;
    --gray-500: #6b7280;
    --gray-700: #374151;
    --gray-900: #111827;
    --ease: cubic-bezier(.4,0,.2,1);
    --radius: 12px;
    --radius-sm: 8px;
    --shadow-sm: 0 1px 3px rgba(0,0,0,.08);
    --shadow-md: 0 4px 16px rgba(0,0,0,.10);
    --shadow-lg: 0 16px 40px rgba(0,0,0,.18);
    --pill-all: {nh_colors['All Cancer Types']};
    --pill-brain: {nh_colors['Brain Cancer']};
    --pill-bladder: {nh_colors['Bladder Cancer']};
    --pill-breast: {nh_colors['Breast Cancer (Female - Invasive)']};
  }}

  /* ── Navbar ───────────────────────────────────────────── */
  .navbar {{ display: none !important; }}
  .bslib-page-navbar > .tab-content {{ padding-top: 0 !important; }}

  /* ── Page wrapper ─────────────────────────────────────── */
  .wrap {{ max-width:1400px; margin:0 auto; padding:0 20px; }}

  /* ── HERO ─────────────────────────────────────────────── */
  .hero {{
    position:relative; overflow:hidden; color:var(--white);
    background:
      radial-gradient(900px 360px at 80% -30%, rgba(255,255,255,.10), transparent 60%),
      linear-gradient(135deg, var(--navy-900) 0%, var(--navy-800) 45%, var(--navy-700) 100%);
    border-radius:var(--radius); padding:52px 36px 44px; box-shadow:var(--shadow-lg);
    border:1px solid rgba(255,255,255,.06);
  }}
  .hero-inner {{ display:grid; grid-template-columns:1fr auto; gap:32px; align-items:center; }}
  .hero-left {{ display:flex; flex-direction:column; gap:14px; }}
  .hero-right {{ display:flex; flex-direction:column; align-items:center; gap:10px; flex-shrink:0; }}
  .hero-lockup {{ display:flex; align-items:center; gap:18px; }}
  .hero-logo {{ height:72px; width:auto; filter: drop-shadow(0 2px 8px rgba(0,0,0,.35)) brightness(1.15); flex-shrink:0; }}
  .hero-titles {{ display:flex; flex-direction:column; gap:2px; }}
  .hero-eyebrow {{ font-size:.75rem; font-weight:700; letter-spacing:.12em; text-transform:uppercase; color:var(--gold); font-family:'Montserrat',sans-serif; }}
  .hero-h1 {{ margin:0; font-weight:800; line-height:1.15; font-size:clamp(1.55rem,2.8vw,2.1rem); color:var(--white); }}
  .hero-sub {{ margin:0; font-size:clamp(.92rem,1.4vw,1.05rem); color:rgba(255,255,255,.85); max-width:560px; line-height:1.55; }}
  .hero-badges {{ display:flex; gap:8px; flex-wrap:wrap; }}
  .hero-badge {{ background:rgba(255,255,255,.12); border:1px solid rgba(255,255,255,.20); color:var(--white); border-radius:999px; padding:5px 12px; font-size:.78rem; backdrop-filter:blur(3px); transition:background var(--ease) .15s; }}
  .hero-badge:hover {{ background:rgba(255,255,255,.22); }}

  /* ── CTA buttons ──────────────────────────────────────── */
  .hero-cta {{ display:flex; gap:10px; flex-wrap:wrap; }}
  .btn-hero-primary, .btn-hero-ghost {{
    font-family:'Montserrat',sans-serif; font-weight:700; font-size:.88rem; border-radius:999px; padding:10px 22px;
    cursor:pointer; transition:all var(--ease) .18s; border:2px solid transparent; letter-spacing:.02em;
  }}
  .btn-hero-primary {{ background:var(--gold); color:var(--navy-900); box-shadow:0 2px 12px rgba(242,180,0,.35); }}
  .btn-hero-primary:hover {{ background:var(--gold-dk); box-shadow:0 4px 20px rgba(242,180,0,.55); transform:translateY(-1px); }}
  .btn-hero-ghost {{ background:rgba(255,255,255,.10); color:var(--white); border-color:rgba(255,255,255,.30); backdrop-filter:blur(4px); }}
  .btn-hero-ghost:hover {{ background:rgba(255,255,255,.20); border-color:rgba(255,255,255,.55); transform:translateY(-1px); }}

  /* ── QR placeholder ───────────────────────────────────── */
  .qr-wrap {{
    width:130px; height:130px; border-radius:var(--radius-sm); background:rgba(255,255,255,.08);
    border:2px dashed rgba(255,255,255,.28); display:flex; flex-direction:column; align-items:center; justify-content:center; gap:6px;
    color:rgba(255,255,255,.55); font-size:.7rem; font-family:'Montserrat',sans-serif; font-weight:600; letter-spacing:.06em; text-transform:uppercase;
  }}
  .qr-icon {{ font-size:2rem; line-height:1; opacity:.5; }}
  .qr-label {{ margin:0; }}

  /* ── Prose section ────────────────────────────────────── */
  .section-wrap {{ padding:36px 0 8px; }}
  .section-label {{ font-size:.72rem; font-weight:700; letter-spacing:.12em; text-transform:uppercase; color:var(--navy-700); margin:0 0 18px; padding-bottom:6px; border-bottom:2px solid var(--gray-200); }}
  .prose-grid {{ display:flex; flex-direction:column; gap:16px; margin-bottom:20px; }}
  .prose-card {{ background:var(--white); border-radius:var(--radius); border:1px solid var(--gray-200); padding:22px 24px; box-shadow:var(--shadow-sm); transition:box-shadow var(--ease) .2s, transform var(--ease) .2s; }}
  .prose-card:hover {{ box-shadow:var(--shadow-md); transform:translateY(-2px); }}
  .prose-card-h {{ font-family:'Montserrat',sans-serif; font-weight:700; font-size:.95rem; color:var(--navy-700); margin:0 0 10px; display:flex; align-items:center; gap:8px; }}
  .prose-card-h .pc-icon {{ width:26px; height:26px; border-radius:6px; background:var(--navy-700); color:var(--white); display:flex; align-items:center; justify-content:center; font-size:.85rem; }}
  .prose-card p, .prose-card li {{ font-size:.88rem; color:var(--gray-700); line-height:1.65; margin:0 0 6px; }}

  /* ── Cards ────────────────────────────────────────────── */
  .card {{ border-radius:var(--radius) !important; box-shadow:var(--shadow-sm) !important; border:1px solid var(--gray-200) !important; transition:box-shadow var(--ease) .2s; overflow: visible !important; }}
  .card:hover {{ box-shadow:var(--shadow-md) !important; }}
  .card-header {{ font-family:'Montserrat',sans-serif !important; font-weight:700; font-size:.95rem; background:var(--gray-50) !important; border-bottom:1px solid var(--gray-200) !important; padding:12px 16px !important; }}

  /* ── Girafe fill containers ───────────────────────────── */
  .girafe-output svg {{ width:100% !important; height:100% !important; }}
  .girafe-output {{ width:100% !important; }}

  /* ── Pill filter ─────────────────────────────────────── */
  #pill-filter {{ display:flex; gap:8px; flex-wrap:wrap; align-items:center; padding:6px 0 20px; }}
  #pill-filter .pill-btn {{ font-family:'Montserrat',sans-serif; font-weight:600; font-size:.82rem; border-radius:999px; padding:6px 14px; cursor:pointer; background:var(--white); color:var(--gray-900); border:1.5px solid var(--gray-200); transition:all var(--ease) .15s; }}
  #pill-filter .pill-btn:hover {{ border-color:var(--gray-500); transform:translateY(-1px); }}
  #pill-filter .pill-btn.active-all {{ background:var(--pill-all); color:#fff; border-color:var(--pill-all); }}
  #pill-filter .pill-btn.active-brain {{ background:var(--pill-brain); color:#fff; border-color:var(--pill-brain); }}
  #pill-filter .pill-btn.active-bladder {{ background:var(--pill-bladder); color:#fff; border-color:var(--pill-bladder); }}
  #pill-filter .pill-btn.active-breast-inv {{ background:var(--pill-breast); color:#fff; border-color:var(--pill-breast); }}

  /* ── Act headers ─────────────────────────────────────── */
  .act-title {{ font-family:'Montserrat',sans-serif; font-weight:800; font-size:1.25rem; color:var(--gray-900); margin:0 0 4px; }}
  .act-sub {{ font-size:.9rem; color:var(--gray-500); margin:0 0 20px; max-width:640px; line-height:1.6; }}

  /* ── Hint animation (right-aligned, gentle) ───────────── */
  .map-hint {{ text-align:right; font-size:0.82rem; color:var(--gray-500); margin-bottom:4px; animation:pulse 3s ease-in-out infinite; }}
  @keyframes pulse {{ 0%, 100% {{ opacity:1; }} 50% {{ opacity:0.25; }} }}

  /* ── Result cards ─────────────────────────────────────── */
  .result-card {{ border:1px solid var(--gray-200); border-left:6px solid var(--accent,#6baed6); background:var(--gray-50); border-radius:10px; padding:12px 14px; box-shadow:var(--shadow-sm); }}
  .result-title {{ font-weight:700; margin:0 0 4px; color:var(--gray-900); display:flex; align-items:center; gap:8px; }}
  .result-badge {{ display:inline-block; font-weight:700; color:white; background:var(--accent,#6baed6); border-radius:999px; padding:2px 8px; font-size:.72rem; }}
  .result-note {{ margin:6px 0 0; color:#4b5563; font-size:.9rem; }}
  .county-line {{ font-size:.92rem; color:var(--gray-700); margin:2px 0; }}
  .county-icon {{ display:inline-block; width:1.1em; text-align:center; margin-right:6px; font-weight:700; }}
  .icon-stay {{ color:#e53935; }}
  .icon-move {{ color:#1e88e5; }}

  /* ── Explainer overlay ────────────────────────────────── */
  .explainer-overlay {{ position:fixed; inset:0; z-index:2000; display:none; background:rgba(17,24,39,.55); backdrop-filter:blur(2px); }}
  .explainer-card {{ position:absolute; left:50%; top:50%; transform:translate(-50%,-50%); width:min(860px,92vw); background:var(--white); color:var(--gray-900); border-radius:var(--radius); box-shadow:0 10px 30px rgba(0,0,0,.25); border:1px solid var(--gray-200); padding:22px 24px; animation:slideUp .22s var(--ease) both; }}
  @keyframes slideUp {{ from {{ opacity:0; transform:translate(-50%,-46%); }} to {{ opacity:1; transform:translate(-50%,-50%); }} }}
  .explainer-title {{ font-weight:800; font-size:1.1rem; margin:0 0 6px; }}
  .explainer-sub {{ color:var(--gray-500); margin:0 0 14px; font-size:.93rem; }}
  .explainer-grid {{ display:grid; grid-template-columns:1fr 1fr; gap:14px; }}
  .explainer-box {{ border:1px solid var(--gray-200); border-radius:10px; padding:14px; background:var(--gray-50); }}
  .explainer-h {{ font-weight:700; margin:0 0 6px; font-size:.93rem; }}
  .explainer-li {{ margin:0 0 6px; font-size:.91rem; color:var(--gray-700); }}
  .explainer-actions {{ display:flex; justify-content:flex-end; gap:8px; margin-top:12px; }}
  .btn-primary-x {{ background:var(--gray-900); color:#fff; border:0; padding:8px 14px; border-radius:8px; cursor:pointer; font-weight:600; transition:background var(--ease) .15s; }}
  .btn-primary-x:hover {{ background:#374151; }}
  .btn-ghost-x {{ background:transparent; color:var(--gray-700); border:1px solid var(--gray-200); padding:8px 14px; border-radius:8px; cursor:pointer; transition:all var(--ease) .15s; }}
  .btn-ghost-x:hover {{ background:var(--gray-100); }}
  .explainer-overlay.fade-in {{ animation:fadeIn .18s ease-out forwards; }}
  .explainer-overlay.fade-out {{ animation:fadeOut .18s ease-in forwards; }}
  @keyframes fadeIn {{ from {{opacity:0}} to {{opacity:1}} }}
  @keyframes fadeOut {{ from {{opacity:1}} to {{opacity:0}} }}

  /* ── Divider / footer ─────────────────────────────────── */
  .section-divider {{ border:none; border-top:1.5px solid var(--gray-200); margin:36px 0; opacity:.7; }}
  .footer-bar {{ background:var(--navy-700); color:#d9e2ef; padding:18px 28px; border-radius:var(--radius-sm); font-size:.82rem; margin-top:36px; display:flex; justify-content:space-between; align-items:center; flex-wrap:wrap; gap:12px; }}

  /* ── Responsive ───────────────────────────────────────── */
  @media (max-width:768px) {{
    .bslib-grid {{ grid-template-columns:1fr !important; }}
    .bslib-grid > * {{ grid-column:1 !important; }}
    .hero-inner {{ grid-template-columns:1fr; }}
    .hero-right {{ display:none; }}
    .hero {{ padding:38px 20px 32px; }}
    .prose-grid {{ grid-template-columns:1fr; }}
  }}
/* ── Filter pill wrapper ───────────────────────────────────────── */
/* OUTER: keep both sides centered */
.filter-pill{{
  display:flex;
  align-items:center;          /* center the left & right blocks vertically */
  justify-content:space-between;
  gap:14px;
  padding:10px 12px;
  border:1.5px solid var(--gray-200);
  background:#ffffff;
  border-radius:999px;
  box-shadow:var(--shadow-sm);
  margin:18px 0 8px;
  min-height:56px;             /* ensures a stable tall pill so centering is visible */
}}

/* LEFT block: center icon + label + help on the same baseline */
.filter-pill-left{{
  display:flex;
  align-items:center;          /* vertical centering INSIDE the left block */
  gap:10px;
  white-space:nowrap;
}}

.filter-icon{{
  font-size:1.8rem !important;
  color:#000 !important;
  display:inline-flex;
  align-items:center;
  justify-content:center;
  width:28px; height:28px;     /* consistent box for the icon */
  border-radius:999px;
  background:#fff8e1;
  border:1px solid #ffe2a1;
  line-height:1;               /* prevents extra vertical offset */
}}

/* BIG ribbon: visually large but not inflating row height */
.filter-ribbon{{
  font-size:2.2rem;            /* adjust if you want bigger/smaller */
  line-height:1;               /* critical: prevents row stretch */
  display:inline-flex;
  align-items:center;
  justify-content:center;
  margin-right:8px;
}}

.filter-label{{
  font-family:'Montserrat',sans-serif;
  font-weight:700;
  font-size:1.1rem !important;
  color:#111 !important;
  display:inline-flex;
  align-items:center;          /* center text with icon/ribbon */
  line-height:1.1;
}}

.filter-help{{
  font-size:.9rem; color:#6b7280;
  white-space:nowrap;
}}

/* RIGHT: the button row is also a flex row centered vertically */
.filter-pill-right{{
  display:flex;
  flex-wrap:wrap;
  align-items:center;          /* <- the key for vertical centering of buttons */
  gap:8px;
}}

/* BUTTONS: identical vertical metrics so they sit perfectly centered */
.pill-btn{{
  display:inline-flex;
  align-items:center;          /* centers label inside the button */
  justify-content:center;
  height:36px;                 /* fixed, consistent height */
  padding:0 14px;              /* horizontal only; vertical from height */
  line-height:1;               /* kill font extra leading */
  border-radius:999px;
}}

/* Optional: slightly taller outer pill + buttons if you want more breathing room */
/*
.filter-pill{{ min-height:60px; }}
.pill-btn{{ height:38px; }}
*/

/* Small screens: stack but keep each block centered */
@media (max-width:600px){{
  .filter-pill{{ flex-direction:column; align-items:stretch; gap:10px; border-radius:16px; }}
  .filter-pill-left, .filter-pill-right{{ justify-content:center; }}
}}

.filter-label {{
  font-size: 1.05rem !important;   /* increase text size */
  font-weight: 700;
  font-family: 'Montserrat', sans-serif;
  display: flex;
  align-items: center;
}}
/* Center the left filter block contents */
.filter-pill-left {{
  display: flex;
  flex-wrap: nowrap !important;     /* prevent wrapping */
  white-space: nowrap !important;   /* force content onto one line */
  align-items: center;
  justify-content: center;
  gap: 10px;
}}

.filter-label, .filter-help {{
  white-space: nowrap !important;   /* prevent text from breaking */
}}

/* Optional: on narrow screens, stack and center perfectly */
@media (max-width: 600px){{
  .filter-pill-left {{
    flex-direction: column;
    gap: 6px;
  }}
}}

/* Increase icon size & set color to black */
.filter-icon {{
  font-size: 0.9rem !important;     /* increase icon size */
  color: #000000 !important;        /* icon color */
  align-items: center;
  justify-content: center;
}}
/* Question icon below QR */
#howto_btn {{
  transition: transform .12s ease, opacity .12s ease;
}}
#howto_btn:hover {{
  transform: translateY(-1px);
  opacity: 1;
}}
.insight-dyn {{
  border: 1px solid var(--border, #fecaca);
  border-left: 6px solid var(--accent, #ef4444);
  background: var(--bg, #fff5f5);
  border-radius: 10px;
  padding: 12px 14px;
  box-shadow: var(--shadow-sm);
  color: var(--gray-900);
}}
.insight-dyn .insight-title {{
  font-weight: 700; margin: 0 0 4px 0; color: #111;
}}
.insight-dyn .insight-text {{
  margin: 0; color: #374151; line-height: 1.5; font-size: .95rem;
}}

/* THEMES */
/* red/green */
.theme-red  {{ --accent:#ef4444; --bg:#fff5f5; --border:#fecaca; }}
.theme-green{{ --accent:#16a34a; --bg:#eefcf3; --border:#bbf7d0; }}

/* BLUE THEME (#1e88e5) */
.theme-blue {{ --accent:#1e88e5; --bg:#eaf3ff; --border:#b7daf9; }}
")


# ============================================================
# JavaScript
# ============================================================
pill_js <- '
$(document).on("click", ".pill-btn", function() {
  $(".pill-btn").removeClass(function(i, c) {
    return (c.match(/active-\\S+/) || []).join(" ");
  });
  $(this).addClass($(this).data("active-class"));
  Shiny.setInputValue("cancer_type_pill", $(this).data("value"), {priority: "event"});
});
'

tab_nav_js <- HTML("\n(function(){\n  function goTab(val){\n    var el = document.querySelector('[data-value=\"'+val+'\"]');\n    if(el) el.click();\n  }\n  document.addEventListener('click', function(e){\n    if(e.target.closest('#cta_about'))  { e.preventDefault(); goTab('about_tab'); }\n    if(e.target.closest('#cta_explore')){ e.preventDefault(); goTab('explore_tab'); }\n  });\n})();\n")

overlay_js <- HTML("
(function(){
  // Install once
  if (window.__nhExplainerInstalled) return;
  window.__nhExplainerInstalled = true;

  function qs(id){ return document.getElementById(id); }

  // ------------------------------
  // Gate: only auto-show after a true user scroll gesture
  // ------------------------------
  var userScrollGate = { active: false };

  function resetGate(){
    userScrollGate.active = false;
  }
  function armGate(){
    userScrollGate.active = true;
  }

  // Consider these as *real* user scrolling intents
  window.addEventListener('wheel', armGate, { passive: true });
  window.addEventListener('touchmove', armGate, { passive: true });
  window.addEventListener('keydown', function(e){
    var k = e.key;
    // Keys that typically cause scrolling
    if (k === 'ArrowDown' || k === 'ArrowUp' ||
        k === 'PageDown' || k === 'PageUp' ||
        k === 'Home' || k === 'End' || k === ' ') {
      armGate();
    }
  });

  // --- Show / Hide (global helpers) ---
  function show(force){
    var ov = qs('explainerOverlay');
    if (!ov) { console.warn('[explainer] overlay not found'); return; }
    try {
      var suppressed = sessionStorage.getItem('maskingExplainerHidden') === '1';
      if (!force && suppressed) { return; }
    } catch(e) {}
    ov.style.display = 'block';
    ov.classList.remove('fade-out');
    ov.classList.add('fade-in');
  }
  function hide(){
    var ov = qs('explainerOverlay');
    if (!ov || ov.style.display !== 'block') return;
    ov.classList.remove('fade-in');
    ov.classList.add('fade-out');
    setTimeout(function(){ ov.style.display = 'none'; }, 160);
  }

  // Expose for console/server
  window.showMaskExplainer = function(force){ show(!!force); };
  window.hideMaskExplainer = hide;

  // --- Delegated click handlers (robust to re-renders) ---
  document.addEventListener('click', function(e){
    var t = e.target;
    if (!t || !t.closest) return;

    // Manual open — keep ONLY the explicit scatter help button
    if (t.closest('#open_overlay_btn')) {
      e.preventDefault();
      show(true);
      return;
    }

    // Dismiss (Got it)
    if (t.closest('#explainerDismiss')) {
      e.preventDefault();
      hide();
      return;
    }
    // Don't show again (session)
    if (t.closest('#explainerHideSession')) {
      e.preventDefault();
      try { sessionStorage.setItem('maskingExplainerHidden', '1'); } catch(e) {}
      hide();
      return;
    }
  }, true);

  // ESC to close
  document.addEventListener('keydown', function(e){
    if (e.key === 'Escape') hide();
  });

  // --- Auto-show when the scatter section is near mid-viewport,
  //     BUT ONLY after a user scroll gesture since the last init.
  function bindObserver(){
    var overlay = qs('explainerOverlay');
    var anchor  = qs('masking_section');
    if (!overlay || !anchor) return;            // try again later
    if (anchor.__observerAttached) return;      // don't double-observe
    anchor.__observerAttached = true;

    var shownThisPass = false;
    var io = new IntersectionObserver(function(entries){
      var e = entries && entries[0];
      if (!e) return;

      // allow retrigger after scrolling away
      if (e.intersectionRatio < 0.1) {
        shownThisPass = false;
        return;
      }
      // trigger when ~85% visible AND user actually scrolled after init
      if (e.isIntersecting && e.intersectionRatio >= 0.55 && !shownThisPass) {
        if (!userScrollGate.active) {
          // Don't auto-show if user hasn't scrolled yet (prevents tab-switch pops)
          return;
        }
        shownThisPass = true;
        show(false);   // respects 'Don't show again'
      }
    }, {
      root: null,
      rootMargin: '-25% 0px -35% 0px',          // shrinks effective viewport
      threshold: [0, 0.1, 0.95, 0.8, 1]
    });

    try { io.observe(anchor); } catch(e) {}
  }

  // Init now + on tab switches + after Shiny renders
  function init(){
    resetGate();                // require a fresh user scroll before any auto-show
    setTimeout(bindObserver, 0);
  }

  if (document.readyState === 'loading') {
    document.addEventListener('DOMContentLoaded', init);
  } else {
    init();
  }
  // When Bootstrap shows any tab, re-init and re-arm the gate
  document.addEventListener('shown.bs.tab', init, true);

  if (window.Shiny) {
    $(document).on('shiny:recalculated', function(){
      // Rebind observer (don't reset the gate here to avoid mid-scroll resets)
      setTimeout(bindObserver, 0);
    });
    // Optional: allow server to force open/close
    if (Shiny.addCustomMessageHandler) {
      Shiny.addCustomMessageHandler('show_masking_explainer', function(){ show(true); });
      Shiny.addCustomMessageHandler('hide_masking_explainer', function(){ hide(); });
    }
  }
})();
")


export_capture_js <- HTML("
(function(){
  function wait(ms){ return new Promise(r => setTimeout(r, ms)); }

  // Returns the currently visible tab pane (bslib/Bootstrap)
  function getActivePane(){
    // bslib/Bootstrap tab panes usually have .tab-pane.active
    var pane = document.querySelector('.tab-pane.active');
    if (pane) return pane;

    // Fallback: sometimes bslib uses .tab-content > .active without .tab-pane
    pane = document.querySelector('.tab-content .active');
    if (pane) return pane;

    // Last resort: entire body (prevents null pointer; not ideal for WYSIWYG)
    return document.body;
  }

  async function switchToTab(tabValue){
    // Click the nav link having data-value=tabValue
    var link = document.querySelector('[data-value=\"' + tabValue + '\"]');
    if (link) {
      link.click();
      // Give Bootstrap/bslib time to switch panes & layout to settle
      await wait(600);
      // Some widgets (fonts, svg, girafe) may need an extra animation frame
      await wait(120);
    } else {
      // If we didn't find the link, at least wait a bit before capturing
      await wait(400);
    }
  }

  async function captureCurrentPane(){
    var el = getActivePane();
    if (!el) return null;

    try {
      var canvas = await html2canvas(el, {
        scale: 2,
        useCORS: true,
        backgroundColor: '#ffffff',
        windowWidth:  el.scrollWidth  || el.offsetWidth  || document.body.scrollWidth,
        windowHeight: el.scrollHeight || el.offsetHeight || document.body.scrollHeight
      });
      return canvas.toDataURL('image/png');
    } catch(e){
      return null;
    }
  }

  async function captureBoth(){
    // Remember active tab to restore later
    var activeLink = document.querySelector('.nav-link.active');
    var activeVal  = activeLink ? activeLink.getAttribute('data-value') : 'explore_tab';

    // ABOUT
    await switchToTab('about_tab');
    var about = await captureCurrentPane();

    // EXPLORE
    await switchToTab('explore_tab');
    var explore = await captureCurrentPane();

    // Switch back
    var back = document.querySelector('[data-value=\"' + activeVal + '\"]');
    if (back) back.click();

    return { about: about, explore: explore };
  }

  function attach(){
  var btns = document.querySelectorAll('#export_about, #export_explore');
  if (!btns || !btns.length) return;
  btns.forEach(function(btn){
    if (btn._bound) return;
    btn._bound = true;
    var handler = async function(e){
      e.preventDefault();
      btn.disabled = true;
      try {
        var shots = await captureBoth(); // your existing two-tab capture
        Shiny.setInputValue(
          'screenshots',
          { about: shots.about, explore: shots.explore, nonce: Math.random() },
          { priority: 'event' }
        );
        setTimeout(function(){
          btn.disabled = false;
          btn.removeEventListener('click', handler, true);
          btn.click();                 // trigger real Shiny download
          setTimeout(function(){ attach(); }, 0);
        }, 300);
      } catch(err){
        btn.disabled = false;
        btn.removeEventListener('click', handler, true);
        btn.click();
        setTimeout(function(){ attach(); }, 0);
      }
    };
    btn.addEventListener('click', handler, true);
  });
}

  if (document.readyState !== 'loading') attach();
  document.addEventListener('DOMContentLoaded', attach);
  if (window.Shiny && Shiny.addCustomMessageHandler) {
    Shiny.addCustomMessageHandler('repatch_export_btn', attach);
  }
})();
")
# ============================================================
# Hero helper
# ============================================================
hero_panel <- function(
        h1,
        lead,
        badges = NULL,
        cta = NULL,
        show_qr = FALSE,
        qr_src = NULL,      # path or data URI for the QR
        qr_href = "https://pritish-ponaka.shinyapps.io/nhparadox/",  # QR clickable
        qr_alt = "Scan to open the app",
        qr_size = 130,
        export_id = NULL
) {
    qr_block <- NULL
    
    if (!is.null(qr_src)) {
        qr_img <- tags$img(
            src   = qr_src,
            alt   = qr_alt,
            width = qr_size,
            height = qr_size,
            style = "border-radius:8px; box-shadow:0 1px 3px rgba(0,0,0,.20);"
        )
        
        qr_block <- div(
            class = "hero-right",
            
            # (1) QR code (clickable)
            if (!is.null(qr_href) && nzchar(qr_href)) {
                tags$a(
                    href   = qr_href,
                    target = "_blank",
                    rel    = "noopener",
                    qr_img
                )
            } else {
                qr_img
            },
            tags$small(
                style = "color:rgba(255,255,255,.65);font-size:.7rem; display:block; text-align:center; margin-top:4px;",
                "Scan or click"
            ),
            
            # (2) Dashboard Guide (global help)
            div(
                style = "margin-top:10px; display:flex; gap:10px; align-items:center; justify-content:center;",
                actionLink(
                    inputId = "howto_btn",
                    label   = NULL,
                    icon    = icon("question-circle"),
                    style   = "font-size:18px; color:#ffffff; opacity:.85;",
                    title   = "Dashboard Guide"
                ),
                tags$small(style = "color:rgba(255,255,255,.80);", "Dashboard Guide")
            ),
            
            # (3) Nomenclature (Definitions)
            div(
                style = "margin-top:8px; display:flex; gap:10px; align-items:center; justify-content:center;",
                actionLink(
                    inputId = "definitions_btn",
                    label   = NULL,
                    icon    = icon("book-open"),
                    style   = "font-size:18px; color:#ffffff; opacity:.85;",
                    title   = "Definitions &amp; Terminology"
                ),
                tags$small(style = "color:rgba(255,255,255,.80);", "Nomenclature")
            ),
            
            # (4) Download PDF
            div(
                style = "margin-top:10px; display:flex; justify-content:center;",
                downloadButton(
                    outputId = export_id,
                    label    = "Download PDF",
                    style    = "background:#6baed6; border:none; color:white; border-radius:6px; padding:6px 14px; font-size:.85rem;"
                )
            )
        )
    } else if (isTRUE(show_qr)) {
        # Placeholder box if no qr_src provided
        qr_block <- div(
            class = "hero-right",
            div(class = "qr-wrap", div(class = "qr-icon", "▦"), tags$p(class = "qr-label", "Scan QR")),
            tags$small(style = "color:rgba(255,255,255,.45);font-size:.7rem;", "App link")
        )
    }
    
    # Main hero layout
    div(
        class = "wrap",
        style = "padding-top:28px; padding-bottom:8px;",
        div(
            class = "hero",
            div(
                class = "hero-inner",
                div(
                    class = "hero-left",
                    div(
                        class = "hero-lockup",
                        tags$img(src = "nh.png", alt = "NH", class = "hero-logo", loading = "lazy"),
                        div(
                            class = "hero-titles",
                            tags$p(class = "hero-eyebrow", "A New Hampshire Cancer Surveillance Study by Pritish Ponaka"),
                            tags$h1(class = "hero-h1", h1)
                        )
                    ),
                    tags$p(class = "hero-sub", lead),
                    if (!is.null(badges)) div(class = "hero-badges", lapply(badges, function(b) span(class = "hero-badge", b))),
                    if (!is.null(cta)) div(class = "hero-cta", cta)
                ),
                qr_block
            )
        )
    )
}

# hint div helper (right-aligned, slow pulse)
map_hint <- function(txt) {
    div(class = "map-hint", HTML(paste0("001F4A1 ", txt)))
}

# ---------- Definitions Modal----------
definitions_modal <- modalDialog(
    easyClose = TRUE,
    fade = TRUE,
    size = "m",
    title = "Interchangeable Terminology Used Throughout This Dashboard",
    div(
        class = "prose-card",
        tags$ul(
            style = "margin:0 0 0 16px; padding:0; font-size:.95rem; color:#374151; line-height:1.55;",
            
            tags$li(
                tags$b("Incidence / Incidence Rate: "),
                "Throughout this project, these terms refer to the ",
                tags$b("age-adjusted cancer incidence rate"),
                " (cases per 100,000), using the U.S. 2000 standard population for comparability across geographies."
            ),
            
            tags$li(
                tags$b("Median Household Income: "),
                "All income values refer to ",
                tags$b("ACS median household income"),
                ", adjusted to ",
                tags$b("2022 dollars"),
                " for cross-year comparability (2013–2022)."
            ),
            
            tags$li(
                tags$b("Paradox Zone (final chart): "),
                "Counties that are ",
                tags$b("above the statewide median in both income and incidence"),
                ". Remaining in this zone after masking adjustment suggests ",
                tags$b("true burden"),
                "; moving out suggests ",
                tags$b("income-driven detection (masking)"),
                "."
            ),
            tags$li(
                tags$b("Chart/ Plot: "),
                "Throughout this dashboard, the terms “chart” and “plot” are used interchangeably. Both refer to visual displays of data—whether maps, bump charts, scatterplots, or comparative panels. While different fields sometimes distinguish between the two, in this context they share the same meaning."
            ))
    ),
    footer = tagList(
        modalButton(HTML("<span style='color:black; font-weight:600;'>Close</span>"))
    )
)

# ============================================================
# Per‑Viz Help Content (HTML for popovers, each includes a Close button)
# ============================================================

us_map_help_text <- HTML("
  <div>
    <ul style='margin:0; padding-left:16px'>
      <li><b>What it shows:</b> How state median income relates to cancer incidence.</li>
      <li><b>Filters:</b> Cancer type, Year slider, legend tile highlighting.</li>
      <li><b>How to read:</b> Upper‑right tiles = high income × high incidence (paradox region).</li>
      <li><b>Tip:</b> Hover states to see ranks and values; click legend tiles to highlight.</li>
    </ul>
    <div style='margin-top:8px; text-align:right'>
      <button type='button' class='btn btn-sm btn-secondary' data-role='popover-close'>Close</button>
    </div>
  </div>
")

bump_help_text <- HTML("
  <div>
    <ul style='margin:0; padding-left:16px'>
      <li><b>What it shows:</b> NH’s annual incidence rank among 50 states (2013–2022).</li>
      <li><b>Filters:</b> Cancer type only.</li>
      <li><b>How to read:</b> Rank 1 = highest incidence; NH is highlighted to compare.</li>
      <li><b>Tip:</b> Watch whether NH stays persistently high or moves over time.</li>
    </ul>
    <div style='margin-top:8px; text-align:right'>
      <button type='button' class='btn btn-sm btn-secondary' data-role='popover-close'>Close</button>
    </div>
  </div>
")

nh_county_map_help_text <- HTML("
  <div>
    <ul style='margin:0; padding-left:16px'>
      <li><b>What it shows:</b> NH county medians (2013–2022): income × incidence (bivariate).</li>
      <li><b>Filters:</b> Cancer type; legend tile highlighting.</li>
      <li><b>How to read:</b> Darker upper‑right tiles indicate wealthier counties with higher incidence.</li>
      <li><b>Tip:</b> Hover a county for values; compare which counties drive the paradox.</li>
    </ul>
    <div style='margin-top:8px; text-align:right'>
      <button type='button' class='btn btn-sm btn-secondary' data-role='popover-close'>Close</button>
    </div>
  </div>
")

# Final scatter (masking & movement) popover (concise + integrated)
scatter_help_text <- HTML("
  <div>
    <ul style='margin:0; padding-left:16px'>
      <li><b>What it shows:</b> County income (x) vs incidence (y); slider simulates removing income‑driven screening inflation.</li>
      <li><b>Filters:</b> Cancer type, masking slider (0–100%), view toggle (Overlay / Side‑by‑Side).</li>
      <li><b>How to read:</b> Upper‑right = paradox zone. Overlay shows movement arrows (raw → adjusted); Side‑by‑Side shows clean comparison.</li>
      <li><b>Tip (icons):</b> Red ▲ = stayed paradox (true burden likely); Blue ▲ = dropped out (masking likely); Blue ● = non‑paradox.</li>
    </ul>
    <div style='margin-top:8px; text-align:right'>
      <button type='button' class='btn btn-sm btn-secondary' data-role='popover-close'>Close</button>
    </div>
  </div>
")

# ============================================================
# UI
# ============================================================
ui <- page_navbar(
    definitions_modal,
    theme   = app_theme,
    fillable = FALSE,
    fluid    = TRUE,
    title    = "",
    shinyjs::useShinyjs(),
    
    header = tagList(
        tags$style(HTML(app_css)),
        
        # --- Wider, clean popovers just for viz help ---
        tags$style(HTML("
      .popover.viz-popover { max-width: 560px; width: 560px; }
      .popover.viz-popover .popover-body { white-space: normal; }
      .viz-help-btn i { color:#4b5563; font-size:18px; }
      .viz-help-btn:hover i { color:#1f2937; }
    ")),
        
        # --- JS: popover initializer + 'Close' button support ---
        tags$script(HTML("
      (function(){
        function initVizPopovers(scope){
          var root = scope || document;
          var triggers = [].slice.call(root.querySelectorAll('[data-bs-toggle=\"popover\"]'));
          triggers.forEach(function(el){
            if (el._popoverInited) return;
            el._popoverInited = true;
            var inst = new bootstrap.Popover(el, {
              html: true,
              sanitize: false,
              trigger: 'focus',
              placement: el.dataset.bsPlacement || 'bottom',
              container: 'body',
              customClass: el.dataset.bsCustomClass || ''
            });
            el._popover = inst;
          });
        }

        // Click on inner 'Close' button hides the popover
        document.addEventListener('click', function(e){
          var closeBtn = e.target.closest('[data-role=\"popover-close\"]');
          if(!closeBtn) return;
          var pop = closeBtn.closest('.popover');
          if(!pop) return;
          var id = pop.getAttribute('id');
          if(!id) return;
          var trigger = document.querySelector('[aria-describedby=\"' + id + '\"]');
          if(trigger && trigger._popover && trigger._popover.hide){
            trigger._popover.hide();
          }
        }, true);

        if (document.readyState !== 'loading') initVizPopovers();
        document.addEventListener('DOMContentLoaded', function(){ initVizPopovers(); });
        if (window.Shiny){
          $(document).on('shiny:value shiny:recalculated', function(){ initVizPopovers(); });
        }
      })();
    ")),
        
        # Existing scripts
        tags$script(HTML(pill_js)),
        tags$script(tab_nav_js),
        tags$script(src = "https://cdnjs.cloudflare.com/ajax/libs/html2canvas/1.4.1/html2canvas.min.js"),
        tags$script(export_capture_js)
    ),
    
    # ── Landing Tab ──────────────────────────────────────────
    nav_panel(
        title = "", value = "about_tab",
        hero_panel(
            h1     = "A New Hampshire Paradox?",
            lead   = "Exploring the unexpected relationship between income and cancer surveillance across U.S. states and NH counties.",
            badges = c("Time frame: 2013–2022", "Age-Adjusted Cancer Incidence Rates", "Median Income (Adjusted to 2022 $)"),
            cta    = tagList(
                tags$button(id = "cta_about",   class = "btn-hero-primary",   "About the Project"),
                tags$button(id = "cta_explore", class = "btn-hero-ghost", HTML("Explore the Paradox &nbsp;→"))
            ),
            qr_src  = "nhparadox_qr.png",   # file lives in /www
            qr_href = "https://pritish-ponaka.shinyapps.io/nhparadox/",
            qr_alt  = "Scan to open NH Paradox app",
            qr_size = 130,
            export_id = "export_about"
        ),# ── Project description + Research question ───────────
        div(class = "wrap",
            div(class = "section-wrap",
                tags$p(class = "section-label", ""),
                
                # Description — two cards side by side
                div(class = "prose-grid",
                    div(class = "prose-card",
                        div(class = "prose-card-h",
                            div(class = "pc-icon", "📋"),
                            "Project Description"
                        ),
                        includeMarkdown("about_project.Rmd")
                    ),
                    div(class = "prose-card",
                        div(class = "prose-card-h",
                            div(class = "pc-icon", "🔬"),
                            "Research Question"
                        ),
                        includeMarkdown("research_question.Rmd")
                    ),
                    div(
                        class = "prose-card",
                        div(
                            class = "prose-card-h",
                            div(class = "pc-icon", "🤖"),
                            "AI Use"
                        ),
                        tags$p(
                            "AI was used to help format and refine parts of the interface and documentation. ",
                            "The analysis and conclusions presented here are entirely mine.",
                            tags$br(),
                            "LLMs used: Claude Sonnet and Copilot.",
                            style = "font-size:.88rem; color:#374151; line-height:1.65; margin:0;"
                        )
                    )
                ),
                div(
                    class = "prose-card",
                    div(class = "prose-card-h", div(class = "pc-icon", "💡"), "How to Use"),
                    tags$ul(
                        style = "margin:0 0 0 16px; padding:0; line-height:1.55;",
                        tags$li("Select a cancer type at the top; all charts update together."),
                        tags$li("Each visualization has its own ❓ pop‑up next to the title with what it shows, filters, and how to read it."),
                        tags$li("Use the masking slider to test whether higher income inflates detection."),
                        tags$li("Switch between overlay or side-by-side views to compare raw and adjusted values."),
                        tags$li("Read the Paradox Insight panel for a summary of masking vs. true cancer burden.")
                    )
                ),
                # Data sources + How to use — two cards side by side
                div(class = "prose-grid",
                    div(
                        class = "prose-card",
                        div(class = "prose-card-h", div(class = "pc-icon", "🗄"), "Data Sources"),
                        tags$ul(
                            style = "margin:0 0 0 16px; padding:0; line-height:1.55;",
                            
                            # CDC WONDER — U.S. State-Level Cancer Incidence
                            tags$li(HTML(
                                "<b>CDC WONDER</b> — Used to download annual age‑adjusted cancer incidence 
      for <i>all 50 U.S. states</i> by cancer type for <b>2013–2022</b>. 
      These data provide the national baseline for evaluating New Hampshire’s position."
                            ),
                            tags$br(),
                            tags$a(href = "https://wonder.cdc.gov/", target = "_blank", rel = "noopener", "CDC WONDER")
                            ),
                            
                            tags$br(),
                            
                            # NH Official Cancer Registry — County-Level Data
                            tags$li(HTML(
                                "<b>New Hampshire State Cancer Registry</b> — Official county‑level cancer 
      incidence data for <b>2013–2022</b>, matched by cancer type. These data 
      enable county‑level paradox detection and masking‑effect analysis within NH."
                            ),
                            tags$br(),
                            tags$a(
                                href="https://www.dhhs.nh.gov/programs-services/population-health/health-statistics-information-systems/new-hampshire-cancer-registry",
                                target="_blank", rel="noopener", "NH DHHS Cancer Registry"
                            )
                            ),
                            
                            tags$br(),
                            
                            # Census ACS — Median Income
                            tags$li(HTML(
                                "<b>U.S. Census Bureau ACS (5‑Year Estimates)</b> — 
      Median household income for both <i>states</i> and <i>NH counties</i> 
      from <b>2013–2022</b>, inflation‑adjusted to 2022 dollars. These income 
      measures are used to evaluate socioeconomic patterns underlying the paradox."
                            ),
                            tags$br(),
                            tags$a(href="https://data.census.gov/", target="_blank", rel="noopener", "U.S. Census ACS")
                            ),
                            
                            tags$br(),
                            
                            # GeoJSON Boundary Files
                            tags$li(HTML(
                                "<b>Geographic Boundaries (GeoJSON)</b> — U.S. state outlines and 
      NH county outlines used for bivariate mapping and interactive 
      spatial visualizations."
                            )
                            ),
                            
                            tags$br(),
                            
                            # Derived data
                            tags$li(HTML(
                                "<b>Internal Integrated Datasets</b> — After wrangling, two final datasets 
      were created: <code>usdata</code> (state‑level cancer + income for 50 states) 
      and <code>nhdata</code> (county‑level cancer + income for NH). Both span 
      <b>2013–2022</b> and support all visualization and statistical testing in the app."
                            ))
                        )
                    )
                ),
                div(
                    class = "prose-card",
                    div(class = "prose-card-h", div(class = "pc-icon", "📈"), "Data Analysis & Methods"),
                    tags$ul(
                        style = "margin:0 0 0 16px; padding:0; line_height:1.55;",
                        
                        # --- Data Wrangling ---
                        tags$li(HTML(
                            "<b>Data Wrangling</b> — Cancer incidence and household income data 
      were collected for <b>2013–2022</b> and harmonized across sources. 
      State-level incidence from CDC WONDER was merged with median 
      household income from ACS by state-year. New Hampshire’s official 
      county-level incidence was standardized against ACS county-level 
      income, with county naming conventions cleaned to align with 
      GeoJSON boundaries. All income values were adjusted to <b>2022 
      dollars</b>. Missing or non-finite values were removed, and medians 
      were calculated across years to create stable indicators for 
      visualization and comparison."
                        )),
                        
                        tags$br(),
                        
                        # --- National & NH Visualization Methods ---
                        tags$li(HTML(
                            "<b>National &amp; NH Visualization Methods</b> — 
      Bivariate mapping was implemented using a 3×3 
      <i>income × incidence</i> grid (via biscale) to identify 
      where high income and high cancer incidence intersect. 
      State-level incidence ranks were computed annually to produce 
      <b>bump charts</b> for U.S. comparisons, highlighting New Hampshire’s 
      relative position and trend across the decade."
                        )),
                        
                        tags$br(),
                        
                        # --- Paradox Zone Classification ---
                        tags$li(HTML(
                            "<b>Paradox Zone Classification</b> — 
      The <i>paradox zone</i> was defined as counties with 
      <b>above-median income</b> and <b>above-median cancer incidence</b>. 
      This zone formed the baseline for evaluating whether NH’s elevated 
      rates reflect <i>true underlying burden</i> or an <i>income-driven 
      screening effect</i> (masking)."
                        )),
                        
                        tags$br(),
                        
                        # --- Z-Score Masking / Sensitivity Analysis ---
                        tags$li(HTML(
                            "<b>Masking Sensitivity Analysis (Z‑Score Adjustment)</b> — 
      To test whether higher-income counties show <i>detection 
      inflation</i> due to greater screening access, a proportional 
      incidence adjustment was applied: counties’ income values were 
      converted to <b>Z-scores</b>, and a slider-controlled factor 
      (0–100%) simulated the removal of hypothetical screening-driven 
      inflation. Adjusted incidence was calculated multiplicatively: 
      counties with higher income Z-scores received a larger downward 
      adjustment. Counties were then reclassified to determine whether 
      they <b>stayed</b> in or <b>moved out</b> of the paradox zone, 
      indicating <i>true burden</i> or <i>masking</i>, respectively."
                        )),
                        
                        tags$br(),
                        
                        # --- Movement Visualization ---
                        tags$li(HTML(
                            "<b>Movement &amp; Comparison Visualizations (final plot)</b> — 
      Two visualization modes were used: (1) an <b>overlay</b> view 
      with arrow movements from raw to adjusted incidence, and 
      (2) a <b>side‑by‑side</b> panel comparing raw and adjusted 
      values at a fixed slider level. Color and shape encodings 
      marked counties that remained paradox (red triangles), 
      dropped out (blue triangles), or were never paradox (blue points)."
                        )),
                        
                        tags$br(),
                        
                        # --- Interpretive Logic ---
                        tags$li(HTML(
                            "<b>Interpretive Framework</b> — 
      Results were evaluated based on the proportion of counties 
      that stayed vs. moved out of the paradox zone under adjustment. 
      Predominant movement suggests <b>masking</b>, while stability 
      under adjustment suggests <b>true burden</b>. A mixture of 
      movements indicates <b>mixed evidence</b> where both factors 
      may contribute."
                        ))
                    )
                )
            ),
            div(
                class = "prose-card",
                div(
                    class = "prose-card-h",
                    div(class = "pc-icon", "⚠️"),
                    "Methodological Assumptions"
                ),
                tags$ul(
                    style = "margin:0 0 0 16px; padding:0; font-size:.88rem; color:#374151; line-height:1.55;",
                    tags$li(
                        tags$b("Tie‑breaker for equal incidence (bump Chart: longitudinal incidence ranks): "),
                        "When two or more states have the same age‑adjusted incidence rate in a given year, a tie‑breaker was applied: the state with the lower median household income receives the better (higher) rank. This conservatively favors states where high incidence is less likely to reflect income‑driven screening access rather than underlying burden."
                    ),
                    tags$li(
                        tags$b("Income → screening → detection (masking effect): "),
                        "The masking slider models that higher income primarily raises observed incidence via increased screening/early detection rather than true disease burden."
                    ),
                    
                    tags$li(
                        tags$b("Proportional inflation via income Z‑scores: "),
                        "Income Z‑scores proxy the relative magnitude of screening‑driven inflation; the slider applies a multiplicative, monotone reduction tied to those Z‑scores."
                    ),
                    
                    tags$li(
                        tags$b("Comparability of adjusted vs. raw: "),
                        "After adjustment, the relative positions of counties/states remain interpretable in the same incidence space (i.e., the transformation preserves rank order except where masking is substantial)."
                    ),
                    
                    tags$li(
                        tags$b("Rank dynamics reflect relative risk (bump chart): "),
                        "Annual rank changes are treated as meaningful signals of movement in relative incidence (not solely noise), even though small absolute differences can flip ranks near the middle."
                    ),
                    
                    tags$li(
                        tags$b("Bivariate tiles summarize joint structure: "),
                        "A basic 3×3 grid is enough to show the big picture of how income and cancer incidence relate, without making the categories so specific that the results become noisy or misleading."
                    ),
                    
                    tags$li(
                        tags$b("Point‑in‑time interpretability: "),
                        "Map tiles, ranks, and scatter overlays are interpreted as descriptive summaries—not causal effects—under the shared-year assumption for incidence and income."
                    )
                )
            ),
            div(
                class = "prose-card",
                div(
                    class = "prose-card-h",
                    div(class = "pc-icon", "⚠️"),
                    "Methodological Limitations"
                ),
                tags$ul(
                    style = "margin:0 0 0 16px; padding:0; font-size:.88rem; color:#374151; line-height:1.55;",
                    
                    tags$li(
                        tags$b("Sensitivity, not identification: "),
                        "The masking slider is a transparent 'what‑if' (sensitivity analysis). It does not identify causal screening effects or decompose detection vs. etiology."
                    ),
                    
                    tags$li(
                        tags$b("Functional‑form risk: "),
                        "Using income Z‑scores and a proportional multiplicative reduction assumes a linear, monotone relationship between income and detection inflation; real‑world effects may be nonlinear, thresholded, or cancer‑specific."
                    ),
                    
                    tags$li(
                        tags$b("Cutpoint dependence in bivariate maps: "),
                        "3×3 classifications depend on chosen percentiles; small distributional changes or outliers near thresholds can move jurisdictions across tiles."
                    ),
                    
                    tags$li(
                        tags$b("Rank volatility and ties: "),
                        "Bump chart ranks can shift on small absolute differences, especially mid‑distribution; ties and near‑ties may exaggerate apparent movement."
                    ),
                    
                    tags$li(
                        tags$b("Aggregation trade‑offs: "),
                        "Decade medians suppress short‑term signals (guideline changes, screening shocks, registry updates) and may understate genuine short-term changes."
                    ),
                    
                    tags$li(
                        tags$b("Single-variable adjustment: "),
                        "The adjustment targets income‑mediated screening access; it does not model other pathways (e.g., occupational risk, environmental exposure, stage mix, or coding practices)."
                    )
                )
            )
        )
    ),
    
    # ── Explore Tab ──────────────────────────────────────────
    nav_panel(
        title = "Explore the Paradox",
        value = "explore_tab",
        hero_panel(
            h1     = "A New Hampshire Paradox?",
            lead   = "Exploring the unexpected relationship between income and cancer surveillance across U.S. states and NH counties.",
            badges = c("Time frame: 2013–2022", "Age-Adjusted Cancer Incidence Rates", "Median Income (Adjusted to 2022 $)"),
            cta    = tagList(
                tags$button(id = "cta_about",   class = "btn-hero-ghost",   "About the Project"),
                tags$button(id = "cta_explore", class = "btn-hero-primary", HTML("Explore the Paradox &nbsp;\u2192"))
            ),
            qr_src  = "nhparadox_qr.png",
            qr_href = "https://pritish-ponaka.shinyapps.io/nhparadox/",
            qr_alt  = "Scan to open NH Paradox app",
            qr_size = 130,
            export_id = "export_explore"
        ),
        div(
            class = "wrap",
            
            # Pill filter
            div(
                id = "pill-filter-wrap",
                class = "filter-pill",
                div(
                    class = "filter-pill-left",
                    tags$span(
                        class = "filter-icon",
                        title = "How to use: Select a cancer type (this filters the entire dashboard).",
                        "⏳"
                    ),
                    tags$span(
                        class = "filter-label",
                        HTML('<span class="filter-ribbon" aria-hidden="true"></span> Filter:')
                    ),
                    tags$span(
                        class = "filter-help",
                        "Select a cancer type (applies to entire dashboard)"
                    )
                ),
                div(
                    id = "pill-filter",
                    class = "filter-pill-right",
                    tags$button("All Cancer Types",
                                class = "pill-btn active-all",
                                `data-value` = "All Cancer Types",
                                `data-active-class` = "active-all"),
                    tags$button("Brain Cancer",
                                class = "pill-btn",
                                `data-value` = "Brain Cancer",
                                `data-active-class` = "active-brain"),
                    tags$button("Bladder Cancer",
                                class = "pill-btn",
                                `data-value` = "Bladder Cancer",
                                `data-active-class` = "active-bladder"),
                    tags$button("Breast Cancer (Female \u2013 Invasive)",
                                class = "pill-btn",
                                `data-value` = "Breast Cancer (Female - Invasive)",
                                `data-active-class` = "active-breast-inv")
                )
            ),
            
            # ── Act 1: U.S. Map ───────────────────────────────────
            tags$p("The National Picture", class = "act-title"),
            tags$p("Do wealthier states have lower cancer rates? Explore the bivariate relationship between median household income (2022 dollars) and age-adjusted cancer incidence across all 50 states.", class = "act-sub"),
            
            card(
                card_header(
                    div(
                        style = "display:flex;justify-content:space-between;align-items:center;",
                        "The Affluence Paradox: Income vs. Cancer Incidence",
                        div(
                            style = "display:flex; align-items:center; gap:10px;",
                            tags$span(
                                style = "animation:pulse 1.5s infinite; font-size:1.1rem; cursor:default;",
                                title = "Hover over states or click legend tiles for details",
                                "💡"
                            ),
                            # ❓ per‑viz popover
                            tags$button(
                                class = "btn btn-link p-0 viz-help-btn",
                                `data-bs-toggle` = "popover",
                                `data-bs-html` = "true",
                                `data-bs-placement` = "bottom",
                                `data-bs-custom-class` = "viz-popover",
                                `data-bs-trigger` = "focus",
                                `data-bs-title` = "U.S. Income × Incidence Map",
                                `data-bs-content` = us_map_help_text,
                                icon("circle-question")
                            ),
                            uiOutput("cancer_label_map")
                        )
                    )
                ),
                layout_columns(
                    col_widths = c(2,8,2), gap = "4px",
                    div(
                        style = "display:flex;flex-direction:column;align-items:center;width:100%;",
                        sliderInput("Year", "Select a Year", min=2013, max=2022, value=2013, sep="", width="90%"),
                        uiOutput("map_stat_cards")
                    ),
                    div(
                        style = "display:flex;flex-direction:column;width:100%;",
                        girafeOutput("hexbin_map", height="580px", width="100%")
                    ),
                    div(
                        style = "display:flex;flex-direction:column;justify-content:space-between;min-height:400px;height:auto;",
                        anno_box("\U0001F50E", "What do you notice about NH?",
                                 "NH ranks among the wealthiest states yet its cancer incidence is surprisingly high. All incomes are in 2022 dollars.",
                                 "#fff8e1","#ffa000"),
                        anno_box("\u2139\uFE0F", "How to read the map",
                                 "Each cell = income × incidence. Darker = higher on that axis. Click a legend tile to highlight states.",
                                 "#f0f4f8","#6baed6")
                    )
                ),
                card_footer(tags$small("Sources: NCI SEER, U.S. Census ACS 5-Year Estimates (inflation-adjusted to 2022)"))
            ),
            
            tags$hr(class = "section-divider"),
            
            # ── Act 1b: Bump Chart ────────────────────────────────
            card(
                card_header(
                    div(
                        style = "display:flex; justify-content:space-between; align-items:center;",
                        "Every Bump Up Is the Wrong Direction: NH Incidence Rankings 2013–2022",
                        div(
                            style = "display:flex; align-items:center; gap:10px;",
                            tags$span(
                                style = "animation:pulse 1.5s infinite; font-size:1.1rem; cursor:default;",
                                title = "Hover over lines or points for details",
                                "💡"
                            ),
                            # ❓ per‑viz popover
                            tags$button(
                                class = "btn btn-link p-0 viz-help-btn",
                                `data-bs-toggle` = "popover",
                                `data-bs-html` = "true",
                                `data-bs-placement` = "bottom",
                                `data-bs-custom-class` = "viz-popover",
                                `data-bs-trigger` = "focus",
                                `data-bs-title` = "NH Incidence Rank (Bump Chart)",
                                `data-bs-content` = bump_help_text,
                                icon("circle-question")
                            ),
                            uiOutput("cancer_label_bump")
                        )
                    )
                ),
                layout_columns(
                    col_widths = c(2,8,2), gap = "4px",
                    div(
                        style = "display:flex;flex-direction:column;align-items:center;width:100%;",
                        uiOutput("bump_stat_cards")
                    ),
                    div(
                        style = "display:flex;flex-direction:column;width:100%;",
                        girafeOutput("bump_chart", height="580px", width="100%")
                    ),
                    div(
                        style = "display:flex;flex-direction:column;justify-content:space-between;min-height:400px;height:auto;",
                        uiOutput("bump_anno"),
                        anno_box("\u2139\uFE0F", "How to read",
                                 "Rank 1 = highest incidence. Top 20 states by median rate shown. Lower rank number = more cases per 100k.",
                                 "#f0f4f8","#6baed6")
                    )
                ),
                card_footer(tags$small("Sources: NCI SEER, U.S. Census ACS 5-Year Estimates"))
            ),
            
            # ── Act 2: NH County Map ─────────────────────────────
            tags$hr(class = "section-divider"),
            tags$p("Inside New Hampshire", class = "act-title"),
            tags$p("Does the paradox hold at the county level? Explore whether wealthy NH counties drive high incidence and test the masking-effect hypothesis.", class = "act-sub"),
            
            card(
                card_header(
                    div(
                        style = "display:flex;justify-content:space-between;align-items:center;",
                        "Affluence Without Immunity — NH Counties: 2013-2022 Medians",
                        div(
                            style = "display:flex; align-items:center; gap:10px;",
                            tags$span(
                                style = "animation:pulse 1.5s infinite; font-size:1.1rem; cursor:default;",
                                title = "Hover over NH counties or click legend tiles for details",
                                "💡"
                            ),
                            # ❓ per‑viz popover
                            tags$button(
                                class = "btn btn-link p-0 viz-help-btn",
                                `data-bs-toggle` = "popover",
                                `data-bs-html` = "true",
                                `data-bs-placement` = "bottom",
                                `data-bs-custom-class` = "viz-popover",
                                `data-bs-trigger` = "focus",
                                `data-bs-title` = "NH Counties — Bivariate Map",
                                `data-bs-content` = nh_county_map_help_text,
                                icon("circle-question")
                            ),
                            uiOutput("cancer_label_nh")
                        )
                    )
                ),
                layout_columns(
                    col_widths = c(2,8,2), gap = "4px",
                    div(
                        style = "display:flex;flex-direction:column;align-items:center;width:100%;",
                        uiOutput("nh_map_stat_cards")
                    ),
                    div(
                        style = "display:flex;flex-direction:column;width:100%;",
                        girafeOutput("masking_map", height="580px", width="100%")
                    ),
                    div(
                        style = "display:flex;flex-direction:column;justify-content:space-between;min-height:400px;height:auto;",
                        anno_box("\U0001F50E", "Which counties drive the paradox?",
                                 "Darker counties show the highest income-driven detection inflation.",
                                 "#fff8e1","#ffa000"),
                        anno_box("\u2139\uFE0F", "How to read",
                                 "Each cell = income × incidence. Click a legend tile to highlight counties.",
                                 "#f0f4f8","#6baed6")
                    )
                ),
                card_footer(tags$small("Sources: NCI SEER, U.S. Census ACS 5-Year Estimates (inflation-adjusted to 2022)"))
            ),
            
            tags$hr(class = "section-divider"),
            
            # --- Your explainer overlay (two‑panel) kept as-is (restored) ---
            div(
                id = "explainerOverlay", class = "explainer-overlay",
                div(
                    class = "explainer-card",
                    
                    div(
                        class = "explainer-title",
                        "Now that we've identified an NH paradox, let’s explore whether it reflects true burden or income‑driven screening inflation."
                    ),
                    
                    div(
                        class = "explainer-sub", HTML(
                            "You're currently viewing the <b>Overlay</b> mode — the most intuitive way to see how screening inflation might shift counties.
               Use the slider to test different levels of possible inflation. 
               If you'd rather compare side-by-side, you can switch views at any time."
                        )
                    ),
                    
                    div(
                        class = "explainer-grid",
                        
                        # LEFT: Overlay mode explanation
                        div(
                            class = "explainer-box",
                            div(class = "explainer-h", "Overlay mode: Raw → Adjusted movement"),
                            p(
                                class = "explainer-li",
                                HTML("Each county begins at its <b>raw</b> incidence (○ gray). Moving the slider draws arrows to the <b>adjusted</b> value, simulating removal of income‑driven screening inflation.")
                            ),
                            p(
                                class = "explainer-li",
                                HTML("<span style='color:#e53935;font-weight:800'>&#9888;</span>  Red triangle = remained paradox (<b>true burden likely</b>).")
                            ),
                            p(
                                class = "explainer-li",
                                HTML("<span style='color:#1e88e5;font-weight:800'>&#9888;</span>  Blue triangle = dropped out (<b>masking likely</b>).")
                            ),
                            p(
                                class = "explainer-li",
                                HTML("<span style='color:#1e88e5;font-weight:800'>&#9679;</span>  Blue dot = non‑paradox after adjustment.")
                            )
                        ),
                        
                        # RIGHT: Side-by-Side mode explanation
                        div(
                            class = "explainer-box",
                            div(class = "explainer-h", "Side‑by‑Side mode: Raw vs Adjusted"),
                            p(
                                class = "explainer-li",
                                HTML("Left: <b>Raw incidence</b> (2013–2022 medians). Right: <b>Adjusted incidence</b> at the selected slider %.")
                            ),
                            p(
                                class = "explainer-li",
                                HTML("<span style='color:#e53935;font-weight:800'>&#9888;</span>  Red triangle = still paradox (<b>true burden likely</b>).")
                            ),
                            p(
                                class = "explainer-li",
                                HTML("<span style='color:#1e88e5;font-weight:800'>&#9679;</span>  Blue dot = not paradox (<b>masking likely</b>).")
                            )
                        )
                    ),
                    
                    div(
                        class = "explainer-actions",
                        tags$small(
                            style = "color:#6b7280; align-self:center; margin-right:auto;",
                            tagList(
                                div(icon("question-circle"), HTML("Click <b>?</b> to reopen")),
                                div(icon("circle-info"),     HTML("Click <b>i</b> for inflation details"))
                            )
                        ),
                        tags$button(id = "explainerDismiss",     class = "btn-primary-x", "Got it"),
                        tags$button(id = "explainerHideSession", class = "btn-ghost-x",   "Don't show again")
                    )
                )
            ),
            
            # Two-panel scatter
            card(
                card_header(
                    div(
                        style = "display:flex; justify-content:space-between; 
             align-items:center; flex-wrap:wrap; gap:10px;",
                        
                        "What’s behind NH’s high incidence: masking or true burden?",
                        
                        div(
                            style = "display:flex; align-items:center; gap:10px;",
                            
                            # View toggle
                            shinyWidgets::radioGroupButtons(
                                inputId = "scatter_view",
                                label = NULL,
                                choices = c(
                                    "Overlay (Combined)"      = "overlay",
                                    "Side by Side Comparison" = "side"
                                ),
                                selected = "overlay",
                                size = "sm"
                            ),
                            
                            # (A) NEW VIEW ICON -> concise popover
                            tags$button(
                                class = "btn btn-link p-0 viz-help-btn",
                                `data-bs-toggle` = "popover",
                                `data-bs-html` = "true",
                                `data-bs-placement` = "bottom",
                                `data-bs-custom-class` = "viz-popover",
                                `data-bs-trigger` = "focus",
                                `data-bs-title` = "NH Counties — Masking & Movement",
                                `data-bs-content` = scatter_help_text,
                                icon("columns")
                            ),
                            
                            # (B) RESTORED QUESTION‑MARK -> opens your two‑panel overlay
                            actionLink(
                                "open_overlay_btn",
                                label = NULL,
                                icon = icon("circle-question"),
                                style = "font-size:18px; color:#4b5563;"
                            ),
                            
                            # (C) Keep your info 'i' button (MathJax modal)
                            actionLink(
                                "nh_help_btn",
                                label = NULL,
                                icon = icon("circle-info"),
                                style = "font-size:18px; color:#4b5563;"
                            ),
                            
                            # Cancer type pill/badge
                            uiOutput("cancer_label_scatter")
                        )
                    )
                ),
                layout_columns(
                    col_widths = c(2,8,2), gap = "4px",
                    div(
                        style = "display:flex;flex-direction:column;gap:10px;",
                        anno_box("❓︎", "What is this?",
                                 HTML("This is a sensitivity test (on 2013-2022 Medians) of 10 NH conties to see whether there is a true cancer burden or income-driven detection masking"),
                                 "#f7f7f7","#9ca3af"),
                        anno_box("\U0001F9ED", "How to read",
                                 HTML("Left→right: income. Bottom→top: incidence.<br>Top-right = paradox zone."),
                                 "#fff8e1","#ffa000"),
                        uiOutput("icons_box"),
                        anno_box("!", "Caveat",
                                 "This is a transparent 'what-if', not a clinical or causal estimate.",
                                 "#f7f7f7","#9ca3af")
                    ),
                    div(
                        id = "masking_section", style = "display:flex;flex-direction:column;width:100%;",
                        girafeOutput("masking_plot", height="580px", width="100%")
                    ),
                    div(
                        style = "display:flex;flex-direction:column;gap:10px;",
                        sliderInput("mask_slider", "Income-Driven Screening Inflation (%)",
                                    min=0, max=100, value=0, step=10, post="%", width="100%"),
                        div(
                            style = "background:#fff8e1;border-left:3px solid #ffa000;border-radius:6px;padding:10px 12px;font-size:.82rem;",
                            tags$b("\U0001F52C What does this slider do?"),
                            tags$p(
                                HTML("Simulates removing the portion of cases <b>detected — not caused</b> by wealth-driven screening access. 0% = no change. 100% = full income-driven detection removed."),
                                style="margin:4px 0 0;"
                            )
                        ),
                        uiOutput("masking_conclusion")
                    )
                ),
                card_footer(tags$small("Sources: NCI SEER, U.S. Census ACS (2022 dollars). Not a clinical or causal estimate."))
            ),
            
            card(
                card_header("Paradox Insight"),
                uiOutput("insight_panel")
            ),
            
            div(class = "footer-bar",
                tags$span("A New Hampshire Paradox: Exploring the unexpected relationship between income and cancer surveillance across U.S. states and NH counties. | Author: Pritish Ponaka")
            ),
            
            # Keep overlay JS so question‑mark still opens two‑panel explainer
            tags$script(overlay_js)
        )
    )
)
# ============================================================
# Server
# ============================================================
# ============================================================
# Pre-compute once at startup (OUTSIDE server).
# This reduces the rendering time and uses cache for reduced latency.
# ============================================================
usdata_by_cancer_year <- usdata |>
    group_by(Cancer_Type, Year) |>
    group_split() |>
    setNames(sapply(usdata |> group_by(Cancer_Type, Year) |> group_keys() |>
                        apply(1, paste, collapse = "__"), identity))

nh_ranks_precomp <- usdata |>
    group_by(Cancer_Type, Year) |>
    mutate(rank = dplyr::dense_rank(desc(Age_Adjusted_Rate))) |>
    filter(State == "New Hampshire") |>
    ungroup()

nhdata_medians_precomp <- nhdata |>
    mutate(County = stringr::str_remove(County, " County$")) |>
    group_by(Cancer_Type, County) |>
    summarise(
        rate   = median(Age_Adjusted_Rate,    na.rm = TRUE),
        income = median(median_house_income,  na.rm = TRUE),
        .groups = "drop"
    )

usdata_medians_precomp <- usdata |>
    group_by(Cancer_Type, State) |>
    summarise(med_rate = median(Age_Adjusted_Rate, na.rm = TRUE), .groups = "drop")

bump_smooth_cache <- list()  # in-memory cache for spline data per cancer type

# ============================================================
# Server
# ============================================================
server <- function(input, output, session) {
    
    # ── Debounced cancer type ──────────────────────────────
    cancer_type <- reactive({
        input$cancer_type_pill %||% "All Cancer Types"
    }) |> debounce(200)
    
    # ── Shared derived reactives ───────────────────────────
    nh_ranks_r <- reactive({
        nh_ranks_precomp |> filter(Cancer_Type == cancer_type())
    }) |> bindCache(cancer_type())
    
    nhdata_medians_r <- reactive({
        nhdata_medians_precomp |> filter(Cancer_Type == cancer_type())
    }) |> bindCache(cancer_type())
    
    bi_pal_r <- reactive({
        switch(cancer_type(),
               "Breast Cancer (Female - Invasive)" = bi_pal_breast,
               "Bladder Cancer"                    = bi_pal_bladder,
               "All Cancer Types"                  = bi_pal_all,
               "Brain Cancer"                      = bi_pal_brain)
    }) |> bindCache(cancer_type())
    
    pill <- reactive({
        ct <- cancer_type()
        div(class = "result-badge",
            style = paste0("background:", nh_colors[ct], ";"), ct)
    }) |> bindCache(cancer_type())
    
    output$cancer_label_map     <- renderUI(pill())
    output$cancer_label_bump    <- renderUI(pill())
    output$cancer_label_nh      <- renderUI(pill())
    output$cancer_label_scatter <- renderUI(pill())
    
    # ── Bump annotation ────────────────────────────────────
    output$bump_anno <- renderUI({
        nh_r      <- nh_ranks_r()
        med_rank  <- round(median(nh_r$rank, na.rm = TRUE))
        direction <- if (dplyr::last(nh_r$rank) < dplyr::first(nh_r$rank)) "rising (worsening)" else "improving"
        anno_box("\U0001F50E", "How does NH trend?",
                 paste0("NH's median rank is #", med_rank, " of 50. Comapare NH to other states longitudinally"),
                 "#fff8e1", "#ffa000")
    }) |> bindCache(cancer_type())
    
    # ── Map stat cards ─────────────────────────────────────
    output$us_median <- renderText({
        req(input$Year)
        val <- usdata |>
            filter(Year == input$Year, Cancer_Type == cancer_type()) |>
            summarise(m = median(Age_Adjusted_Rate, na.rm = TRUE)) |>
            pull(m)
        paste(round(val, 1), "per 100k")
    }) |> bindCache(cancer_type(), input$Year)
    
    output$us_income <- renderText({
        yr <- input$Year
        if (is.null(yr) || !(yr %in% us_income_2022adj$Year)) return("—")
        val <- us_income_2022adj$income_2022[us_income_2022adj$Year == yr]
        scales::dollar(val, accuracy = 1)
    }) |> bindCache(input$Year)
    
    output$map_stat_cards <- renderUI({
        req(input$Year)
        nhcolor <- unname(nh_colors[cancer_type()])
        div(
            style = "display:flex;flex-direction:column;gap:12px;margin-top:12px;width:90%;",
            div(style = "background:#f0f4f8;border-radius:6px;padding:10px 12px;font-size:.78rem;color:#555;",
                HTML(fontawesome::fa("ribbon", fill = nhcolor, height = "0.9em")),
                tags$b("What is an incidence rate?"),
                tags$p("New cancer cases per 100,000 people per year, age-adjusted to the 2000 U.S. standard population.",
                       style = "margin:4px 0 0;")),
            div(style = paste0("background:", nhcolor, "15;border-radius:8px;padding:12px;border-left:3px solid ", nhcolor, ";"),
                tags$small(paste("US Median Incidence —", input$Year), style = "color:gray;"),
                div(style = "display:flex;align-items:center;gap:8px;margin:4px 0;",
                    HTML(fontawesome::fa("ribbon", fill = nhcolor, height = "1.2em")),
                    tags$b(textOutput("us_median", inline = TRUE)))),
            div(style = "background:#2C3E5015;border-radius:8px;padding:12px;border-left:3px solid #2C3E50;",
                tags$small(paste0("U.S. Median Income — ", input$Year, " (2022 $)"), style = "color:gray;"),
                div(style = "display:flex;align-items:center;gap:8px;margin:4px 0;",
                    HTML(fontawesome::fa("dollar-sign", fill = "#2C3E50", height = "1.2em")),
                    tags$b(textOutput("us_income", inline = TRUE))))
        )
    }) |> bindCache(cancer_type(), input$Year)
    
    # ── Bump stat cards ────────────────────────────────────
    output$bump_stat_cards <- renderUI({
        nhcolor  <- unname(nh_colors[cancer_type()])
        nh_r     <- nh_ranks_r()
        top5_yrs <- sum(nh_r$rank <= 5, na.rm = TRUE)
        med_rate <- round(median(nh_r$Age_Adjusted_Rate, na.rm = TRUE), 1)
        med_rank <- round(median(nh_r$rank, na.rm = TRUE))
        
        div(
            style = "display:flex; flex-direction:column; gap:12px; width:100%;",
            make_stat(
                label = "Tie‑Breaking logic",
                value = tags$div(
                    style = "line-height:1.45; font-size:0.80rem",
                    HTML("When incidence is equal, <b>lower median household income ranks higher</b>.")
                ),
                icon  = "chain-broken",  
                color = "#6b7280"          
            ),
            make_stat("NH Median Rank",           paste0("#", med_rank, " of 50"), "ribbon",     nhcolor),
            make_stat("Years NH in Top 5",        as.character(top5_yrs),          "fire",       "#e53935"),
            make_stat("NH Median Incidence Rate", paste(med_rate, "per 100k"),     "chart-line", "#2C3E50")
        )
    }) |> bindCache(cancer_type())
    
    # ── NH map stat cards ──────────────────────────────────
    output$nh_decade_income <- renderText({
        val <- usdata |>
            filter(State == "New Hampshire", Year >= 2013, Year <= 2022) |>
            summarise(val = median(median_house_income, na.rm = TRUE)) |>
            pull(val)
        if (is.na(val)) return("—")
        paste0("$", format(round(val), big.mark = ","))
    })
    
    output$nh_map_stat_cards <- renderUI({
        nhcolor   <- unname(nh_colors[cancer_type()])
        nh_sum    <- nhdata_medians_r()
        paradox_n <- sum(nh_sum$income > median(nh_sum$income, na.rm = TRUE) &
                             nh_sum$rate > median(nh_sum$rate, na.rm = TRUE), na.rm = TRUE)
        nh_r      <- nh_ranks_r()
        med_rate  <- round(median(nh_r$Age_Adjusted_Rate, na.rm = TRUE), 1)
        div(style = "display:flex;flex-direction:column;width:100%;gap:12px;padding-top:8px;",
            make_stat("Paradox Counties",         as.character(paradox_n),    "triangle-exclamation", "#e53935"),
            make_stat("NH Median Incidence Rate", paste(med_rate, "per 100k"), "ribbon",              nhcolor),
            make_stat("NH Median Income (2013–2022, 2022 $)",
                      textOutput("nh_decade_income", inline = TRUE), "dollar-sign", "#2C3E50"))
    }) |> bindCache(cancer_type())
    
    # ── Hexbin map ─────────────────────────────────────────
    output$hexbin_map <- renderGirafe({
        req(cancer_type(), input$Year)
        filtered <- usdata |> filter(Cancer_Type == cancer_type(), Year == input$Year)
        req(nrow(filtered) > 0)
        bi_pal <- bi_pal_r()
        us_hex <- my_sf |>
            left_join(filtered, by = c("google_name" = "State")) |>
            filter(!is.na(median_house_income), !is.na(Age_Adjusted_Rate)) |>
            biscale::bi_class(x = median_house_income, y = Age_Adjusted_Rate,
                              style = "quantile", dim = 3) |>
            mutate(
                rank_incidence = rank(-Age_Adjusted_Rate, ties.method = "min"),
                rank_income    = rank(-median_house_income, ties.method = "min"),
                tooltip_text   = paste0("<b>", google_name, "</b><br>Year: ", input$Year,
                                        "<br>Incidence Rank: #", rank_incidence, " of 50<br>",
                                        "Income Rank: #", rank_income, " of 50<br>",
                                        "Median Income (2022 $): $",
                                        format(median_house_income, big.mark = ",")),
                label_color = ifelse(bi_class %in% c("3-3", "2-3", "3-2"), "white", "black")
            )
        legend_data <- expand.grid(x = 1:3, y = 1:3) |>
            mutate(bi_class = paste0(x, "-", y),
                   tooltip_text = paste0("Income: ", c("Low","Mid","High")[x],
                                         " | Incidence: ", c("Low","Mid","High")[y]))
        map_plot <- ggplot(us_hex) +
            ggiraph::geom_sf_interactive(
                aes(fill = bi_class, tooltip = tooltip_text, data_id = bi_class),
                color = "black", linewidth = 0.5, show.legend = FALSE) +
            scale_fill_manual(values = bi_pal) +
            geom_sf_text(aes(label = iso3166_2, color = label_color), size = 3) +
            scale_color_identity() +
            theme_void() +
            labs(title    = paste0("Affluence Without Immunity: ", cancer_type(), " — ", input$Year),
                 subtitle = "Age-adjusted incidence per 100k vs. median household income (2022 dollars)") +
            theme(plot.title    = element_text(face = "bold", size = 15, hjust = 0.5),
                  plot.subtitle = element_text(size = 10, color = "gray65", hjust = 0.5),
                  plot.margin   = margin(0, 0, 0, 0))
        legend_plot <- ggplot(legend_data, aes(x, y)) +
            ggiraph::geom_tile_interactive(
                aes(fill = bi_class, tooltip = tooltip_text, data_id = bi_class),
                show.legend = FALSE,
                hover_css = "stroke:#111;stroke-width:3px;cursor:pointer;") +
            scale_fill_manual(values = bi_pal) +
            scale_x_continuous(breaks = c(1,3), labels = c("Low","High"),
                               name = "Median Income (2022 $)") +
            scale_y_continuous(breaks = c(1,3), labels = c("Low","High"),
                               name = "Cancer Incidence") +
            theme_void() +
            theme(legend.position = "none",
                  axis.text       = element_text(size = 7, color = "gray40"),
                  axis.title      = element_text(size = 8, color = "gray30"),
                  axis.title.y    = element_text(angle = 90),
                  plot.margin     = margin(2, 2, 2, 2))
        final_plot <- cowplot::ggdraw() +
            cowplot::draw_plot(map_plot,    0,    0,    1,   1) +
            cowplot::draw_plot(legend_plot, 0.81, 0.01, 0.2, 0.2)
        girafe(ggobj = final_plot, width_svg = 9, height_svg = 6.8,
               options = list(
                   opts_sizing(rescale = TRUE, width = 1.0),
                   opts_hover(css = ""),
                   opts_hover_inv(css = "opacity:0.4;"),
                   opts_selection(type = "single",
                                  css  = "stroke:#333;stroke-width:3px;opacity:1;"),
                   opts_selection_inv(css = "opacity:0.1;stroke:none;")))
    }) |> bindCache(cancer_type(), input$Year)
    
    # ── Bump data reactive (shared by chart + smooth) ──────
    bump_data_r <- reactive({
        ct <- cancer_type()
        
        top_states <- usdata_medians_precomp |>
            filter(Cancer_Type == ct) |>
            slice_max(med_rate, n = 20) |>
            pull(State) |>
            union("New Hampshire")
        
        usdata |>
            filter(Cancer_Type == ct, State %in% top_states) |>
            group_by(Year) |>
            # --- Break ties by income (higher income ranks higher) ---
            # Use 2022-dollar median if available; fallback to raw median if needed.
            mutate(
                .income_tiebreak = dplyr::coalesce(median_house_income, median_income)
            ) |>
            arrange(
                Year,
                dplyr::desc(Age_Adjusted_Rate),
                dplyr::desc(.income_tiebreak),
                State
            ) |>
            mutate(
                rank_incidence = dplyr::row_number(),                 # <- unique ranks 1..50
                is_nh          = as.character(State == "New Hampshire")
            ) |>
            ungroup() |>
            left_join(state_abbrev, by = c("State" = "google_name")) |>
            mutate(
                tooltip_text = paste0(
                    "<b>", State, "</b><br>Year: ", Year,
                    "<br>Rank: #", rank_incidence, " of 50<br>",
                    "Rate: ", round(Age_Adjusted_Rate, 1), " per 100k"
                )
            ) |>
            group_by(Year, rank_incidence) |>
            mutate(
                tied_label   = ifelse(dplyr::n() > 1,
                                      paste0(rank_incidence, " (", paste(iso3166_2, collapse = "/"), ")"),
                                      paste0(rank_incidence, " ", iso3166_2)),
                tied_label_r = ifelse(dplyr::n() > 1,
                                      paste0("(", paste(iso3166_2, collapse = "/"), ") ", rank_incidence),
                                      paste0(iso3166_2, " ", rank_incidence))
            ) |>
            ungroup() |>
            select(-.income_tiebreak) |>
            arrange(State, Year)
    }) |> bindCache(cancer_type())
    
    bump_smooth_r <- reactive({
        bump_data_r() |>
            group_by(State) |>
            arrange(Year) |>
            group_modify(~{
                if (nrow(.x) < 2) return(.x |> select(Year, rank_incidence, is_nh, State))
                f     <- stats::splinefun(.x$Year, .x$rank_incidence, method = "monoH.FC")
                x_seq <- seq(min(.x$Year), max(.x$Year), length.out = 80)
                tibble(Year           = x_seq,
                       rank_incidence = pmax(1, pmin(20, f(x_seq))),  # ← clamp 1–20
                       is_nh          = .x$is_nh[1],
                       State          = .x$State[1])
            }) |>
            ungroup()
    }) |> bindCache(cancer_type())
    
    # ── Bump chart ─────────────────────────────────────────
    output$bump_chart <- renderGirafe({
        ct       <- cancer_type()
        nh_color <- unname(nh_colors[ct])
        if (identical(ct, "Brain Cancer")) nh_color <- "#3f3a4a"
        bump_data        <- bump_data_r()
        bump_data_smooth <- bump_smooth_r()
        p <- ggplot(bump_data, aes(x = Year, y = rank_incidence, group = State)) +
            ggiraph::geom_path_interactive(
                data = bump_data_smooth,
                aes(color = is_nh, data_id = State, tooltip = State),
                linewidth = 1.5, alpha = 0.6) +
            ggiraph::geom_point_interactive(
                aes(color = is_nh, tooltip = tooltip_text, data_id = State), size = 4) +
            ggplot2::geom_text(
                data = filter(bump_data, Year == min(Year)),
                aes(label = tied_label, color = is_nh),
                nudge_x = -0.3, hjust = 1, size = 3.5) +
            ggplot2::geom_text(
                data = filter(bump_data, Year == max(Year)),
                aes(label = tied_label_r, color = is_nh),
                nudge_x = 0.3, hjust = 0, size = 3.5) +
            scale_color_manual(values = c("TRUE" = nh_color, "FALSE" = "gray65")) +
            scale_y_reverse(breaks = NULL, limits = c(20, 1)) +  
            coord_cartesian(ylim = c(20.3, 0.7)) +
            scale_x_continuous(breaks = 2013:2022, limits = c(2012, 2023)) +
            labs(title    = paste0(ct, " Incidence Rank Trends: 2013-2022"),
                 subtitle = "NH highlighted | Top 20 highest-incidence states (ties broken by median income) | Rank 1 = Highest"    ,
                 x = NULL, y = "Cancer Incidence Rank") +
            theme_minimal() +
            theme(legend.position = "none", panel.grid = element_blank(),
                  axis.text.x     = element_text(size = 11, color = "gray40"),
                  axis.text.y     = element_blank(), axis.ticks = element_blank(),
                  plot.title      = element_text(face = "bold", size = 15, hjust = 0.5),
                  plot.subtitle   = element_text(size = 11, color = "gray55", hjust = 0.5),
                  plot.background = element_rect(fill = "white", color = NA),
                  plot.margin     = margin(20, 80, 20, 80))
        girafe(ggobj = p, width_svg = 10, height_svg = 7.2,
               options = list(
                   opts_sizing(rescale = TRUE, width = 1.0),
                   opts_hover(css = "opacity:1; stroke-width:3px; cursor:pointer;"),
                   opts_selection(type = "single",
                                  css  = "opacity:1; stroke-width:3.5px; filter:drop-shadow(0 0 3px rgba(0,0,0,.3));"),
                   opts_selection_inv(css = "opacity:0.08; stroke-width:1px;"),
                   opts_tooltip(css = "background:#2C3E50;color:white;padding:8px;border-radius:6px;")))
    }) |> bindCache(cancer_type())
    
    # ── Masking map ────────────────────────────────────────
    output$masking_map <- renderGirafe({
        pal <- bi_pal_r()
        dat <- nhdata_medians_r()
        validate(need(nrow(dat) > 0, "No NH county data for this cancer type."))
        m_join <- nh_sf |>
            mutate(County = stringr::str_remove(County, " County$")) |>
            left_join(dat, by = "County")
        has_data <- is.finite(m_join$rate) & is.finite(m_join$income)
        m_join$bi_class <- NA_character_
        if (any(has_data)) {
            tmp_bi <- m_join[has_data, ] |>
                rename(Age_Adjusted_Rate = rate, median_house_income = income) |>
                biscale::bi_class(x = median_house_income, y = Age_Adjusted_Rate,
                                  style = "quantile", dim = 3)
            m_join$bi_class[has_data] <- tmp_bi$bi_class
        }
        m_join <- m_join |>
            mutate(
                .has = has_data,
                tooltip_text = dplyr::if_else(
                    .has,
                    paste0("<b>", County, " County</b><br>2013-2022 medians<br>",
                           "Incidence: ", round(rate, 1), " per 100k<br>",
                           "Income (2022 $): $", format(round(income), big.mark = ",")),
                    paste0("<b>", County, " County</b><br><i>No data available</i>")))
        m_with   <- m_join[m_join$.has, ]
        m_nodata <- m_join[!m_join$.has, ]
        nh_outline <- sf::st_union(sf::st_as_sf(nh_sf)) |> sf::st_as_sf()
        map_plot <- ggplot() +
            {if (nrow(m_nodata) > 0)
                ggiraph::geom_sf_interactive(data = m_nodata,
                                             aes(geometry = geometry, tooltip = tooltip_text),
                                             fill = "#eeeeee", color = "white",
                                             linewidth = 0.6, show.legend = FALSE)} +
            ggiraph::geom_sf_interactive(data = m_with,
                                         aes(geometry = geometry, fill = bi_class,
                                             tooltip = tooltip_text, data_id = bi_class),
                                         color = "white", linewidth = 0.6, show.legend = FALSE) +
            scale_fill_manual(values = pal, na.value = "#eeeeee") +
            geom_sf(data = nh_outline, fill = NA, color = "black", linewidth = 0.9) +
            theme_void() +
            labs(title    = paste0("Inside NH: ", cancer_type(), " Risk — 2013-2022 Medians"),
                 subtitle = "Age-adjusted incidence per 100k vs. median household income (2022 dollars)") +
            theme(plot.title    = element_text(face = "bold", size = 13, hjust = 0.5),
                  plot.subtitle = element_text(size = 10, color = "gray50", hjust = 0.5),
                  plot.margin   = margin(5, 5, 5, 5))
        legend_data <- expand.grid(x = 1:3, y = 1:3) |>
            mutate(bi_class = paste0(x, "-", y),
                   tooltip_text = paste0("Income: ", c("Low","Mid","High")[x],
                                         " | Incidence: ", c("Low","Mid","High")[y]))
        legend_plot <- ggplot(legend_data, aes(x, y)) +
            ggiraph::geom_tile_interactive(
                aes(fill = bi_class, tooltip = tooltip_text, data_id = bi_class),
                color = "white", linewidth = 1) +
            scale_fill_manual(values = pal) +
            scale_x_continuous(breaks = c(1,3), labels = c("Low","High"),
                               name = "Median Income (2022 $)") +
            scale_y_continuous(breaks = c(1,3), labels = c("Low","High"),
                               name = "Cancer Incidence") +
            theme_void() +
            theme(legend.position = "none",
                  axis.text    = element_text(size = 7, color = "gray40"),
                  axis.title   = element_text(size = 8, color = "gray30"),
                  axis.title.y = element_text(angle = 90),
                  plot.margin  = margin(2, 2, 2, 2))
        final_plot <- cowplot::ggdraw() +
            cowplot::draw_plot(map_plot,    0,    0,    1,    1) +
            cowplot::draw_plot(legend_plot, 0.74, 0.02, 0.25, 0.25)
        girafe(ggobj = final_plot, width_svg = 7, height_svg = 6,
               options = list(
                   opts_sizing(rescale = TRUE, width = 1.0),
                   opts_hover(css = "filter:drop-shadow(0 0 3px rgba(0,0,0,.35));stroke:#111;stroke-width:1.5px;"),
                   opts_selection(type = "single", css = "opacity:1;stroke:#111;stroke-width:2.2px;"),
                   opts_selection_inv(css = "opacity:0.18;"),
                   opts_tooltip(css = "background:white;color:#111;padding:6px 8px;border-radius:6px;border:1px solid #e5e7eb;")))
    }) |> bindCache(cancer_type())
    
    # ── Plot data reactive (shared by scatter + conclusion + insight) ──
    plot_data_r <- reactive({
        scalar <- input$mask_slider / 100
        nhdata_medians_r() |>
            filter(is.finite(rate), is.finite(income)) |>
            mutate(
                inc_z         = (income - median(income, na.rm = TRUE)) / sd(income, na.rm = TRUE),
                adjusted_rate = rate / (1 + pmax(0, inc_z) * scalar * 0.5),
                med_x         = median(income, na.rm = TRUE),
                med_y_fixed   = median(rate,   na.rm = TRUE),
                paradox_raw   = income > med_x & rate          > med_y_fixed,
                paradox_adj   = income > med_x & adjusted_rate > med_y_fixed,
                moved_out     = paradox_raw & !paradox_adj,
                stayed        = paradox_adj,
                tooltip_raw   = paste0("<b>", County, "</b><br/>Income: $",
                                       scales::comma(round(income)), "<br/>",
                                       "<b>Raw:</b> ", round(rate, 1), " per 100k"),
                tooltip_adj   = paste0("<b>", County, "</b><br/>Income: $",
                                       scales::comma(round(income)), "<br/>",
                                       "<b>Raw:</b> ", round(rate, 1), " \u2192 ",
                                       "<b>Adj:</b> ", round(adjusted_rate, 1), " per 100k",
                                       ifelse(moved_out, "<br/><i>Dropped out \u2192 masking likely</i>",
                                              ifelse(stayed, "<br/><i>Stayed \u2192 true burden likely</i>", "")))
            )
    }) |> bindCache(cancer_type(), input$mask_slider)
    
    # ── Masking scatter ────────────────────────────────────
    output$masking_plot <- renderGirafe({
        req(cancer_type(), input$mask_slider, input$scatter_view)
        plot_data      <- plot_data_r()
        scalar         <- input$mask_slider / 100
        slider_is_zero <- isTRUE(all.equal(scalar, 0))
        validate(need(nrow(plot_data) > 0, "No county data for this cancer type."))
        
        x_min  <- min(plot_data$income, na.rm = TRUE)
        x_max  <- max(plot_data$income, na.rm = TRUE)
        span_x <- max(plot_data$med_x[1] - x_min, x_max - plot_data$med_x[1])
        x_core <- c(plot_data$med_x[1] - span_x, plot_data$med_x[1] + span_x)
        x_pad  <- 0.07 * diff(x_core)
        x_lim  <- c(x_core[1] - x_pad, x_core[2] + x_pad)
        y_min_raw      <- min(plot_data$rate, na.rm = TRUE)
        y_max_raw      <- max(plot_data$rate, na.rm = TRUE)
        inc_z_max      <- max(pmax(0, plot_data$inc_z), na.rm = TRUE)
        max_effect     <- inc_z_max * 1.0 * 0.5
        y_min_worst    <- y_min_raw / (1 + max_effect)
        span_y         <- max(plot_data$med_y_fixed[1] - y_min_worst,
                              y_max_raw - plot_data$med_y_fixed[1])
        y_core <- c(plot_data$med_y_fixed[1] - span_y, plot_data$med_y_fixed[1] + span_y)
        y_pad  <- 0.08 * diff(y_core)
        y_lim  <- c(max(0, y_core[1] - y_pad), y_core[2] + y_pad)
        oob_y  <- y_lim[1] + 0.012 * diff(y_lim)
        pt_pos <- position_jitter(width = 0.005 * diff(x_lim),
                                  height = 0.010 * diff(y_lim), seed = 42)
        oob_raw_low <- plot_data |> filter(rate          < y_lim[1]) |>
            mutate(y_show = oob_y, label_val = round(rate, 1))
        oob_adj_low <- plot_data |> filter(adjusted_rate < y_lim[1]) |>
            mutate(y_show = oob_y, label_val = round(adjusted_rate, 1))
        offset_dups <- function(df, xv, yv) {
            dx <- 0.015 * diff(x_lim); dy <- 0.015 * diff(y_lim)
            df |> group_by(.data[[xv]], .data[[yv]]) |>
                mutate(.n = n(), .i = row_number()) |> ungroup() |>
                mutate(lab_x = .data[[xv]] + ifelse(.n==1, 0, dx*((.i-1)-(.n-1)/2)),
                       lab_y = .data[[yv]] + ifelse(.n==1, 0, dy*rep(c(0,1,-1,2,-2), length.out=n())))
        }
        lab_raw <- offset_dups(plot_data, "income", "rate")
        lab_adj <- offset_dups(plot_data, "income", "adjusted_rate")
        base_theme <- theme_minimal(base_family = "Source Sans Pro") +
            theme(panel.grid.minor = element_blank(),
                  panel.grid.major = element_line(color = "#eaecef"),
                  axis.title       = element_text(color = "#222"),
                  axis.text        = element_text(color = "#444"),
                  legend.position  = "none",
                  plot.margin      = margin(10, 18, 18, 18),
                  axis.title.x     = element_text(margin = margin(t = 26)))
        x_scale   <- scale_x_continuous(limits = x_lim, labels = scales::label_dollar(accuracy = 1),
                                        breaks = scales::pretty_breaks(5),
                                        expand = expansion(mult = 0), oob = scales::squish)
        y_scale   <- scale_y_continuous(limits = y_lim, labels = scales::label_number(accuracy = 0.1),
                                        breaks = scales::pretty_breaks(5),
                                        expand = expansion(mult = 0), oob = scales::squish)
        col_scale <- scale_color_manual(values = c("TRUE" = "#e53935", "FALSE" = "#1e88e5"))
        tl <- "Low Income & High Incidence"
        tr <- "High Income & High Incidence \n (PARADOX)"
        paradox_bg_layer <- annotate("rect",
                                     xmin = plot_data$med_x[1], xmax = x_lim[2],
                                     ymin = plot_data$med_y_fixed[1], ymax = y_lim[2],
                                     fill = "#F9E8EA", alpha = 0.25)
        wrap_panel <- function(p, title, subtitle) {
            cowplot::ggdraw() +
                cowplot::draw_plot(p, 0, 0, 1, 1) +
                cowplot::draw_label(tl, x=0.25, y=0.915, hjust=0.5, vjust=1,
                                    fontface="bold", color="gray35", size=11) +
                cowplot::draw_label(tr, x=0.75, y=0.925, hjust=0.5, vjust=1,
                                    fontface="bold", color="#e53935", size=11) +
                cowplot::draw_label(title, x=0.5, y=1.00, hjust=0.5, vjust=1,
                                    fontface="bold", color="#111", size=14) +
                cowplot::draw_label(subtitle, x=0.5, y=0.965, hjust=0.5, vjust=1,
                                    color="#444", size=10) +
                cowplot::draw_label("Low Income & Low Incidence", x=0.25, y=0.06,
                                    hjust=0.5, vjust=0.5, fontface="bold",
                                    color="gray35", size=11) +
                cowplot::draw_label("High Income & Low Incidence", x=0.75, y=0.06,
                                    hjust=0.5, vjust=0.5, fontface="bold",
                                    color="#1e88e5", size=11)
        }
        if (input$scatter_view == "side") {
            p_raw <- ggplot(plot_data, aes(income, rate)) +
                paradox_bg_layer +
                geom_vline(xintercept = plot_data$med_x[1], linetype="dashed", color="gray60", linewidth=0.6) +
                geom_hline(yintercept = plot_data$med_y_fixed[1], linetype="dashed", color="gray60", linewidth=0.6) +
                geom_point(aes(color = paradox_raw), size=9, alpha=0.07, position=pt_pos) +
                ggiraph::geom_point_interactive(aes(color=paradox_raw, tooltip=tooltip_raw, data_id=County),
                                                size=4.2, alpha=0.95, position=pt_pos, stroke=0.9) +
                ggrepel::geom_text_repel(data=lab_raw, aes(x=lab_x, y=lab_y, label=County),
                                         size=3, color="gray40", seed=42, max.overlaps=Inf,
                                         box.padding=0.3, point.padding=0.25, min.segment.length=0) +
                col_scale + x_scale + y_scale + base_theme +
                coord_cartesian(xlim=x_lim, ylim=y_lim, clip="off") +
                labs(x="Median Household Income (2022 $)", y="Incidence (per 100k)")
            p_adj <- ggplot(plot_data, aes(income, adjusted_rate)) +
                paradox_bg_layer +
                geom_vline(xintercept = plot_data$med_x[1], linetype="dashed", color="gray60", linewidth=0.6) +
                geom_hline(yintercept = plot_data$med_y_fixed[1], linetype="dashed", color="gray60", linewidth=0.6) +
                ggiraph::geom_point_interactive(data=filter(plot_data, !paradox_adj),
                                                aes(color=paradox_adj, tooltip=tooltip_adj, data_id=County),
                                                shape=16, size=4.2, alpha=0.95, position=pt_pos) +
                ggiraph::geom_text_interactive(data=filter(plot_data, paradox_adj),
                                               aes(label="\u26A0", color=paradox_adj,
                                                   tooltip=tooltip_adj, data_id=County),
                                               size=5.6, fontface="bold") +
                ggrepel::geom_text_repel(data=lab_adj, aes(x=lab_x, y=lab_y, label=County),
                                         size=3, color="gray40", seed=42, max.overlaps=Inf,
                                         box.padding=0.3, point.padding=0.25, min.segment.length=0) +
                col_scale + x_scale + y_scale + base_theme +
                coord_cartesian(xlim=x_lim, ylim=y_lim, clip="off") +
                labs(x="Median Household Income (2022 $)", y="Adjusted Incidence (per 100k)")
            combined <- cowplot::plot_grid(
                wrap_panel(p_raw, "What we see (NH Counties: 2013-2022 Medians)\n (Raw Incidence)", ""),
                wrap_panel(p_adj, paste0("What it might look like\n (",input$mask_slider, "% income-driven screenings removed)"),""),
                ncol=2)
        } else {
            p_overlay <- ggplot(plot_data) +
                paradox_bg_layer +
                geom_vline(xintercept=plot_data$med_x[1], linetype="dashed", color="gray60", linewidth=0.6) +
                geom_hline(yintercept=plot_data$med_y_fixed[1], linetype="dashed", color="gray60", linewidth=0.6)
            if (!slider_is_zero) {
                p_overlay <- p_overlay +
                    geom_segment(aes(x=income, xend=income, y=rate, yend=adjusted_rate),
                                 arrow=arrow(length=unit(0.14,"cm"), type="closed"),
                                 color="gray55", linewidth=0.45, alpha=0.65) +
                    ggiraph::geom_point_interactive(aes(x=income, y=rate, tooltip=tooltip_raw,
                                                        data_id=paste0(County,"_raw")),
                                                    shape=21, size=4.6, stroke=1.4,
                                                    fill="white", color="#6b7280", alpha=0.95) +
                    ggiraph::geom_point_interactive(data=filter(plot_data, !paradox_raw),
                                                    aes(x=income, y=adjusted_rate, tooltip=tooltip_adj,
                                                        data_id=paste0(County,"_adj")),
                                                    shape=16, size=4.2, alpha=0.90, color="#1e88e5") +
                    ggiraph::geom_text_interactive(data=filter(plot_data, paradox_raw & !paradox_adj),
                                                   aes(x=income, y=adjusted_rate, label="\u26A0",
                                                       tooltip=tooltip_adj, data_id=paste0(County,"_adj")),
                                                   color="#1e88e5", size=5.6, fontface="bold") +
                    ggiraph::geom_text_interactive(data=filter(plot_data, paradox_raw & paradox_adj),
                                                   aes(x=income, y=adjusted_rate, label="\u26A0",
                                                       tooltip=tooltip_adj, data_id=paste0(County,"_adj")),
                                                   color="#e53935", size=5.6, fontface="bold")
            } else {
                p_overlay <- p_overlay +
                    ggiraph::geom_text_interactive(data=filter(plot_data, paradox_raw),
                                                   aes(x=income, y=rate, label="\u26A0",
                                                       tooltip=tooltip_raw, data_id=paste0(County,"_raw")),
                                                   color="#e53935", size=5.6, fontface="bold") +
                    ggiraph::geom_point_interactive(data=filter(plot_data, !paradox_raw),
                                                    aes(x=income, y=rate, tooltip=tooltip_raw,
                                                        data_id=paste0(County,"_raw")),
                                                    shape=16, size=4.6, alpha=0.95, color="#1e88e5")
            }
            p_overlay <- p_overlay +
                ggrepel::geom_text_repel(data=lab_adj, aes(x=lab_x, y=lab_y, label=County),
                                         size=3, color="gray40", seed=42, max.overlaps=Inf,
                                         box.padding=0.3, point.padding=0.25, min.segment.length=0) +
                ggrepel::geom_text_repel(data=oob_raw_low, aes(x=income, y=y_show, label=label_val),
                                         size=2.8, color="gray30", seed=42, max.overlaps=Inf) +
                ggrepel::geom_text_repel(data=oob_adj_low, aes(x=income, y=y_show, label=label_val),
                                         size=2.8, color="gray30", seed=42, max.overlaps=Inf) +
                x_scale + y_scale + base_theme +
                coord_cartesian(xlim=x_lim, ylim=y_lim, clip="off") +
                labs(title    = "Raw vs. Screening-Adjusted Incidence — NH Counties",
                     subtitle = paste0("After removing ", input$mask_slider, "% income-driven screening inflation (2013–2022 Medians)"),
                     x = "Median Household Income (2022 $)", y = "Incidence Rate (per 100k)") +
                theme(plot.title    = element_text(size=16, face="bold", hjust=0.5),
                      plot.subtitle = element_text(size=14, face="bold", hjust=0.5))
            combined <- wrap_panel(p_overlay, "", "")
        }
        girafe(ggobj=combined, width_svg=10.5, height_svg=8,
               options=list(
                   opts_sizing(rescale=TRUE, width=1.0),
                   opts_hover(css="filter:drop-shadow(0 0 3px rgba(0,0,0,.25));cursor:pointer;"),
                   opts_selection(type="single", css="stroke:#111;stroke-width:2px;"),
                   opts_selection_inv(css="opacity:0.25;"),
                   opts_tooltip(css="background:white;color:#111;padding:8px 10px;border-radius:6px;border:1px solid #e5e7eb;font-size:13px;")))
    }) |> bindCache(cancer_type(), input$mask_slider, input$scatter_view)
    
    # ── Icons box ──────────────────────────────────────────
    output$icons_box <- renderUI({
        sv             <- input$scatter_view
        sc             <- input$mask_slider
        slider_is_zero <- isTRUE(all.equal(sc, 0))
        legend_html <- if (identical(sv, "overlay")) {
            if (slider_is_zero)
                paste0("<span style='color:#e53935'>&#9888; Red</span> = raw paradox.<br>",
                       "<span style='color:#1e88e5'>&#9679; Blue</span> = others.")
            else
                paste0("<span style='color:#6b7280'>&#9711; Gray</span> = Raw.<br>",
                       "<span style='color:#e53935'>&#9888; Red</span> = Stayed paradox.<br>",
                       "<span style='color:#1e88e5'>&#9888; Blue</span> = Dropped out.<br>",
                       "<span style='color:#1e88e5'>&#9679; Blue</span> = Non-paradox.")
        } else {
            paste0("<u>Raw</u>: <span style='color:#e53935'>&#9679; Red</span> = paradox; ",
                   "<span style='color:#1e88e5'>&#9679; Blue</span> = non-paradox.<br>",
                   "<u>Adjusted</u>: <span style='color:#e53935'>&#9888; Red</span> = paradox; ",
                   "<span style='color:#1e88e5'>&#9679; Blue</span> = non-paradox.")
        }
        anno_box("\U0001F3AF", "Icons", HTML(legend_html), "#fef3f2", "#ef4444")
    })
    
    # ── Masking conclusion ─────────────────────────────────
    output$masking_conclusion <- renderUI({
        req(cancer_type(), input$mask_slider)
        d         <- plot_data_r()
        validate(need(nrow(d) > 0, "No county data."))
        raw_cnt   <- sum(d$paradox_raw, na.rm = TRUE)
        moved_cnt <- sum(d$moved_out,   na.rm = TRUE)
        stay_cnt  <- sum(d$stayed,      na.rm = TRUE)
        paradox_df <- d[d$paradox_raw, , drop = FALSE] |>
            mutate(icon  = ifelse(stayed, "\u26A0", "\u25CF"),
                   klass = ifelse(stayed, "icon-stay", "icon-move")) |>
            arrange(desc(stayed), County)
        concl <- if (raw_cnt == 0) {
            list(title="No paradox at baseline",
                 msg="No counties in wealthy & high-incidence quadrant.",
                 accent="#16a34a", bg="#eefcf3", border="#bbf7d0", icon="\u2705")
        } else {
            share_moved <- moved_cnt / raw_cnt
            share_stay  <- stay_cnt  / raw_cnt
            if (share_moved >= 0.60)
                list(title="Masking likely",
                     msg=paste0(moved_cnt," of ",raw_cnt," moved out (",
                                scales::percent(share_moved),") at ",input$mask_slider,"%."),
                     accent="#1e88e5", bg="#eefcf3", border="#c7d2fe", icon="\U0001F535")
            else if (share_stay >= 0.60)
                list(title="True cancer burden likely",
                     msg=paste0(stay_cnt," of ",raw_cnt," stayed at ",input$mask_slider,"%."),
                     accent="#ef4444", bg="#fff5f5", border="#fecaca", icon="\U0001F534")
            else
                list(title="Mixed evidence",
                     msg=paste0(moved_cnt," moved; ",stay_cnt," stayed at ",input$mask_slider,"%."),
                     accent="#2563eb", bg="#eef2ff", border="#c7d2fe", icon="\U0001F535")
        }
        list_block <- if (raw_cnt > 0 && nrow(paradox_df) > 0) {
            lines <- vapply(seq_len(nrow(paradox_df)), function(i) {
                nm <- htmltools::htmlEscape(paradox_df$County[i])
                sprintf("<div class='county-line'><span class='county-icon %s'>%s</span>%s</div>",
                        paradox_df$klass[i], paradox_df$icon[i], nm)
            }, character(1))
            HTML(paste0("<div class='result-list'><b>Paradox counties:</b>", paste(lines, collapse=""), "</div>"))
        }
        div(class="result-card",
            style=sprintf("--accent:%s;--bg:%s;--border:%s;", concl$accent, concl$bg, concl$border),
            div(class="result-title",
                HTML(paste0(concl$icon," ",concl$title,
                            " <span class='result-badge'>",input$mask_slider,"%</span>"))),
            div(class="result-note", concl$msg),
            if (!is.null(list_block)) list_block)
    }) |> bindCache(cancer_type(), input$mask_slider)
    # ── Insight box ─────────────────────────────────────────
    output$insight_box <- renderText({
        req(cancer_type(), input$mask_slider)
        scalar <- input$mask_slider / 100
        nh_sum <- nhdata |>
            filter(Cancer_Type==cancer_type()) |>
            group_by(County) |>
            summarise(rate=median(Age_Adjusted_Rate,na.rm=TRUE),
                      income=median(median_house_income,na.rm=TRUE), .groups="drop") |>
            mutate(inc_z=( income-median(income,na.rm=TRUE))/sd(income,na.rm=TRUE),
                   adjusted_rate=rate/(1+pmax(0,inc_z)*scalar*0.5))
        
        med_x <- median(nh_sum$income,na.rm=TRUE)
        med_y <- median(nh_sum$rate,na.rm=TRUE)
        
        paradox_raw <- sum(nh_sum$income>med_x & nh_sum$rate          > med_y,na.rm=TRUE)
        paradox_adj <- sum(nh_sum$income>med_x & nh_sum$adjusted_rate > med_y,na.rm=TRUE)
        
        paste0(
            "At ", input$mask_slider, "% adjustment for ", cancer_type(), ": ",
            paradox_raw, " counties were in the paradox; ",
            paradox_adj, " remained. ",
            if (paradox_adj < paradox_raw) {
                "Some moved out — this points to masking (income-driven detection)."
            } else if (paradox_adj == paradox_raw) {
                "All remained — the pattern likely reflects true cancer burden."
            } else {
                "More counties entered the paradox after adjustment — interpret with caution."
            }
        )
    })
    observeEvent(input$howto_btn, {
        showModal(modalDialog(
            title = tagList(icon("question-circle"), " How to Use the Dashboard (Quick Guide)"),
            easyClose = TRUE, size = "m",
            footer = tagList(
                modalButton(HTML("<span style='color:black; font-weight:600;'>Close</span>"))
            ),
            tagList(
                # --- Clear callout: click the ? on each view ---
                tags$div(
                    style = "border-left:4px solid #0ea5e9; background:#e0f2fe; color:#0f172a; border-radius:6px; padding:10px 12px; margin-bottom:12px;",
                    HTML("<b>Tip:</b> Click the <b>?</b> at the top of each view to see <i>how to read it</i>, <i>which filters apply</i>, and <i>how to analyze/interpret results</i> for that visualization.")
                ),
                
                tags$ol(
                    tags$li(tagList(
                        tags$b("Select a Cancer Type — "),
                        "Use the buttons at the top; this filter applies to every visualization."
                    )),
                    
                    tags$li(tagList(
                        tags$b("U.S. Income × Incidence Map — "),
                        "Shows how state median income relates to cancer incidence. ",
                        tags$span(style = "color:#0ea5e9;", "(See the ? for filters and reading the bivariate tiles.)")
                    )),
                    
                    tags$li(tagList(
                        tags$b("NH Incidence Rank (Bump Chart) — "),
                        "Tracks New Hampshire’s annual incidence rank (2013–2022). ",
                        tags$span(style = "color:#0ea5e9;", "(See the ? for rank interpretation and ties.)")
                    )),
                    
                    tags$li(tagList(
                        tags$b("NH County Scatterplot — "),
                        "Displays county‑level income (x) vs. incidence (y). ",
                        tags$span(style = "color:#0ea5e9;", "(See the ? for paradox quadrant and icon meanings.)")
                    )),
                    
                    tags$li(tagList(
                        tags$b("Masking Slider — "),
                        "Simulates removing income‑driven screening inflation. ",
                        tags$span(style = "color:#0ea5e9;", "(See the ? for how the adjustment works.)")
                    )),
                    
                    tags$li(tagList(
                        tags$b("Compare Views — "),
                        tags$ul(
                            tags$li(tagList(tags$b("Overlay: "), "Shows movement arrows raw → adjusted (when slider > 0).")),
                            tags$li(tagList(tags$b("Side‑By‑Side: "), "Clean raw vs adjusted comparison at the selected slider level."))
                        )
                    )),
                    
                    tags$li(tagList(
                        tags$b("Insight Summary — "),
                        "Provides interpretation based on current settings."
                    )),
                    tags$li(tagList(
                        tags$b("Read the Insight Summary — "),
                        "Interpretation indicates ", tags$i("Masking likely"), ", ",
                        tags$i("True burden likely"), ", or ", tags$i("Mixed evidence"), "."
                    ))
                ),
                
                # --- Final reminder to reinforce the ? affordance ---
                tags$p(
                    HTML("Remember: each view’s <b>?</b> shows a short guide with <i>what it shows</i>, <i>filters</i>, <i>how to read</i>, and <i>analysis tips</i>."),
                    style = "margin-top:10px; color:#334155;"
                )
            )
        ))
    })
    
    # ── Help modal ──────────────────────────────────────────
    observeEvent(input$nh_help_btn, {
        showModal(modalDialog(
            title = "What’s Behind the NH Paradox?",
            easyClose = TRUE, size = "l",footer = tagList(
                modalButton(HTML("<span style='color:black; font-weight:600;'>Close</span>"))
            ),
            withMathJax(HTML("\n      <p>\n        Several NH counties appear in the <b>paradox zone</b> (high income &amp; high incidence).\n        Wealthier (higher income) counties tend to screen more, detect more, and therefore can <i>appear</i> to have higher incidence.\n        To test this, we model <b>income‑driven screening inflation</b> with an income z‑score and let you adjust its strength with a slider.\n      </p>\n\n      <h4>Formulas</h4>\n      <div style='background:#f8fafc;border:1px solid #e5e7eb;border-radius:8px;padding:12px;margin:10px 0;font-size:92%;'>\n\n        <b>Income z‑score (centered at median income)</b><br>\n        \\[\n          z_i = \\frac{\\text{Income}_i - \\operatorname{median}(\\text{Income})}{\\operatorname{sd}(\\text{Income})}\n        \\]\n\n        <b>Screening‑adjusted incidence (multiplicative; bounded)</b><br>\n        \\[\n          I^{\\text{adj}}_i\n          \\,=\\,\n          \\frac{I^{\\text{raw}}_i}{\\,1 + \\max(0,\\, z_i) \\times s \\times 0.5\\,}\n        \\]\n        where <code>s</code> is the slider (0–1).\n      </div>\n\n      <p style='margin-top:8px'>\n        <b>How it works:</b>\n      </p>\n      <ul style='margin-top:0'>\n        <li><b>Only above‑median income counties</b> (\\(z_i &gt; 0\\)) receive a downward adjustment, modeling\n            potential <b>income‑driven screening inflation</b>. At or below the median (\\(z_i \\le 0\\)), no change.</li>\n        <li>The slider <code>s</code> controls the <b>strength</b> of that inflation removal. The internal 0.5 factor\n            is a safety cap to avoid unrealistic corrections.</li>\n        <li>The adjustment is <b>proportional (multiplicative)</b>, so rates never go negative and interpret like a\n            percentage deflation of raw incidence.</li>\n      </ul>\n\n      <p style='margin-top:8px'>\n        <b>How to interpret results:</b>\n      </p>\n      <ul style='margin-top:0'>\n        <li>If a high‑income, high‑incidence county <b>stays</b> in the paradox zone after adjustment,\n            <span style='color:#e53935;font-weight:800'>&#9888;</span> <b>true burden likely</b>.</li>\n        <li>If it <b>drops out</b> of the paradox zone after adjustment,\n            <span style='color:#1e88e5;font-weight:800'>&#9888;</span> <b>masking likely</b> (inflation from screening).</li>\n      </ul>\n\n      <p style='margin-top:8px'>\n        <b>Tip:</b> Use the <b>Overlay</b> view to watch counties move from raw to adjusted with arrows as you tweak the slider.\n        Switch to <b>Side‑by‑Side</b> to directly compare raw (left) vs. adjusted (right) at a chosen slider level.\n      </p>\n    "))
        ))
        
        shinyjs::runjs("\n    if(window.MathJax && MathJax.Hub){ MathJax.Hub.Queue(['Typeset', MathJax.Hub]); }\n    if(window.MathJax && MathJax.typesetPromise){ MathJax.typesetPromise(); }\n  ")
    })
    
    observeEvent(input$open_overlay_btn, {
        shinyjs::runjs("\n      (function(){\n        var o=document.getElementById('explainerOverlay'); if(!o) return;\n        try{sessionStorage.removeItem('maskingExplainerHidden');}catch(e){}\n        o.style.display='block';\n        o.classList.remove('fade-out'); o.classList.add('fade-in');\n      })();\n    ")
    })
    # compute same status as conclusion card
    paradox_state <- reactive({
        req(cancer_type(), input$mask_slider)
        scalar <- input$mask_slider / 100
        
        d <- nhdata |>
            dplyr::filter(Cancer_Type == cancer_type(), Year >= 2013, Year <= 2022) |>
            dplyr::mutate(County = stringr::str_remove(County, " County$")) |>
            dplyr::group_by(County) |>
            dplyr::summarise(
                rate = median(Age_Adjusted_Rate, na.rm = TRUE),
                income = median(median_house_income, na.rm = TRUE),
                .groups = "drop"
            )
        
        if (nrow(d) == 0) return(list(status = "red",  title = "True burden likely"))
        
        inc_z <- (d$income - median(d$income, na.rm = TRUE)) / sd(d$income, na.rm = TRUE)
        adj   <- d$rate / (1 + pmax(0, inc_z) * scalar * 0.5)
        med_x <- median(d$income, na.rm = TRUE)
        med_y <- median(d$rate,   na.rm = TRUE)
        
        p_raw <- d$income > med_x & d$rate > med_y
        p_adj <- d$income > med_x & adj    > med_y
        
        raw_cnt   <- sum(p_raw, na.rm = TRUE)
        moved_cnt <- sum(p_raw & !p_adj, na.rm = TRUE)
        stay_cnt  <- sum(p_adj, na.rm = TRUE)
        
        if (raw_cnt == 0) return(list(status = "green", title = "No paradox at baseline"))
        
        share_moved <- moved_cnt / raw_cnt
        share_stay  <- stay_cnt  / raw_cnt
        
        if (share_moved >= 0.60) {
            list(status = "blue", title = "Masking likely")
        } else if (share_stay >= 0.60) {
            list(status = "red",  title = "True burden likely")
        } else {
            list(status = "blue", title = "Mixed evidence")
        }
    })
    
    output$insight_panel <- renderUI({
        st <- paradox_state()
        klass <- switch(
            st$status,
            red   = "theme-red",
            blue  = "theme-blue",
            green = "theme-green",
            "theme-red"
        )
        div(
            class = paste("insight-dyn", klass),
            div(class = "insight-title", st$title),
            tags$p(class = "insight-text", textOutput("insight_box"))
        )
    })
    observeEvent(input$definitions_btn, {
        showModal(definitions_modal)
    })
    # ── suspend fixes ───────────────────────────────────────
    outputOptions(output, "hexbin_map",   suspendWhenHidden=FALSE)
    outputOptions(output, "bump_chart",   suspendWhenHidden=FALSE)
    outputOptions(output, "masking_map",  suspendWhenHidden=FALSE)
    outputOptions(output, "masking_plot", suspendWhenHidden=FALSE)
    
    # ── Download handler ───────────────────────────────────────
    output$export_about <- downloadHandler(
        filename = function() sprintf("NH_Paradox_Report_%s.pdf", Sys.Date()),
        contentType = "application/pdf",   # ← Add this line
        content = function(file) {
            shots <- isolate(input$screenshots)
            if (is.null(shots)) {
                # Return a tiny one-page PDF 
                tmp <- magick::image_blank(width = 1200, height = 800, color = "white") |>
                    magick::image_annotate(
                        text  = "Preparing export… Please click Download again in 1–2 seconds.",
                        size  = 28, color = "#333333", gravity = "center"
                    )
                magick::image_write(tmp, path = file, format = "pdf")
                return(invisible())
            }
            
            imgs <- list()
            if (!is.null(shots$about) && nzchar(shots$about)) {
                raw <- base64enc::base64decode(sub("^data:image/png;base64,", "", shots$about))
                f <- tempfile(fileext = ".png"); writeBin(raw, f)
                imgs <- c(imgs, list(magick::image_read(f)))
            }
            if (!is.null(shots$explore) && nzchar(shots$explore)) {
                raw <- base64enc::base64decode(sub("^data:image/png;base64,", "", shots$explore))
                f <- tempfile(fileext = ".png"); writeBin(raw, f)
                imgs <- c(imgs, list(magick::image_read(f)))
            }
            if (length(imgs) == 0) {
                # Same graceful fallback instead of stop()
                tmp <- magick::image_blank(width = 1200, height = 800, color = "white") |>
                    magick::image_annotate(
                        text  = "No pages captured. Try clicking Download again.",
                        size  = 28, color = "#333333", gravity = "center"
                    )
                magick::image_write(tmp, path = file, format = "pdf")
                return(invisible())
            }
            
            pdf_img <- Reduce(c, imgs)           # join pages
            magick::image_write(pdf_img, path = file, format = "pdf")
        }
    )
    output$export_explore <- downloadHandler(
        filename = function() sprintf("NH_Paradox_Report_%s.pdf", Sys.Date()),
        contentType = "application/pdf",   # ← Add this line
        content = function(file) {
            shots <- isolate(input$screenshots)
            if (is.null(shots)) {
                # Return a tiny one-page PDF 
                tmp <- magick::image_blank(width = 1200, height = 800, color = "white") |>
                    magick::image_annotate(
                        text  = "Preparing export… Please click Download again in 1–2 seconds.",
                        size  = 28, color = "#333333", gravity = "center"
                    )
                magick::image_write(tmp, path = file, format = "pdf")
                return(invisible())
            }
            
            imgs <- list()
            if (!is.null(shots$about) && nzchar(shots$about)) {
                raw <- base64enc::base64decode(sub("^data:image/png;base64,", "", shots$about))
                f <- tempfile(fileext = ".png"); writeBin(raw, f)
                imgs <- c(imgs, list(magick::image_read(f)))
            }
            if (!is.null(shots$explore) && nzchar(shots$explore)) {
                raw <- base64enc::base64decode(sub("^data:image/png;base64,", "", shots$explore))
                f <- tempfile(fileext = ".png"); writeBin(raw, f)
                imgs <- c(imgs, list(magick::image_read(f)))
            }
            if (length(imgs) == 0) {
                # Same graceful fallback instead of stop()
                tmp <- magick::image_blank(width = 1200, height = 800, color = "white") |>
                    magick::image_annotate(
                        text  = "No pages captured. Try clicking Download again.",
                        size  = 28, color = "#333333", gravity = "center"
                    )
                magick::image_write(tmp, path = file, format = "pdf")
                return(invisible())
            }
            
            pdf_img <- Reduce(c, imgs)           # join pages
            magick::image_write(pdf_img, path = file, format = "pdf")
        }
    )
}

shinyApp(ui, server)