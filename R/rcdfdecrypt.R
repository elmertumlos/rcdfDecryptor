#' RCDF Decryptor RStudio Addin
#'
#' @description
#' An RStudio addin that provides a graphical user interface for decrypting
#' RCDF (encrypted R data format) files. The addin allows users to select
#' encrypted files, provide decryption keys, and export data to various formats.
#'
#' @details
#' The addin opens a Shiny gadget interface with the following features:
#' \itemize{
#'   \item File browser for selecting RCDF files and private keys
#'   \item Passphrase input with optional keyring storage
#'   \item Optional passphrase visibility toggle
#'   \item Multiple export format options: Parquet, CSV, Excel, Stata, SPSS, SQLite
#'   \item Option to load decrypted data directly into R environment
#'   \item Real-time activity log for monitoring the decryption process
#'   \item Log export / copy functionality
#'   \item Dependency status panel showing which optional packages are available
#'   \item Recent file history for quick re-use
#'   \item Data preview after successful decryption
#'   \item Elapsed time tracking during decryption
#'   \item Keyboard shortcut (Ctrl/Cmd+Enter) to trigger decryption
#' }
#'
#' @return Invisibly returns NULL. The function is called for its side effects
#'   (opening the Shiny gadget interface).
#'
#' @examples
#' \dontrun{
#' # Launch the RCDF Decryptor addin
#' rcdfdecrypt()
#' }
#'
#' @export
#' @importFrom shiny shinyApp tags HTML actionButton checkboxInput checkboxGroupInput
#'   textInput passwordInput verbatimTextOutput renderText observeEvent updateTextInput
#'   stopApp reactiveVal withProgress incProgress br strong div span reactive
#'   uiOutput renderUI downloadButton downloadHandler modalDialog showModal
#' @importFrom miniUI miniPage gadgetTitleBar miniTitleBarButton miniContentPanel
#' @importFrom rstudioapi selectFile selectDirectory
rcdfdecrypt <- function() {

  # ---- dependency check ----
  for (pkg in c("shiny", "miniUI", "rstudioapi")) {
    if (!requireNamespace(pkg, quietly = TRUE))
      stop(sprintf("Please install '%s' first.", pkg))
  }
  if (!requireNamespace("rcdf", quietly = TRUE))
    stop("Please install 'rcdf' first.")

  has_keyring  <- requireNamespace("keyring",  quietly = TRUE)
  has_askpass  <- requireNamespace("askpass",  quietly = TRUE)
  has_arrow    <- requireNamespace("arrow",    quietly = TRUE)
  has_writexl  <- requireNamespace("writexl",  quietly = TRUE)
  has_haven    <- requireNamespace("haven",    quietly = TRUE)
  has_RSQLite  <- requireNamespace("RSQLite",  quietly = TRUE)

  `%||%` <- function(x, y) if (is.null(x) || !nzchar(x)) y else x

  default_key <- Sys.getenv("RCDF_PRIVATE_KEY")
  default_lab <- Sys.getenv("RCDF_KEYRING_LABEL") %||% "rcdf-psa"

  # ---- helpers ----
  pkg_badge <- function(name, installed) {
    col <- if (installed) "#e6f4ea" else "#fff8e1"
    txt <- if (installed) "#1e6e34" else "#7c5c00"
    sym <- if (installed) "\u2713" else "\u25cb"
    sprintf(
      '<span style="display:inline-flex;align-items:center;gap:4px;
               padding:3px 9px;border-radius:12px;font-size:11px;font-weight:600;
               background:%s;color:%s;">%s %s</span>',
      col, txt, sym, name
    )
  }

  format_labels <- c(
    "Parquet"      = "parquet",
    "CSV"          = "csv",
    "Excel (xlsx)" = "xlsx",
    "Stata (dta)"  = "dta",
    "SPSS (sav)"   = "sav",
    "SQLite"       = "sqlite"
  )

  format_pkg_map <- c(
    parquet = "arrow",
    csv     = NA,
    xlsx    = "writexl",
    dta     = "haven",
    sav     = "haven",
    sqlite  = "RSQLite"
  )

  # ---- UI ----
  ui <- miniUI::miniPage(
    miniUI::gadgetTitleBar(
      title = shiny::div(
        style = "display:flex;align-items:center;gap:10px;",
        shiny::span(style = "font-size:18px;", "\U0001F513"),
        shiny::strong("RCDF Decryptor")
      ),
      right = miniUI::miniTitleBarButton("done", "Close", primary = FALSE)
    ),

    miniUI::miniContentPanel(
      padding = 0,

      shiny::tags$head(
        shiny::tags$style(shiny::HTML("
          /* ── Reset & Base ── */
          * { box-sizing: border-box; }
          body, .miniPage { background: #f4f5f7; font-family: 'Segoe UI', system-ui, -apple-system, sans-serif; color: #1a1d23; font-size: 13px; }

          /* ── Scrollable container ── */
          .scroll-wrap { height: calc(100vh - 50px); overflow-y: auto; padding: 14px 16px 20px; }

          /* ── Section cards ── */
          .card {
            background: #fff;
            border: 1px solid #e4e7ec;
            border-radius: 10px;
            margin-bottom: 12px;
            overflow: hidden;
          }
          .card-header {
            display: flex; align-items: center; gap: 8px;
            padding: 10px 14px;
            background: #fafbfc;
            border-bottom: 1px solid #e4e7ec;
            cursor: pointer;
            user-select: none;
          }
          .card-header:hover { background: #f1f3f6; }
          .card-header .card-title { font-weight: 600; font-size: 12px; letter-spacing: .04em; text-transform: uppercase; color: #52596a; flex: 1; }
          .card-header .card-icon { font-size: 15px; }
          .card-header .card-chevron { color: #9aa3b0; font-size: 12px; transition: transform .2s; }
          .card-header.open .card-chevron { transform: rotate(90deg); }
          .card-body { padding: 14px; display: none; }
          .card-body.open { display: block; }

          /* ── Tabs ── */
          .tab-bar { display: flex; border-bottom: 2px solid #e4e7ec; margin: 0 -14px 14px; padding: 0 14px; }
          .tab-btn { background: none; border: none; padding: 8px 14px 10px; font-size: 12px; font-weight: 600; color: #9aa3b0; cursor: pointer; border-bottom: 2px solid transparent; margin-bottom: -2px; transition: all .15s; }
          .tab-btn.active { color: #3b5bdb; border-bottom-color: #3b5bdb; }
          .tab-btn:hover:not(.active) { color: #52596a; }
          .tab-panel { display: none; }
          .tab-panel.active { display: block; }

          /* ── Input rows ── */
          .input-pair { display: grid; grid-template-columns: 1fr auto; gap: 8px; align-items: flex-end; margin-bottom: 10px; }
          .form-group { margin-bottom: 10px; }
          .form-label { display: block; font-size: 11px; font-weight: 600; color: #52596a; margin-bottom: 4px; letter-spacing: .03em; }

          /* ── Shiny inputs override ── */
          .form-control {
            border: 1.5px solid #d1d5db;
            border-radius: 7px;
            padding: 8px 10px;
            font-size: 12px;
            color: #1a1d23;
            background: #f9fafb;
            transition: border-color .15s, background .15s;
            width: 100%;
          }
          .form-control:focus {
            border-color: #3b5bdb;
            background: #fff;
            outline: none;
            box-shadow: 0 0 0 3px rgba(59,91,219,.12);
          }

          /* ── Password toggle wrapper ── */
          .pass-wrap { position: relative; }
          .pass-toggle {
            position: absolute; right: 8px; top: 50%; transform: translateY(-50%);
            background: none; border: none; cursor: pointer; color: #9aa3b0; padding: 2px;
            font-size: 14px; line-height: 1;
          }
          .pass-toggle:hover { color: #3b5bdb; }
          .pass-wrap .form-control { padding-right: 32px; }

          /* ── Buttons ── */
          .btn { border-radius: 7px; padding: 8px 14px; font-weight: 600; font-size: 12px; border: none; cursor: pointer; transition: all .15s; }
          .btn-outline { background: #fff; color: #52596a; border: 1.5px solid #d1d5db; }
          .btn-outline:hover { background: #f1f3f6; border-color: #b0b7c3; }
          .btn-primary { background: #3b5bdb; color: #fff; }
          .btn-primary:hover { background: #3451c7; }
          .btn-danger  { background: #e03131; color: #fff; }
          .btn-danger:hover  { background: #c92a2a; }
          .btn-decrypt {
            width: 100%; padding: 12px; font-size: 14px; font-weight: 700;
            background: linear-gradient(135deg, #2f9e44 0%, #37b24d 100%);
            color: #fff; border: none; border-radius: 9px; cursor: pointer;
            letter-spacing: .03em; margin: 4px 0 0;
            transition: opacity .15s, transform .1s;
            display: flex; align-items: center; justify-content: center; gap: 8px;
          }
          .btn-decrypt:hover:not(:disabled) { opacity: .92; transform: translateY(-1px); }
          .btn-decrypt:active { transform: translateY(0); }
          .btn-decrypt:disabled { opacity: .55; cursor: not-allowed; transform: none; }
          .btn-sm { padding: 5px 10px; font-size: 11px; }

          /* ── Checkboxes ── */
          .checkbox label { display: flex; align-items: center; gap: 6px; padding: 4px 0; cursor: pointer; font-size: 12px; }
          .checkbox label:hover { color: #3b5bdb; }
          .checkbox input[type='checkbox'] { width: 14px; height: 14px; cursor: pointer; accent-color: #3b5bdb; }

          /* ── Format grid ── */
          .format-grid { display: grid; grid-template-columns: 1fr 1fr; gap: 0; }
          .format-grid .checkbox { border: none; background: none; }
          .format-grid .checkbox label { padding: 5px 6px; border-radius: 6px; }
          .format-grid .checkbox label:hover { background: #f1f3f6; }

          /* ── Inline R env row ── */
          .env-row { display: flex; align-items: center; gap: 8px; margin-top: 4px; }
          .env-row .form-group { flex: 1; margin-bottom: 0; }

          /* ── Hint text ── */
          .hint { color: #9aa3b0; font-size: 11px; margin-top: 3px; display: flex; align-items: center; gap: 4px; }

          /* ── Recent files ── */
          .recent-list { list-style: none; margin: 0; padding: 0; }
          .recent-item { display: flex; align-items: center; gap: 6px; padding: 5px 8px; border-radius: 6px; cursor: pointer; font-size: 11px; color: #52596a; }
          .recent-item:hover { background: #f1f3f6; color: #3b5bdb; }
          .recent-item .recent-name { flex: 1; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }

          /* ── Log ── */
          .log-toolbar { display: flex; align-items: center; gap: 6px; margin-bottom: 8px; }
          .log-toolbar-title { flex: 1; font-size: 11px; font-weight: 600; color: #52596a; text-transform: uppercase; letter-spacing: .04em; }
          #log {
            background: #1a1d23;
            color: #a8c7fa;
            font-family: 'Cascadia Code', 'Fira Code', 'SF Mono', 'Consolas', monospace;
            font-size: 11.5px;
            border-radius: 8px;
            padding: 12px 14px;
            min-height: 160px;
            max-height: 220px;
            overflow-y: auto;
            white-space: pre-wrap;
            line-height: 1.65;
          }
          #log::-webkit-scrollbar { width: 6px; }
          #log::-webkit-scrollbar-track { background: transparent; }
          #log::-webkit-scrollbar-thumb { background: rgba(255,255,255,.2); border-radius: 3px; }
          #log::-webkit-scrollbar-thumb:hover { background: rgba(255,255,255,.35); }

          /* ── Status bar ── */
          .status-bar { display: flex; align-items: center; gap: 6px; padding: 6px 10px; border-radius: 7px; font-size: 11px; font-weight: 600; margin-bottom: 10px; }
          .status-idle    { background: #f1f3f6; color: #52596a; }
          .status-running { background: #e8f4ff; color: #1864ab; }
          .status-success { background: #ebfbee; color: #1e6e34; }
          .status-error   { background: #fff0f0; color: #c92a2a; }
          .status-dot { width: 7px; height: 7px; border-radius: 50%; flex-shrink: 0; }
          .dot-idle    { background: #9aa3b0; }
          .dot-running { background: #339af0; animation: pulse 1s ease-in-out infinite; }
          .dot-success { background: #37b24d; }
          .dot-error   { background: #e03131; }
          @keyframes pulse { 0%,100%{opacity:1} 50%{opacity:.4} }

          /* ── Deps badges ── */
          .deps-grid { display: flex; flex-wrap: wrap; gap: 6px; }

          /* ── Summary card ── */
          .summary-card { background: #f8fff9; border: 1px solid #b2f2bb; border-radius: 8px; padding: 10px 12px; margin-top: 8px; font-size: 11.5px; color: #1e6e34; }
          .summary-card .summary-row { display: flex; gap: 6px; margin: 2px 0; }
          .summary-card .summary-label { color: #52596a; min-width: 90px; }

          /* ── Divider ── */
          .divider { border: none; border-top: 1px solid #e4e7ec; margin: 10px 0; }

          /* ── Section label ── */
          .section-label { font-size: 11px; font-weight: 700; text-transform: uppercase; letter-spacing: .05em; color: #9aa3b0; margin: 0 0 6px; }

          /* ── Preview table ── */
          .preview-wrap { max-height: 200px; overflow: auto; margin-top: 8px; border: 1px solid #e4e7ec; border-radius: 8px; }
          .preview-table { width: 100%; border-collapse: collapse; font-size: 11px; }
          .preview-table th { position: sticky; top: 0; background: #fafbfc; border-bottom: 2px solid #e4e7ec; padding: 6px 8px; text-align: left; font-weight: 600; color: #52596a; font-size: 10px; text-transform: uppercase; letter-spacing: .03em; }
          .preview-table td { padding: 5px 8px; border-bottom: 1px solid #f1f3f6; color: #1a1d23; max-width: 180px; overflow: hidden; text-overflow: ellipsis; white-space: nowrap; }
          .preview-table tr:hover td { background: #f9fafb; }
          .preview-tab-bar { display: flex; gap: 4px; flex-wrap: wrap; margin-bottom: 6px; }
          .preview-tab { background: #f1f3f6; border: none; padding: 4px 10px; border-radius: 5px; font-size: 11px; font-weight: 600; color: #52596a; cursor: pointer; }
          .preview-tab.active { background: #3b5bdb; color: #fff; }
          .preview-tab:hover:not(.active) { background: #e4e7ec; }

          /* ── File size badge ── */
          .file-size-badge { display: inline-block; background: #f1f3f6; color: #52596a; font-size: 10px; font-weight: 600; padding: 2px 7px; border-radius: 4px; margin-left: 6px; }

          /* ── Keyboard shortcut hint ── */
          .kbd-hint { text-align: center; font-size: 10px; color: #9aa3b0; margin-top: 4px; }
          kbd { background: #f1f3f6; border: 1px solid #d1d5db; border-radius: 3px; padding: 1px 5px; font-family: inherit; font-size: 10px; }
        "))
      ),

      shiny::div(class = "scroll-wrap",

        # ── Status bar ──────────────────────────────────────────────────
        shiny::uiOutput("status_bar"),

        # ── Files card ──────────────────────────────────────────────────
        shiny::div(class = "card",
          shiny::div(id = "hdr_files", class = "card-header open",
            shiny::span(class = "card-icon", "\U0001F4C2"),
            shiny::span(class = "card-title", "Input Files"),
            shiny::span(class = "card-chevron", "\u25B6")
          ),
          shiny::div(id = "body_files", class = "card-body open",

            # RCDF file
            shiny::div(class = "input-pair",
              shiny::div(
                shiny::tags$label(class = "form-label", "RCDF Data File"),
                shiny::textInput("rcdf_path", NULL, value = "",
                                 placeholder = "No file selected\u2026")
              ),
              shiny::actionButton("browse_rcdf", "Browse", class = "btn btn-outline btn-sm")
            ),

            # Private key
            shiny::div(class = "input-pair",
              shiny::div(
                shiny::tags$label(class = "form-label", "RSA Private Key (.pem)"),
                shiny::textInput("key_path", NULL, value = default_key,
                                 placeholder = "No key selected\u2026")
              ),
              shiny::actionButton("browse_key", "Browse", class = "btn btn-outline btn-sm")
            ),

            # File info (shown after selecting RCDF)
            shiny::uiOutput("file_info_ui"),

            # Recent files
            shiny::uiOutput("recent_ui")
          )
        ),

        # ── Security card ────────────────────────────────────────────────
        shiny::div(class = "card",
          shiny::div(id = "hdr_sec", class = "card-header open",
            shiny::span(class = "card-icon", "\U0001F512"),
            shiny::span(class = "card-title", "Security"),
            shiny::span(class = "card-chevron", "\u25B6")
          ),
          shiny::div(id = "body_sec", class = "card-body open",
            shiny::tags$label(class = "form-label", "Private Key Passphrase"),
            shiny::div(class = "pass-wrap",
              shiny::passwordInput("pass", NULL, value = "",
                                   placeholder = "Leave blank if none"),
              shiny::tags$button(
                id = "toggle_pass", class = "pass-toggle",
                type = "button",
                title = "Show / hide passphrase",
                "\U0001F441"
              )
            ),
            shiny::div(class = "hint",
              if (has_keyring) "\u2705 Keyring available" else "\u26A0\uFE0F Install 'keyring' for secure storage"
            ),
            if (has_keyring) {
              shiny::checkboxInput(
                "remember",
                sprintf("Remember passphrase in keyring (%s)", default_lab),
                value = FALSE
              )
            } else {
              shiny::div(
                shiny::checkboxInput(
                  "remember",
                  sprintf("Remember passphrase in keyring (%s)", default_lab),
                  value = FALSE
                ),
                style = "opacity:0.5;pointer-events:none;"
              )
            }
          )
        ),

        # ── Output card ──────────────────────────────────────────────────
        shiny::div(class = "card",
          shiny::div(id = "hdr_out", class = "card-header open",
            shiny::span(class = "card-icon", "\U0001F4BE"),
            shiny::span(class = "card-title", "Output Options"),
            shiny::span(class = "card-chevron", "\u25B6")
          ),
          shiny::div(id = "body_out", class = "card-body open",

            # Tabs: R Environment | File Export
            shiny::div(class = "tab-bar",
              shiny::tags$button(id = "tab_r",    class = "tab-btn active",
                                 onclick = "switchTab('r')",    "R Environment"),
              shiny::tags$button(id = "tab_file", class = "tab-btn",
                                 onclick = "switchTab('file')", "File Export")
            ),

            # R Environment tab
            shiny::div(id = "panel_r", class = "tab-panel active",
              shiny::div(class = "env-row",
                shiny::checkboxInput("use_r_env", "Load into R Global Environment", value = TRUE),
                shiny::div(class = "form-group",
                  shiny::textInput("r_env_name", NULL, value = "cbmsdata",
                                   placeholder = "Object name")
                )
              ),
              shiny::div(class = "hint",
                "\u2139\uFE0F Creates a named list in .GlobalEnv"
              )
            ),

            # File Export tab
            shiny::div(id = "panel_file", class = "tab-panel",
              shiny::div(class = "input-pair",
                shiny::div(
                  shiny::tags$label(class = "form-label", "Output Folder"),
                  shiny::textInput("out_dir", NULL, value = "",
                                   placeholder = "Select output directory\u2026")
                ),
                shiny::actionButton("browse_out", "Browse", class = "btn btn-outline btn-sm")
              ),
              shiny::tags$p(class = "section-label", "Export Formats"),
              shiny::div(class = "format-grid",
                shiny::checkboxGroupInput(
                  "formats", NULL,
                  choiceNames  = unname(lapply(names(format_labels), function(n) {
                    pkg <- format_pkg_map[[format_labels[[n]]]]
                    ok  <- is.na(pkg) || requireNamespace(pkg, quietly = TRUE)
                    if (ok) {
                      shiny::span(n)
                    } else {
                      shiny::span(n, shiny::tags$sup(
                        style = "color:#e67700;font-size:9px;", " (pkg missing)"
                      ))
                    }
                  })),
                  choiceValues = unname(as.list(format_labels)),
                  selected     = character(0),
                  inline       = FALSE
                )
              )
            )
          )
        ),

        # ── Dependencies card (collapsed by default) ─────────────────────
        shiny::div(class = "card",
          shiny::div(id = "hdr_dep", class = "card-header",
            shiny::span(class = "card-icon", "\U0001F9EA"),
            shiny::span(class = "card-title", "Package Dependencies"),
            shiny::span(class = "card-chevron", "\u25B6")
          ),
          shiny::div(id = "body_dep", class = "card-body",
            shiny::div(class = "deps-grid",
              shiny::HTML(paste(
                pkg_badge("keyring",  has_keyring),
                pkg_badge("askpass",  has_askpass),
                pkg_badge("arrow",    has_arrow),
                pkg_badge("writexl",  has_writexl),
                pkg_badge("haven",    has_haven),
                pkg_badge("RSQLite",  has_RSQLite)
              ))
            ),
            shiny::div(class = "hint", style = "margin-top:8px;",
              "\u2139\uFE0F Install missing packages to enable those export formats."
            )
          )
        ),

        # ── Decrypt button ────────────────────────────────────────────────
        shiny::tags$button(
          id      = "go",
          class   = "btn-decrypt",
          onclick = "Shiny.setInputValue('go', Math.random())",
          "\U0001F513  Decrypt Now"
        ),
        shiny::div(class = "kbd-hint",
          "or press ", shiny::tags$kbd("Ctrl"), "+", shiny::tags$kbd("Enter")
        ),

        # ── Log ───────────────────────────────────────────────────────────
        shiny::br(),
        shiny::div(class = "log-toolbar",
          shiny::span(class = "log-toolbar-title", "Activity Log"),
          shiny::actionButton("clear_log", "Clear",  class = "btn btn-outline btn-sm"),
          shiny::actionButton("copy_log",  "Copy",   class = "btn btn-outline btn-sm"),
          shiny::downloadButton("dl_log",  "Export", class = "btn btn-outline btn-sm",
                                style = "padding:5px 10px;font-size:11px;font-weight:600;")
        ),
        shiny::verbatimTextOutput("log", placeholder = TRUE),

        # ── Summary (shown after success) ─────────────────────────────────
        shiny::uiOutput("summary_ui"),

        # ── Data preview (shown after success) ────────────────────────────
        shiny::uiOutput("preview_ui")

      ), # /scroll-wrap

      # ── JS for collapsible cards, tabs, pass-toggle, keyboard shortcut ─
      shiny::tags$script(shiny::HTML("
        /* Collapse cards */
        document.addEventListener('click', function(e) {
          var hdr = e.target.closest('.card-header');
          if (!hdr) return;
          hdr.classList.toggle('open');
          var body = hdr.nextElementSibling;
          if (body && body.classList.contains('card-body')) {
            body.classList.toggle('open');
          }
        });

        /* Tab switching */
        function switchTab(name) {
          document.querySelectorAll('.tab-btn').forEach(function(b) { b.classList.remove('active'); });
          document.querySelectorAll('.tab-panel').forEach(function(p) { p.classList.remove('active'); });
          document.getElementById('tab_' + name).classList.add('active');
          document.getElementById('panel_' + name).classList.add('active');
        }

        /* Passphrase visibility toggle */
        document.addEventListener('click', function(e) {
          if (e.target.id !== 'toggle_pass' && !e.target.closest('#toggle_pass')) return;
          var inp = document.getElementById('pass');
          if (!inp) return;
          inp.type = inp.type === 'password' ? 'text' : 'password';
        });

        /* Auto-scroll log to bottom */
        var logObs = new MutationObserver(function() {
          var log = document.getElementById('log');
          if (log) log.scrollTop = log.scrollHeight;
        });
        setTimeout(function() {
          var log = document.getElementById('log');
          if (log) logObs.observe(log, { childList: true, subtree: true, characterData: true });
        }, 800);

        /* Copy log to clipboard */
        Shiny.addCustomMessageHandler('copyLog', function(text) {
          if (navigator.clipboard) {
            navigator.clipboard.writeText(text).catch(function() {
              _fallbackCopy(text);
            });
          } else {
            _fallbackCopy(text);
          }
        });
        function _fallbackCopy(text) {
          var ta = document.createElement('textarea');
          ta.value = text;
          ta.style.position = 'fixed';
          ta.style.left = '-9999px';
          document.body.appendChild(ta);
          ta.select();
          try { document.execCommand('copy'); } catch(e) {}
          document.body.removeChild(ta);
        }

        /* Keyboard shortcut: Ctrl+Enter / Cmd+Enter to decrypt */
        document.addEventListener('keydown', function(e) {
          if ((e.ctrlKey || e.metaKey) && e.key === 'Enter') {
            e.preventDefault();
            Shiny.setInputValue('go', Math.random());
          }
        });

        /* Preview table tab switching */
        function switchPreviewTab(name) {
          document.querySelectorAll('.preview-tab').forEach(function(b) { b.classList.remove('active'); });
          document.querySelectorAll('.preview-panel').forEach(function(p) { p.style.display = 'none'; });
          var btn = document.querySelector('.preview-tab[data-name=\"' + name + '\"]');
          var panel = document.getElementById('preview_' + name);
          if (btn) btn.classList.add('active');
          if (panel) panel.style.display = 'block';
        }

        /* Notification handler */
        Shiny.addCustomMessageHandler('showNotification', function(msg) {
          /* Simple fallback if needed; Shiny handles this natively */
        });
      "))
    )
  )

  # ---- SERVER ----
  server <- function(input, output, session) {

    log_lines    <- shiny::reactiveVal(character(0))
    run_state    <- shiny::reactiveVal("idle")    # idle | running | success | error
    last_result  <- shiny::reactiveVal(NULL)
    recent_rcdf  <- shiny::reactiveVal(character(0))  # recent RCDF paths
    preview_data <- shiny::reactiveVal(NULL)  # decrypted data for preview

    # Timestamp log helper
    append_log <- function(...) {
      ts    <- format(Sys.time(), "%H:%M:%S")
      lines <- paste0("[", ts, "] ", paste(..., collapse = " "))
      log_lines(c(log_lines(), lines))
    }

    # ── Log output ──────────────────────────────────────────────────────
    output$log <- shiny::renderText({
      if (length(log_lines()) == 0)
        "Ready. Select your files and click \u2018Decrypt Now\u2019."
      else
        paste(log_lines(), collapse = "\n")
    })

    # ── Clear log ───────────────────────────────────────────────────────
    shiny::observeEvent(input$clear_log, {
      log_lines(character(0))
      run_state("idle")
      last_result(NULL)
      preview_data(NULL)
    })

    # ── Copy log ────────────────────────────────────────────────────────
    shiny::observeEvent(input$copy_log, {
      session$sendCustomMessage("copyLog", paste(log_lines(), collapse = "\n"))
      shiny::showNotification("Log copied to clipboard", type = "message", duration = 2)
    })

    # ── Download log ────────────────────────────────────────────────────
    output$dl_log <- shiny::downloadHandler(
      filename = function() paste0("rcdf_log_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".txt"),
      content  = function(file) {
        writeLines(log_lines(), file)
      }
    )

    # ── Status bar ──────────────────────────────────────────────────────
    output$status_bar <- shiny::renderUI({
      state <- run_state()
      cfg <- switch(state,
        idle    = list(cls = "status-idle",    dot = "dot-idle",    msg = "Ready"),
        running = list(cls = "status-running", dot = "dot-running", msg = "Decrypting\u2026"),
        success = list(cls = "status-success", dot = "dot-success", msg = "Decryption complete"),
        error   = list(cls = "status-error",   dot = "dot-error",   msg = "Decryption failed")
      )
      shiny::div(class = paste("status-bar", cfg$cls),
        shiny::span(class = paste("status-dot", cfg$dot)),
        cfg$msg
      )
    })

    # ── File info (size, modified date) ─────────────────────────────────
    output$file_info_ui <- shiny::renderUI({
      path <- trimws(input$rcdf_path %||% "")
      if (!nzchar(path) || !file.exists(path)) return(NULL)
      info <- file.info(path)
      size_mb <- round(info$size / 1024 / 1024, 2)
      mod_time <- format(info$mtime, "%Y-%m-%d %H:%M")
      shiny::div(class = "hint", style = "margin-top:-4px;margin-bottom:6px;",
        sprintf("\U0001F4C4 %s MB \u2022 Modified: %s", size_mb, mod_time)
      )
    })

    # ── Summary panel ───────────────────────────────────────────────────
    output$summary_ui <- shiny::renderUI({
      res <- last_result()
      if (is.null(res)) return(NULL)
      rows <- list(
        list(label = "Source",  val = basename(res$rcdf_path)),
        list(label = "Key",     val = basename(res$key_path)),
        list(label = "Tables",  val = as.character(res$n_tables))
      )
      if (length(res$formats) > 0)
        rows <- c(rows, list(list(label = "Formats",  val = paste(toupper(res$formats), collapse = ", "))))
      if (!is.null(res$out_dir) && nzchar(res$out_dir))
        rows <- c(rows, list(list(label = "Saved to", val = res$out_dir)))
      if (!is.null(res$r_env_name))
        rows <- c(rows, list(list(label = "R Object", val = res$r_env_name)))
      if (!is.null(res$elapsed))
        rows <- c(rows, list(list(label = "Time", val = sprintf("%.1f seconds", res$elapsed))))

      shiny::div(class = "summary-card",
        shiny::strong("\u2705 Decryption Summary"),
        shiny::br(),
        lapply(rows, function(r) {
          shiny::div(class = "summary-row",
            shiny::span(class = "summary-label", r$label),
            shiny::span(r$val)
          )
        })
      )
    })

    # ── Data preview panel ──────────────────────────────────────────────
    output$preview_ui <- shiny::renderUI({
      dat <- preview_data()
      if (is.null(dat) || length(dat) == 0) return(NULL)

      # Build tabs and table panels for each table in the decrypted data
      table_names <- names(dat)
      if (is.null(table_names)) table_names <- paste0("Table_", seq_along(dat))

      # Filter to only data.frames
      is_df <- vapply(dat, is.data.frame, logical(1))
      if (!any(is_df)) return(NULL)

      df_names <- table_names[is_df]
      df_list  <- dat[is_df]

      tab_buttons <- lapply(seq_along(df_names), function(i) {
        cls <- if (i == 1) "preview-tab active" else "preview-tab"
        shiny::tags$button(
          class = cls,
          `data-name` = df_names[i],
          onclick = sprintf("switchPreviewTab('%s')", df_names[i]),
          sprintf("%s (%d\u00D7%d)", df_names[i], nrow(df_list[[i]]), ncol(df_list[[i]]))
        )
      })

      table_panels <- lapply(seq_along(df_names), function(i) {
        df <- df_list[[i]]
        # Show first 50 rows max
        df_head <- utils::head(df, 50)
        header_row <- shiny::tags$tr(
          lapply(names(df_head), function(col) shiny::tags$th(col))
        )
        body_rows <- lapply(seq_len(nrow(df_head)), function(r) {
          shiny::tags$tr(
            lapply(seq_len(ncol(df_head)), function(c) {
              val <- as.character(df_head[r, c])
              if (is.na(val)) val <- ""
              if (nchar(val) > 60) val <- paste0(substr(val, 1, 57), "\u2026")
              shiny::tags$td(val)
            })
          )
        })
        disp <- if (i == 1) "block" else "none"
        shiny::div(
          id = paste0("preview_", df_names[i]),
          class = "preview-panel",
          style = sprintf("display:%s;", disp),
          shiny::div(class = "preview-wrap",
            shiny::tags$table(class = "preview-table",
              shiny::tags$thead(header_row),
              shiny::tags$tbody(body_rows)
            )
          ),
          if (nrow(df) > 50) {
            shiny::div(class = "hint", style = "margin-top:4px;",
              sprintf("Showing first 50 of %s rows", format(nrow(df), big.mark = ","))
            )
          }
        )
      })

      shiny::div(class = "card", style = "margin-top:12px;",
        shiny::div(id = "hdr_preview", class = "card-header open",
          shiny::span(class = "card-icon", "\U0001F50D"),
          shiny::span(class = "card-title", "Data Preview"),
          shiny::span(class = "card-chevron", "\u25B6")
        ),
        shiny::div(id = "body_preview", class = "card-body open",
          shiny::div(class = "preview-tab-bar", tab_buttons),
          table_panels
        )
      )
    })

    # ── Recent files UI ─────────────────────────────────────────────────
    output$recent_ui <- shiny::renderUI({
      recents <- recent_rcdf()
      if (length(recents) == 0) return(NULL)
      shiny::tagList(
        shiny::tags$hr(class = "divider"),
        shiny::p(class = "hint", "\U0001F55E Recent files"),
        shiny::tags$ul(class = "recent-list",
          lapply(recents, function(p) {
            # BUG FIX: Escape single quotes in paths to prevent JS injection
            escaped_path <- gsub("'", "\\'", p, fixed = TRUE)
            shiny::tags$li(class = "recent-item",
              onclick = sprintf("Shiny.setInputValue('pick_recent', '%s', {priority: 'event'})", escaped_path),
              shiny::span(class = "recent-name", basename(p)),
              shiny::span(style = "color:#9aa3b0;font-size:10px;",
                          dirname(p))
            )
          })
        )
      )
    })

    shiny::observeEvent(input$pick_recent, {
      if (!is.null(input$pick_recent) && nzchar(input$pick_recent)) {
        shiny::updateTextInput(session, "rcdf_path", value = input$pick_recent)
        append_log("\u21A9 Loaded from recent:", basename(input$pick_recent))
      }
    })

    # ── File browsers ───────────────────────────────────────────────────
    shiny::observeEvent(input$browse_rcdf, {
      path <- tryCatch(
        rstudioapi::selectFile(caption = "Choose an .rcdf file",
                               filter  = "RCDF files (*.rcdf);;All files (*.*)"),
        error = function(e) NULL
      )
      if (!is.null(path) && nzchar(path)) {
        shiny::updateTextInput(session, "rcdf_path", value = path)
        # Update recent list (keep 5)
        rec <- unique(c(path, recent_rcdf()))
        recent_rcdf(head(rec, 5))
        append_log("\u2713 RCDF file:", basename(path))
      }
    })

    shiny::observeEvent(input$browse_key, {
      path <- tryCatch(
        rstudioapi::selectFile(caption = "Choose your private key (.pem)",
                               filter  = "PEM files (*.pem);;All files (*.*)"),
        error = function(e) NULL
      )
      if (!is.null(path) && nzchar(path)) {
        shiny::updateTextInput(session, "key_path", value = path)
        append_log("\u2713 Private key:", basename(path))
      }
    })

    shiny::observeEvent(input$browse_out, {
      path <- tryCatch(
        rstudioapi::selectDirectory(caption = "Choose output folder"),
        error = function(e) NULL
      )
      if (!is.null(path) && nzchar(path)) {
        shiny::updateTextInput(session, "out_dir", value = path)
        append_log("\u2713 Output folder:", path)
      }
    })

    # ── Close ────────────────────────────────────────────────────────────
    shiny::observeEvent(input$done, { shiny::stopApp(invisible(NULL)) })

    # ── Decrypt ──────────────────────────────────────────────────────────
    shiny::observeEvent(input$go, {

      rcdf_path  <- trimws(input$rcdf_path)
      key_path   <- trimws(input$key_path)
      out_dir    <- trimws(input$out_dir)
      formats    <- input$formats
      use_r_env  <- isTRUE(input$use_r_env)
      r_env_name <- trimws(input$r_env_name)

      log_lines(character(0))
      last_result(NULL)
      preview_data(NULL)
      run_state("running")
      append_log("\U0001F680 Starting decryption\u2026")

      start_time <- proc.time()["elapsed"]

      # Normalize paths (soft)
      safe_norm <- function(p) {
        tryCatch(normalizePath(p, winslash = "/", mustWork = FALSE),
                 error = function(e) path.expand(p))
      }
      rcdf_path <- safe_norm(rcdf_path)
      key_path  <- safe_norm(key_path)
      out_dir   <- safe_norm(out_dir)

      # ---- Validation ----
      fail <- function(msg) {
        append_log(msg)
        run_state("error")
      }

      if (!nzchar(rcdf_path) || !file.exists(rcdf_path))
        return(fail("\u274C RCDF file not found. Please browse and select a valid file."))
      if (!nzchar(key_path) || !file.exists(key_path))
        return(fail("\u274C Private key file not found. Please browse and select a .pem file."))
      if (!use_r_env && length(formats) == 0)
        return(fail("\u274C Please choose at least one output option (R Environment or a file format)."))
      if (length(formats) > 0 && (!nzchar(out_dir) || !dir.exists(out_dir)))
        return(fail("\u274C Output folder not found. Please select a valid directory."))
      if (use_r_env && !nzchar(r_env_name))
        return(fail("\u274C Please specify an R environment object name."))
      # BUG FIX: Original used `!make.names(r_env_name) == r_env_name`
      # which has operator precedence issue: `!` binds tighter than `==`
      # so it evaluates as `(!make.names(r_env_name)) == r_env_name`
      # which always coerces to a string comparison against FALSE.
      # Fixed to use `!=` or proper parenthesization.
      if (use_r_env && make.names(r_env_name) != r_env_name)
        return(fail(sprintf("\u274C '%s' is not a valid R object name.", r_env_name)))

      # Check format packages
      for (fmt in formats) {
        pkg <- format_pkg_map[[fmt]]
        if (!is.na(pkg) && !requireNamespace(pkg, quietly = TRUE))
          return(fail(sprintf("\u274C Package '%s' is required for %s export. Please install it first.", pkg, toupper(fmt))))
      }

      append_log("\u2713 Validation passed")

      # ---- Passphrase ----
      passphrase <- NULL
      if (has_keyring) {
        passphrase <- tryCatch(
          keyring::key_get(default_lab, username = basename(key_path)),
          error = function(e) NULL
        )
        if (!is.null(passphrase)) append_log("\u2713 Retrieved passphrase from keyring")
      }
      if (is.null(passphrase)) {
        passphrase <- input$pass
        if (!nzchar(passphrase) && has_askpass)
          passphrase <- askpass::askpass("Enter private key passphrase (blank if none):")
        if (!nzchar(passphrase)) passphrase <- NULL
        if (!is.null(passphrase) && isTRUE(input$remember) && has_keyring) {
          tryCatch({
            keyring::key_set_with_value(default_lab, username = basename(key_path), password = passphrase)
            append_log("\u2713 Passphrase stored in keyring")
          },
            error = function(e) append_log("\u26A0\uFE0F Could not store passphrase in keyring:", conditionMessage(e))
          )
        }
      }

      # ---- Core work ----
      tryCatch({
        shiny::withProgress(message = "Decrypting RCDF\u2026", value = 0, {

          shiny::incProgress(0.15, detail = "Reading encrypted data")
          append_log("\U0001F4D6 Reading RCDF file\u2026")

          dat <- rcdf::read_rcdf(
            path            = rcdf_path,
            decryption_key  = key_path,
            password        = passphrase,
            ignore_duplicates = TRUE,
            return_meta     = TRUE
          )
          n_tables <- length(dat)
          append_log(sprintf("\u2713 Decrypted successfully \u2014 %d table(s) found", n_tables))

          # Store for preview
          preview_data(dat)

          # File export
          if (length(formats) > 0) {
            shiny::incProgress(0.55, detail = "Exporting files")
            append_log("\U0001F4BE Writing output files\u2026")
            rcdf::write_rcdf_as(data = dat, path = out_dir, formats = formats)
            append_log("\u2713 Files saved to:", out_dir)
            for (fmt in formats)
              append_log("   \u2192", toupper(fmt))
          }

          # R environment
          if (use_r_env) {
            shiny::incProgress(0.85, detail = "Assigning to Global Environment")
            assign(r_env_name, dat, envir = .GlobalEnv)
            append_log(sprintf("\u2713 Assigned to .GlobalEnv as '%s'  (%d tables)", r_env_name, n_tables))
          }

          shiny::incProgress(1, detail = "Done!")
        })

        elapsed <- as.numeric(proc.time()["elapsed"] - start_time)

        append_log(strrep("\u2500", 44))
        append_log(sprintf("\u2705 DECRYPTION COMPLETE (%.1fs)", elapsed))
        append_log(strrep("\u2500", 44))

        run_state("success")
        last_result(list(
          rcdf_path  = rcdf_path,
          key_path   = key_path,
          n_tables   = n_tables,
          formats    = formats,
          out_dir    = if (length(formats) > 0) out_dir else NULL,
          r_env_name = if (use_r_env) r_env_name else NULL,
          elapsed    = elapsed
        ))

        # Add to recents if not already there
        rec <- unique(c(rcdf_path, recent_rcdf()))
        recent_rcdf(head(rec, 5))

      }, error = function(e) {
        append_log(strrep("\u2500", 44))
        append_log("\u274C DECRYPTION FAILED")
        append_log(strrep("\u2500", 44))
        append_log("Error:", conditionMessage(e))
        run_state("error")
      })
    })
  }

  shiny::shinyApp(ui, server)
}
