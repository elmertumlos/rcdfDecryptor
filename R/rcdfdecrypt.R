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
#'   \item Multiple export format options: Parquet, CSV, Excel, Stata, SPSS, SQLite
#'   \item Option to load decrypted data directly into R environment
#'   \item Real-time activity log for monitoring the decryption process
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
#'   stopApp reactiveVal withProgress incProgress br strong div span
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

  has_keyring <- requireNamespace("keyring", quietly = TRUE)
  has_askpass <- requireNamespace("askpass", quietly = TRUE)
  `%||%` <- function(x, y) if (is.null(x) || !nzchar(x)) y else x

  default_key <- Sys.getenv("RCDF_PRIVATE_KEY")
  default_lab <- Sys.getenv("RCDF_KEYRING_LABEL") %||% "rcdf-psa"

  # ---- UI ----
  ui <- miniUI::miniPage(
    miniUI::gadgetTitleBar("RCDF Decryptor", right = miniUI::miniTitleBarButton("done", "Close", primary = FALSE)),
    miniUI::miniContentPanel(
      padding = 15,
      shiny::tags$head(
        shiny::tags$style(HTML("
          /* Global Styles */
          body, .miniPage {
            background: linear-gradient(135deg, #f5f7fa 0%, #c3cfe2 100%);
            font-family: -apple-system, BlinkMacSystemFont, 'Segoe UI', 'Roboto', 'Oxygen', 'Ubuntu', sans-serif;
            color: #2c3e50;
            font-size: 14px;
          }
          
          .gadget-title-bar {
            background: linear-gradient(135deg, #667eea 0%, #764ba2 100%);
            color: white !important;
            border: none;
            box-shadow: 0 4px 6px rgba(0,0,0,0.1);
          }
          
          /* Section Cards */
          .section-card {
            background: white;
            border-radius: 12px;
            padding: 20px;
            margin-bottom: 16px;
            box-shadow: 0 2px 8px rgba(0,0,0,0.08);
            transition: all 0.3s ease;
          }
          
          .section-card:hover {
            box-shadow: 0 4px 12px rgba(0,0,0,0.12);
            transform: translateY(-2px);
          }
          
          /* Section Headers */
          .section-header {
            display: flex;
            align-items: center;
            margin-bottom: 16px;
            padding-bottom: 12px;
            border-bottom: 2px solid #e8eaf0;
          }
          
          .section-icon {
            font-size: 20px;
            margin-right: 10px;
          }
          
          .section-title {
            font-size: 16px;
            font-weight: 600;
            color: #667eea;
            margin: 0;
          }
          
          /* Input Rows */
          .input-row {
            display: grid;
            grid-template-columns: 1fr auto;
            gap: 10px;
            align-items: end;
            margin-bottom: 12px;
          }
          
          .form-group {
            margin-bottom: 16px;
          }
          
          /* Input Fields */
          .form-control {
            border: 2px solid #e8eaf0;
            border-radius: 8px;
            padding: 10px 12px;
            font-size: 13px;
            transition: all 0.2s ease;
            background-color: #f8f9fa;
          }
          
          .form-control:focus {
            border-color: #667eea;
            background-color: white;
            box-shadow: 0 0 0 3px rgba(102, 126, 234, 0.1);
            outline: none;
          }
          
          /* Buttons */
          .btn {
            border-radius: 8px;
            padding: 10px 18px;
            font-weight: 600;
            font-size: 13px;
            border: none;
            cursor: pointer;
            transition: all 0.2s ease;
            box-shadow: 0 2px 4px rgba(0,0,0,0.1);
          }
          
          .btn-primary {
            background: linear-gradient(135deg, #667eea 0%, #764ba2 100%);
            color: white !important;
          }
          
          .btn-primary:hover {
            transform: translateY(-2px);
            box-shadow: 0 4px 8px rgba(102, 126, 234, 0.3);
          }
          
          .btn-primary:active {
            transform: translateY(0);
          }
          
          .btn-secondary {
            background-color: #6c757d;
            color: white !important;
          }
          
          .btn-secondary:hover {
            background-color: #5a6268;
            transform: translateY(-1px);
          }
          
          .btn-decrypt {
            width: 100%;
            padding: 14px;
            font-size: 15px;
            margin-top: 8px;
            background: linear-gradient(135deg, #11998e 0%, #38ef7d 100%);
            position: relative;
            overflow: hidden;
          }
          
          .btn-decrypt:hover {
            transform: translateY(-2px);
            box-shadow: 0 6px 12px rgba(17, 153, 142, 0.3);
          }
          
          .btn-decrypt::before {
            content: '';
            position: absolute;
            top: 0;
            left: -100%;
            width: 100%;
            height: 100%;
            background: rgba(255,255,255,0.2);
            transition: left 0.5s ease;
          }
          
          .btn-decrypt:hover::before {
            left: 100%;
          }
          
          /* Help Text */
          .help-text {
            color: #6c757d;
            font-size: 12px;
            margin-top: 4px;
            display: flex;
            align-items: center;
          }
          
          .help-icon {
            margin-right: 4px;
            color: #667eea;
          }
          
          /* Checkbox Group */
          .checkbox {
            margin: 8px 0;
          }
          
          .checkbox label {
            display: flex;
            align-items: center;
            padding: 8px 12px;
            border-radius: 6px;
            transition: background-color 0.2s ease;
            cursor: pointer;
          }
          
          .checkbox label:hover {
            background-color: #f8f9fa;
          }
          
          .checkbox input[type='checkbox'] {
            margin-right: 8px;
            cursor: pointer;
          }
          
          /* R Environment Custom Name */
          .r-env-container {
            display: flex;
            align-items: center;
            gap: 10px;
            margin: 12px 0;
            padding: 12px;
            background-color: #f8f9fa;
            border-radius: 8px;
            border: 2px solid #e8eaf0;
          }
          
          .r-env-input {
            flex: 1;
            max-width: 200px;
          }
          
          .r-env-input .form-control {
            padding: 8px 10px;
            font-size: 13px;
          }
          
          /* Log Output */
          #log {
            background: linear-gradient(135deg, #1e3c72 0%, #2a5298 100%);
            color: #00ff00;
            font-family: 'SF Mono', 'Monaco', 'Consolas', 'Courier New', monospace;
            font-size: 12px;
            border: none;
            border-radius: 12px;
            padding: 16px;
            height: 200px;
            overflow-y: auto;
            white-space: pre-wrap;
            box-shadow: inset 0 2px 8px rgba(0,0,0,0.3);
            line-height: 1.6;
          }
          
          #log::-webkit-scrollbar {
            width: 8px;
          }
          
          #log::-webkit-scrollbar-track {
            background: rgba(0,0,0,0.2);
            border-radius: 10px;
          }
          
          #log::-webkit-scrollbar-thumb {
            background: rgba(255,255,255,0.3);
            border-radius: 10px;
          }
          
          #log::-webkit-scrollbar-thumb:hover {
            background: rgba(255,255,255,0.5);
          }
          
          /* Status Badges */
          .status-badge {
            display: inline-block;
            padding: 4px 10px;
            border-radius: 12px;
            font-size: 11px;
            font-weight: 600;
            margin-left: 8px;
          }
          
          .status-installed {
            background-color: #d4edda;
            color: #155724;
          }
          
          .status-missing {
            background-color: #fff3cd;
            color: #856404;
          }
          
          /* Animation */
          @keyframes fadeIn {
            from { opacity: 0; transform: translateY(10px); }
            to { opacity: 1; transform: translateY(0); }
          }
          
          .section-card {
            animation: fadeIn 0.3s ease;
          }
          
          /* Responsive adjustments */
          @media (max-width: 600px) {
            .input-row {
              grid-template-columns: 1fr;
            }
            
            .btn-secondary {
              width: 100%;
            }
          }
        "))
      ),
      
      # Input Files Section
      shiny::div(class="section-card",
        shiny::div(class="section-header",
          shiny::span(class="section-icon", "📁"),
          shiny::h4(class="section-title", "Input Files")
        ),
        shiny::div(class="input-row",
          shiny::textInput("rcdf_path", "RCDF Data File", 
                          value = "", 
                          placeholder = "No file selected…"),
          shiny::actionButton("browse_rcdf", "Browse", class = "btn btn-secondary")
        ),
        shiny::div(class="help-text",
          shiny::span(class="help-icon", "ℹ️"),
          "Select the encrypted .rcdf file you want to decrypt"
        ),
        
        shiny::div(class="input-row",
          shiny::textInput("key_path", "RSA Private Key", 
                          value = default_key, 
                          placeholder = "No key selected…"),
          shiny::actionButton("browse_key", "Browse", class = "btn btn-secondary")
        ),
        shiny::div(class="help-text",
          shiny::span(class="help-icon", "🔑"),
          "Your RSA private key file (.pem) for decryption"
        )
      ),
      
      # Security Section
      shiny::div(class="section-card",
        shiny::div(class="section-header",
          shiny::span(class="section-icon", "🔒"),
          shiny::h4(class="section-title", "Security")
        ),
        shiny::passwordInput("pass", "Private Key Passphrase", 
                            value = "", 
                            placeholder = "Leave blank if no passphrase"),
        shiny::div(class="help-text",
          shiny::span(class="help-icon", if(has_keyring) "✓" else "⚠️"),
          if (has_keyring) 
            "Keyring is available for secure passphrase storage"
          else 
            "Install 'keyring' package to securely store passphrases"
        ),
        shiny::checkboxInput("remember", 
                            sprintf("💾 Remember passphrase in keyring (%s)", default_lab), 
                            value = FALSE)
      ),
      
      # Output Section
      shiny::div(class="section-card",
        shiny::div(class="section-header",
          shiny::span(class="section-icon", "💾"),
          shiny::h4(class="section-title", "Output Options")
        ),
        shiny::div(class="input-row",
          shiny::textInput("out_dir", "Output Folder", 
                          value = "", 
                          placeholder = "Select output directory…"),
          shiny::actionButton("browse_out", "Browse", class = "btn btn-secondary")
        ),
        shiny::div(class="help-text",
          shiny::span(class="help-icon", "📂"),
          "Directory where decrypted files will be saved"
        ),
        
        shiny::br(),
        
        shiny::div(class="r-env-container",
          shiny::checkboxInput("use_r_env", 
                              "Load into R Environment as:", 
                              value = TRUE),
          shiny::div(class="r-env-input",
            shiny::textInput("r_env_name", NULL, 
                            value = "cbmsdata",
                            placeholder = "Object name")
          )
        ),
        shiny::div(class="help-text",
          shiny::span(class="help-icon", "🔧"),
          "Creates a list object in your Global Environment with all data tables"
        ),
        
        shiny::br(),
        
        shiny::strong("Export to Files:"),
        shiny::checkboxGroupInput(
          "formats", NULL,
          choices = c(
            "Parquet" = "parquet",
            "CSV" = "csv",
            "Excel (xlsx)" = "xlsx",
            "Stata (dta)" = "dta",
            "SPSS (sav)" = "sav",
            "SQLite" = "sqlite"
          ),
          selected = character(0),
          inline = FALSE
        ),
        shiny::div(class="help-text",
          shiny::span(class="help-icon", "📊"),
          "Choose one or more export formats for your decrypted data"
        )
      ),
      
      # Action Button
      shiny::actionButton("go", "🔓  Decrypt Now", class = "btn btn-primary btn-decrypt"),
      
      # Log Section
      shiny::br(),
      shiny::div(class="section-card",
        shiny::div(class="section-header",
          shiny::span(class="section-icon", "📋"),
          shiny::h4(class="section-title", "Activity Log")
        ),
        shiny::verbatimTextOutput("log", placeholder = TRUE)
      )
    )
  )

  # ---- SERVER ----
  server <- function(input, output, session) {
    log_lines <- shiny::reactiveVal(character(0))
    
    append_log <- function(...) {
      timestamp <- format(Sys.time(), "%H:%M:%S")
      lines <- paste0("[", timestamp, "] ", paste(..., collapse = " "))
      log_lines(c(log_lines(), lines))
    }
    
    output$log <- shiny::renderText({
      if (length(log_lines()) == 0) {
        "Ready to decrypt. Select your files and click 'Decrypt Now'."
      } else {
        paste(log_lines(), collapse = "\n")
      }
    })

    # File pickers
    shiny::observeEvent(input$browse_rcdf, {
      path <- rstudioapi::selectFile(
        caption = "Choose an .rcdf file", 
        filter = "RCDF files (*.rcdf);;All files (*.*)"
      )
      if (!is.null(path) && nzchar(path)) {
        shiny::updateTextInput(session, "rcdf_path", value = path)
        append_log("✓ RCDF file selected:", basename(path))
      }
    })
    
    shiny::observeEvent(input$browse_key, {
      path <- rstudioapi::selectFile(
        caption = "Choose your private key (.pem)", 
        filter = "PEM files (*.pem);;All files (*.*)"
      )
      if (!is.null(path) && nzchar(path)) {
        shiny::updateTextInput(session, "key_path", value = path)
        append_log("✓ Private key selected:", basename(path))
      }
    })
    
    shiny::observeEvent(input$browse_out, {
      path <- rstudioapi::selectDirectory(caption = "Choose output folder")
      if (!is.null(path) && nzchar(path)) {
        shiny::updateTextInput(session, "out_dir", value = path)
        append_log("✓ Output directory selected:", path)
      }
    })

    shiny::observeEvent(input$done, { shiny::stopApp(invisible(NULL)) })

    # Main decrypt action
    shiny::observeEvent(input$go, {
      rcdf_path <- trimws(input$rcdf_path)
      key_path  <- trimws(input$key_path)
      out_dir   <- trimws(input$out_dir)
      formats   <- input$formats
      use_r_env <- isTRUE(input$use_r_env)
      r_env_name <- trimws(input$r_env_name)

      # Clear previous log
      log_lines(character(0))
      append_log("🚀 Starting decryption process...")

      # Normalize paths
      rcdf_path <- tryCatch(
        normalizePath(rcdf_path, winslash = "/", mustWork = TRUE),
        error = function(e) path.expand(rcdf_path)
      )
      key_path <- tryCatch(
        normalizePath(key_path, winslash = "/", mustWork = TRUE),
        error = function(e) path.expand(key_path)
      )
      out_dir <- tryCatch(
        normalizePath(out_dir, winslash = "/", mustWork = TRUE),
        error = function(e) path.expand(out_dir)
      )

      # Validation
      if (!file.exists(rcdf_path)) { 
        append_log("❌ ERROR: RCDF file not found at:", rcdf_path)
        return() 
      }
      if (!file.exists(key_path)) { 
        append_log("❌ ERROR: Private key file not found at:", key_path)
        return() 
      }
      if (!dir.exists(out_dir) && length(formats) == 0 && !use_r_env) {
        append_log("❌ ERROR: Please select at least one output option")
        return()
      }
      if (length(formats) > 0 && !dir.exists(out_dir)) {
        append_log("❌ ERROR: Output folder not found at:", out_dir)
        return()
      }
      if (use_r_env && !nzchar(r_env_name)) {
        append_log("❌ ERROR: Please specify an R object name")
        return()
      }

      append_log("✓ Input validation passed")

      # Handle passphrase
      passphrase <- NULL
      if (has_keyring) {
        passphrase <- tryCatch(
          keyring::key_get(default_lab, username = basename(key_path)), 
          error = function(e) NULL
        )
        if (!is.null(passphrase)) {
          append_log("✓ Retrieved passphrase from keyring")
        }
      }
      
      if (is.null(passphrase)) {
        passphrase <- input$pass
        if (!nzchar(passphrase) && has_askpass) {
          passphrase <- askpass::askpass("Enter private key passphrase (leave blank if none):")
        }
        if (!nzchar(passphrase)) passphrase <- NULL
        
        if (!is.null(passphrase) && isTRUE(input$remember) && has_keyring) {
          try(
            keyring::key_set(default_lab, username = basename(key_path), password = passphrase), 
            silent = TRUE
          )
          append_log("✓ Passphrase stored in keyring:", default_lab)
        }
      }

      # Decrypt and Export
      tryCatch({
        shiny::withProgress(message = "Decrypting RCDF…", value = 0, {
          shiny::incProgress(0.2, detail = "Reading encrypted data")
          append_log("📖 Reading RCDF file...")
          
          dat <- rcdf::read_rcdf(
            path = rcdf_path,
            decryption_key = key_path,
            password = passphrase,
            ignore_duplicates = TRUE,
            return_meta = TRUE
          )
          
          append_log("✓ RCDF file decrypted successfully")

          if (length(formats) > 0) {
            shiny::incProgress(0.6, detail = "Exporting files")
            append_log("💾 Writing output files...")
            
            rcdf::write_rcdf_as(
              data = dat,
              path = out_dir,
              formats = formats
            )
            
            append_log("✓ Files exported to:", out_dir)
            for (fmt in formats) {
              append_log("  →", toupper(fmt), "format")
            }
          }

          if (use_r_env) {
            shiny::incProgress(0.9, detail = "Loading into R environment")
            append_log("🔄 Exporting to R environment...")
            
            assign(r_env_name, dat, envir = .GlobalEnv)
            
            append_log("✓ Created object:", r_env_name)
            append_log("  → Type: list of", length(dat), "data frames")
          }

          shiny::incProgress(1, detail = "Complete!")
        })

        append_log("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━")
        append_log("✅ DECRYPTION COMPLETE!")
        append_log("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━")
        append_log("Summary:")
        append_log("  • Source:", basename(rcdf_path))
        append_log("  • Key:", basename(key_path))
        if (length(formats) > 0) {
          append_log("  • Output Folder:", out_dir)
          append_log("  • File Formats:", paste(formats, collapse = ", "))
        }
        if (use_r_env) {
          append_log("  • R Object:", r_env_name)
        }
        
      }, error = function(e) {
        append_log("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━")
        append_log("❌ DECRYPTION FAILED!")
        append_log("━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━")
        append_log("Error:", conditionMessage(e))
      })
    })
  }

  shiny::shinyApp(ui, server)
}
