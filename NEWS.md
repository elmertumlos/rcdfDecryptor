# rcdfDecryptor 0.2.0

## New Features
* Tabbed output panel separating R Environment and File Export options
* Status bar with live idle / running / success / error states
* Passphrase visibility toggle (show/hide eye button)
* Recent files list — remembers last 5 RCDF files used in the session
* Decryption Summary card shown after a successful run
* Log toolbar with Clear, Copy to clipboard, and Export to .txt actions
* Package Dependencies card showing installed/missing optional packages
* Format checkboxes warn inline when required package is missing
* R object name validation using `make.names()`
* Auto-scroll log to latest entry

## Improvements
* Collapsible section cards to reduce visual clutter
* Cleaner card-based layout replacing gradient panels
* Consistent uppercase micro-labels and fine borders throughout
* `safe_norm()` for robust path normalization on Windows
* More informative error messages with actionable guidance

# rcdfDecryptor 0.1.0

* Initial release
* Basic Shiny gadget UI for RCDF file decryption
* RSA private key and passphrase support
* Export to Parquet, CSV, Excel, Stata, SPSS, SQLite
* Load decrypted data into R Global Environment
* Activity log
* Optional keyring passphrase storage
