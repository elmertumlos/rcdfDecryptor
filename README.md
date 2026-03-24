# rcdfDecryptor

[![R-CMD-check](https://github.com/elmertumlos/rcdfDecryptor/workflows/R-CMD-check/badge.svg)](https://github.com/elmertumlos/rcdfDecryptor/actions)

An RStudio addin that provides a clean, intuitive graphical interface for decrypting RCDF (encrypted R data format) files.

## Features

- 🎨 **Modern UI** — Card-based layout with collapsible sections and status indicators
- 🔐 **Secure** — Passphrase support with optional keyring storage and show/hide toggle
- 📁 **Multiple Formats** — Export to Parquet, CSV, Excel, Stata, SPSS, or SQLite
- 🔄 **Direct R Import** — Load decrypted data into your R Global Environment
- 📋 **Activity Log** — Real-time log with copy, export, and clear actions
- 🕐 **Recent Files** — Quick access to your last 5 RCDF files
- ✅ **Summary Card** — Post-decryption summary of what was done
- 🧪 **Dependency Checker** — See at a glance which optional packages are installed

## Installation

```r
# install.packages("remotes")
remotes::install_github("elmertumlos/rcdfDecryptor")
```

## Usage

### Via RStudio Addins Menu

After installation, find the addin in **Addins → RCDF Decryptor**.

### Programmatically

```r
library(rcdfDecryptor)
rcdfdecrypt()
```

## Configuration

Set defaults in your `.Renviron`:

```
RCDF_PRIVATE_KEY=/path/to/your/private/key.pem
RCDF_KEYRING_LABEL=rcdf-psa
```

## Dependencies

### Required
- `shiny` (>= 1.5.0)
- `miniUI` (>= 0.1.1)  
- `rstudioapi` (>= 0.11)
- `rcdf`

### Optional (enables export formats)
| Package | Format |
|---------|--------|
| `arrow` | Parquet |
| `writexl` | Excel |
| `haven` | Stata, SPSS |
| `RSQLite` | SQLite |
| `keyring` | Secure passphrase storage |
| `askpass` | Passphrase prompt |

## Development

```r
# Clone and open project, then:
devtools::load_all()   # load for testing
rcdfdecrypt()          # launch addin

devtools::document()   # regenerate docs
devtools::check()      # run checks
devtools::install()    # install locally
```

## License

MIT — see [LICENSE](LICENSE)

## Author

Elmer Tumlos ([e.tumlos@psa.gov.ph](mailto:e.tumlos@psa.gov.ph))
