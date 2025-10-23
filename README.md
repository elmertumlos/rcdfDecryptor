# rcdfDecryptor

<!-- badges: start -->
[![R-CMD-check](https://github.com/elmertumlos/rcdfDecryptor/workflows/R-CMD-check/badge.svg)](https://github.com/elmertumlos/rcdfDecryptor/actions)
<!-- badges: end -->

An RStudio addin that provides a beautiful, intuitive graphical interface for decrypting RCDF (encrypted R data format) files.

## Features

- 🎨 **Modern UI**: Clean, gradient-styled interface with smooth animations
- 🔐 **Secure**: Supports passphrase protection with optional keyring storage
- 📁 **Multiple Formats**: Export to Parquet, CSV, Excel, Stata, SPSS, or SQLite
- 🔄 **Direct R Import**: Load decrypted data directly into your R environment
- 📋 **Activity Log**: Real-time monitoring of the decryption process
- 🚀 **Easy to Use**: Simple file browser interface for selecting files

## Installation

You can install the development version of rcdfDecryptor from GitHub:

```r
# install.packages("remotes")
remotes::install_github("yourusername/rcdfDecryptor")
```

## Dependencies

### Required
- `shiny` (>= 1.5.0)
- `miniUI` (>= 0.1.1)
- `rstudioapi` (>= 0.11)
- `rcdf`

### Optional
- `keyring` - For secure passphrase storage
- `askpass` - For secure passphrase prompts

## Usage

### Via RStudio Addins Menu

After installation, the addin will appear in RStudio's Addins menu:

1. Click **Addins** in the RStudio toolbar
2. Select **RCDF Decryptor**
3. Use the graphical interface to:
   - Select your encrypted RCDF file
   - Choose your private key (.pem file)
   - Enter passphrase (if required)
   - Select output directory
   - Choose export formats
   - Click "Decrypt Now"

### Programmatically

You can also call the function directly:

```r
library(rcdfDecryptor)
rcdfdecrypt()
```

## Configuration

### Environment Variables

You can set default values using environment variables (e.g., in your `.Renviron` file):

```
RCDF_PRIVATE_KEY=/path/to/your/private/key.pem
RCDF_KEYRING_LABEL=rcdf-psa
```

### Keyring Integration

If you have the `keyring` package installed, the addin can securely store your passphrase for future use. Simply check the "Remember passphrase" option when decrypting.

## Output Options

### Load into R Environment
- Creates a list object in your Global Environment with all data tables
- Default name: `cbmsdata` (customizable)

### Export to Files
Choose one or more formats:
- **Parquet**: Efficient columnar storage format
- **CSV**: Standard comma-separated values
- **Excel**: .xlsx format for Microsoft Excel
- **Stata**: .dta format for Stata
- **SPSS**: .sav format for SPSS
- **SQLite**: SQL database format

## Screenshots

![RCDF Decryptor Interface](man/figures/screenshot.png)

## Development

To contribute to this package:

```r
# Clone the repository
git clone https://github.com/yourusername/rcdfDecryptor.git

# Install development dependencies
install.packages(c("devtools", "roxygen2", "testthat"))

# Load the package for development
devtools::load_all()

# Generate documentation
devtools::document()

# Run tests
devtools::test()

# Check package
devtools::check()
```

## License

MIT License - see [LICENSE](LICENSE) file for details

## Issues and Feature Requests

Please report bugs and request features at:
https://github.com/yourusername/rcdfDecryptor/issues

## Author

Your Name (your.email@example.com)

## Acknowledgments

This package provides a user-friendly interface for the `rcdf` package functionality.
