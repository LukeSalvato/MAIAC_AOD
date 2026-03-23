# MAIAC AOD Processing Workflow

This repository contains scripts for processing raw **MAIAC AOD (Aerosol Optical Depth)** data into gridded raster products for analysis.

---

## 📁 Repository Structure

```
MAIAC_AOD/
├─ main/         # Primary script to run the workflow
├─ R/            # Helper functions used by the main script
├─ config/       # Configuration files (e.g., credentials)
├─ archive/      # Older or unused scripts (for reference only)
├─ README.md
└─ MAIAC_AOD.Rproj
```

---

## 🚀 Workflow Overview

The workflow consists of two main steps:

### 1. Generate Data Download Links

1. Go to NASA Earthdata Search  
2. Select the MAIAC AOD product, spatial extent, and time range  
3. Generate download links  
4. Save the links file to the location expected by the script  

---

### 2. Run the Main Script

Navigate to:

```
main/run_maiac_aod.R
```

Run this script to execute the full processing workflow.

---

## ⚙️ What the Script Does

The main script performs the following steps:

- Reads Earthdata download links  
- Extracts and organizes dates  
- Downloads MAIAC AOD data  
- Processes and averages orbit-level data  
- Mosaics raster tiles  
- Writes processed outputs to disk  

---

## 🧩 Functions

All helper functions are located in:

```
R/
```

These scripts are automatically sourced by the main script and include functionality for:

- Building download links  
- Parsing dates from filenames  
- Averaging orbit data  
- Mosaicking rasters  

---

## 🔐 Credentials

Earthdata credentials are stored in:

```
config/credentials.R
```

This file is **not tracked by Git** and must be created locally with:

```r
EARTHDATA_USER <- "your_username"
EARTHDATA_PASS <- "your_password"
```

---

## 📝 Notes

- Update file paths and parameters in the script as needed for your system  
- Scripts in `archive/` are not part of the active workflow  
- This repository is intended for internal processing and reproducibility  

---

## 📌 Future Improvements (optional)

- Add gap-filling and resampling steps as part of the main pipeline  
- Convert configuration settings into a centralized config file  
- Add logging and error handling for batch processing  