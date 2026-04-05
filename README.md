# DataMask Pro

## Overview
DataMask Pro is an enterprise-grade data anonymization, privacy risk analysis, and compliance tracking application. Built on R and Shiny, it features a clean, professional interface designed to protect sensitive datasets through advanced masking techniques while maintaining data utility.

This tool is designed to help organizations effortlessly meet regulatory compliance standards (GDPR, HIPAA, PCI-DSS) without requiring deep cryptographic or regulatory engineering expertise. 

## Key Innovations (Why This Project Stands Out)
DataMask Pro goes beyond standard string manipulation by introducing several advanced, automated features designed to impress both technical and compliance reviewers:

* **Dynamic Privacy Risk Quantification:** Instead of guessing if data is secure, the application mathematically calculates a Privacy Risk Score (0-100) based on direct vs. indirect identifiers and data uniqueness. It then calculates a separate Masking Effectiveness Score to mathematically prove the exact reduction in vulnerability.
* **Heuristic Auto-Detection and Adaptive Recommendations:** The system does not just rely on manual user input; it actively scans raw data using regex heuristics, classifies sensitive columns (e.g., Credit Cards, SSNs), and automatically suggests the statistically optimal masking technique for that specific data type.
* **Real-Time Regulatory Mapping Engine:** The tool bridges the gap between data engineering and legal compliance by instantly cross-referencing user-applied masking rules against global regulatory frameworks (GDPR, HIPAA, PCI-DSS), producing a real-time actionable compliance matrix.
* **Client-Side Zero-Leakage Architecture:** Built entirely in R/Shiny, all cryptographic hashing and obfuscation occurs completely locally. No data is sent to external APIs, ensuring strict data sovereignty from upload to export.

## Application Sections
1. Upload Data
Allows users to ingest raw datasets (CSV, Excel, TSV). It provides an initial snapshot of the data structure, missing values, and column types.

2. Configure Masks
The core configuration engine. Users can assign specific masking rules to columns, utilize the Auto-Detect Sensitive Columns feature, or rely on Adaptive Rule Suggestions to quickly generate a masking schema.

3. Preview and Apply
Provides a side-by-side comparison of the raw data versus the masked data. It allows users to validate the obfuscation logic before officially applying the transformations.

4. Risk Analysis
Calculates and visually renders the Overall Dataset Risk (before masking) and the Masking Effectiveness (after masking). It evaluates privacy vulnerabilities on a column-by-column basis.

5. Compliance Map
A regulatory mapper that cross-references the applied masking techniques against specific legal controls for GDPR, HIPAA, and PCI-DSS, outputting a clear compliant or action needed status matrix.

6. Executive Brief and Export
Generates a high-level summary suitable for management, outlining the total sensitive records protected. It also allows the finalized, masked dataset and an audit log to be exported securely.

## Backend Algorithms Explained
To ensure transparency, here is a simplified breakdown of the core backend algorithms functioning within DataMask Pro:

### 1. Auto-Detection Engine (Heuristic Regex Matching)
**Location:** detect.R

**How it works:** When a user clicks Auto-Detect Sensitive Columns, the application scans both the column names and a sample of the data. It uses Regular Expressions (Regex) - which are advanced text-matching patterns - to look for recognizable shapes. For example, if it sees text formatted as xxx-xxx-xxxx, it flags it as a potential Phone Number. If it sees an at-symbol formatting, it flags it as an Email. 

### 2. Adaptive Rule Suggestions
**Location:** innovation.R

**How it works:** Once sensitive columns are classified, the system uses a heuristic mapping dictionary to suggest the industry-standard masking technique. If a column is identified as a Credit Card, the algorithm automatically recommends Partial Masking (showing only the last 4 digits). If it identifies First Name, it recommends Pseudonymization (swapping real names for fake, structurally identical names).

### 3. Privacy Risk Scoring Algorithm
**Location:** risk_score.R

**How it works:** This algorithm calculates a vulnerability score from 0 to 100.
- Direct Identifiers (like Social Security Numbers or Emails) are assigned the highest risk weights.
- Indirect Identifiers (like Zip Codes or Genders) receive moderate weights.
- The algorithm also factors in uniqueness. If a column has highly unique values (meaning a person could easily be singled out), the risk score increases. 
The Masking Effectiveness Score is calculated by evaluating how strongly the chosen masking technique degrades this uniqueness and hides the original text.

### 4. Masking Engine (Cryptography and Obfuscation)
**Location:** masking.R

**How it works:** Depending on the chosen rule, the backend routes the data through different algorithms:
- Redaction: A simple string substitution algorithm that replaces all characters with asterisks (***).
- Hashing: Uses SHA-256 (Secure Hash Algorithm). It takes the data and runs it through a complex mathematical formula that turns it into an irreversible string of letters and numbers.
- Tokenization/Pseudonymization: Uses predefined lookup tables and randomization seeds to replace real data with fake, functional equivalents (e.g., swapping John for Alex) while preserving the data's format for downstream analytics.

### 5. Regulatory Compliance Mapping
**Location:** server.R and UI Definitions

**How it works:** This uses a rule-evaluation matrix. It checks three parameters: the column type, the specific regulation, and the masking technique applied. If the algorithm sees that a Credit Card column is left unmasked, it triggers a Violation state for PCI-DSS. If it sees that a Patient ID column is successfully Hashed or Redacted, it cross-references HIPAA Safe Harbor rules and updates the status to Covered.

## Installation and Execution
1. Ensure R is installed on your environment.
2. Open the project in RStudio or your preferred R environment.
3. Install required dependencies defined in packages.R.
4. Run shiny::runApp() from the project root.

