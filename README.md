# Expert Elicitation Shiny App

An R Shiny application developed to support structured expert elicitation for ecological decision-making under uncertainty.

This repository contains three versions of the application:

- **Version 1:** the original expert-elicitation framework using equal-weight aggregation.
- **Version 2:** an expanded framework incorporating expert assessment confidence and optional multi-round elicitation.
- **Version 3:** a generalized expert elicitation platform supporting probability, numeric, yes/no, and ranking questions with enhanced summaries, visualizations, and exports.

## Application Versions

### Version 1: Base Expert Elicitation Model

`App Version 1` contains the original implementation of the expert elicitation application from Lamothe (2026):

Lamothe, K.A. 2026. Implementing a Three-step Expert-elicitation Approach to Inform Ecological Decision-making. Can. Manuscr. Rep. Fish. Aquat. Sci. 3333: vii + 33 p. https://doi.org/10.60825/b7sr-pv60

Experts provide three probability estimates for each question:

1. a **lowest plausible estimate**;
2. a **best-guess estimate**; and
3. a **highest plausible estimate**.

These estimates are used to construct individual PERT distributions. Individual expert distributions are then combined using an equal-weight linear opinion pool.

This version is retained to preserve the original implementation of the elicitation framework and support reproducibility and comparison with subsequent versions.

---

### Version 2: Assessment Confidence, Multi-Round Elicitation, and Facilitator Reporting

`App Version 2` contains the second implementation of the application, retained for reproducibility.

Version 2 extends the base framework in three ways.

1. **Assessment Confidence-weighted aggregation**, allowing expert-reported confidence to influence pooled distributions;
2. **Optional multi-round elicitation**, allowing expert judgements to be compared before and after structured discussion; and
3. **Automated facilitator reporting**, providing narrative summaries, diagnostics, warnings, and visualizations to support interpretation of elicitation results.

#### Assessment Confidence

Experts can report an **Assessment Confidence (AC)** from 0 to 10 alongside their probability estimates.

Assessment confidence is used to modify each expert's relative contribution to a AC-weighted pooled distribution while leaving the expert's individual PERT distribution unchanged.

The application calculates both:

- an **equal-weight pooled distribution**; and
- a **assessment confidence-weighted pooled distribution**.

This allows the influence of expert confidence on the aggregated judgement to be evaluated directly.

#### Multi-Round Elicitation

Version 2 also supports an optional multi-round elicitation process.

A typical two-round workflow consists of:

1. **Round 1:** experts independently provide their initial estimates and assessment confidence;
2. **Discussion:** participants review and discuss the range of elicited judgements, assumptions, evidence, and uncertainty;
3. **Round 2:** experts independently retain or revise their estimates and assessment confidence; and
4. **Comparison:** Round 1 and Round 2 results are analyzed separately and compared.

The objective of the discussion is not to force consensus. Experts may retain their original estimates when discussion does not change their judgement.

The application provides Question × Round visualizations and summarizes changes between rounds, including:

- revision following discussion;
- stability following discussion;
- changes in average assessment confidence; and
- participation retention.

Multi-round analysis is optional. Version 2 continues to support single-round datasets.

### Facilitator Reporting

Version 2 includes an automated reporting framework designed to assist facilitators with interpretation of elicitation outcomes.

Reports are generated directly from application outputs and include:

- Executive Summary;
- Key Findings;
- Facilitator Warnings;
- Participation Summary;
- Question Summary;
- Assessment Confidence Summaries;
- Assessment Confidence Weighting Effects;
- Revision Following Discussion;
- Stability Following Discussion;
- Distribution Spread;
- Participation Retention; and
- Automated diagnostic visualizations.

Diagnostic visualizations currently highlight:
- questions exhibiting the largest revision following discussion; and
- questions exhibiting the greatest distribution spread.

Reports are exported as self-contained HTML documents suitable for review, archiving, and distribution to participants and stakeholders.

---

### Version 3: Multi-Question Expert Elicitation Framework

`App Version 3` is the current implementation of the application.

Version 3 expands the original elicitation framework beyond probabilistic estimation and supports multiple elicitation formats within a single analytical platform.

Supported question types include:

1. **Probability estimation**
2. **Numeric estimation**
3. **Yes/No questions**
4. **Ranking questions**

Version 3 retains:

- Assessment Confidence weighting;
- optional multi-round elicitation;
- Google Sheets integration;
- automated data validation;
- downloadable templates;
- visual summaries; and
- exportable analytical outputs.

Version 3 introduces question-type-specific visualizations, summaries, and analyses while maintaining compatibility with datasets developed for Versions 1 and 2.

Question-specific outputs are generated automatically based on the elicitation format being analyzed.

## Repository Structure

```text
Expert-Elicitation-ShinyApp/
│
├── README.md
├── LICENSE
├── .gitignore
├── Expert-Elicitation-ShinyApp.Rproj
│
├── App Version 1/
│   ├── App/
│   ├── Data/
│   ├── Functions and Helpers/
│   └── README.md
│
├── App Version 2/
│   ├── Data/
│   ├── Functions and Helpers/
│   ├── Reporting/
│   ├── App-Server.R
│   ├── App-UI.R
│   ├── Google-Sheets-Setup.md
│   ├── README.md
│   └── Run-Application.R
│
└── App Version 3/
    ├── Data/
    ├── Functions and Helpers/
    ├── Reporting/
    ├── Server/
    ├── UI/
    ├── www/
    ├── App-Server.R
    ├── App-UI.R
    ├── Google-Sheets-Setup.md
    ├── README.md
    └── Run-Application.R
```

## Version Overview

| Version | Description | Status |
|---------|-------------|--------|
| Version 1 | Original expert elicitation framework using equal-weight aggregation | Archived |
| Version 2 | Expert elicitation framework incorporating assessment confidence, optional multi-round elicitation, and facilitator reporting | Archived |
| Version 3 | Multi-question expert elicitation platform supporting probability, numeric, yes/no, and ranking questions | Active development |

## Running the Application

The applications are written in R using the Shiny framework.

To run an application locally:

1. Clone or download this repository.
2. Open `Expert-Elicitation-ShinyApp.Rproj` in RStudio.
3. Navigate to the desired application version.
4. Ensure that the required R packages are installed.
5. Run the corresponding `Run-Application.R` script.

Demonstration data are included with the applications to allow the analytical and visualization features to be explored without using data from an active expert elicitation exercise.

Additional information about the methodology, required inputs, application structure, and interpretation of outputs is provided in the README associated with each application version.

## Development

Version 3 is the current release of the application.

Previous versions are retained to preserve the implementations associated with earlier publications and support reproducibility. Development continues through version-specific development branches, while stable releases are maintained within the repository.

Changes to the application are tracked using Git, providing a complete development history and preserving earlier implementations of the framework.

## Author

**Karl Lamothe**; karl.lamothe@dfo-mpo.gc.ca

## License

This project is licensed under the MIT License. See ./LICENSE for the full license terms.

Copyright (c) 2026 His Majesty the King in Right of Canada, as represented by the Minister of Fisheries and Oceans.