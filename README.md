# TikTok-Ecig-VLM

Code, prompts and analysis scripts for the Public Health research project "Analyzing E-Cigarette Indirect Promotional Strategies in Malaysia's TikTok Videos".

The study evaluates whether the vision-language model Gemini 3.1 Pro (`gemini-3.1-pro-preview`) can classify five indirect e-cigarette promotion strategies (product placement, youth appeal, viral marketing, localization and event sponsorship) from sampled video frames with a structured codebook and compared against human annotation (manual content analysis) as the reference standard. The model is validated on 400 human-annotated videos and then deployed on 787 unlabelled videos, with misclassification-adjusted prevalence estimates and targeted human verification of model-flagged videos with rare strategies.

## Data availability

The raw videos are **not** shared. They were collected from TikTok and contain third-party audiovisual content, including potentially identifiable individuals, so redistribution raises privacy, copyright and platform-governance concerns, and conventional de-identification cannot reliably remove the risk of re-identification from audiovisual content.

This repository provides two kinds of data:

| Tier | Location | Content | Purpose |
|---|---|---|---|
| 1. Synthetic pipeline test | `data/`, `output/` | A royalty-free dummy video, synthetic human labels and sample outputs | Check that the Python pipeline (`src/`) runs end to end. Results are **not** the study results. |
| 2. Study label-level data | `Classification_performance_analysis/R/data/` | De-identified labels only (no video, frames or URLs): pseudonymised creator ID, human reference labels and Gemini labels | Reproduce the statistical analysis and manuscript tables in `analysis/`. |

Creator identifiers in Tier 2 are pseudonymised. The pseudonymisation key is not shared.

## Repository structure

```text
TikTok-Ecig-VLM/
├── README.md
├── requirements.txt                 # Python dependencies
├── .env.example.txt                     # copy to .env and add your API key
├── .gitignore
│
├── Codebook/
│   └── final_codebook.pdf           # operational criteria; uploaded to the Gemini cache
│
├── prompt/
│   ├── system_instruction.txt
│   └── user_prompt_schema.py
│
├── src/                             # Stage 1: Python pipeline (run in order)
│   ├── 01_frame_extraction.py
│   ├── 02_codebook_pdf_caching.py
│   └── 03_gemini_inference.py
│
├── data/                            # Tier 1: synthetic inputs only
│   ├── test run/
│   │   └── dummy_video.mp4
│   └── sample_ground_truth.csv
│
├── output/                          # Tier 1: generated sample outputs
│   ├── frame_cache/                 # created by 01_frame_extraction.py
│   ├── sample_gemini_result.csv
│   ├── sample_diagnostic_performance_report.csv
│   └── sample_discrepant_cases_for_analysis.csv
│
└── Classification_performance_analysis/                        # Stage 2: R statistical analysis (see analysis/README.md)
    ├── README_analysis.md
    ├── R/
    └── data/                        # Tier 2: study label-level CSVs
```

## Setup

**1. Clone the repository**

```bash
git clone https://github.com/drtiong/TikTok-Ecig-VLM.git
cd TikTok-Ecig-VLM
```

**2. Python (Stage 1).** Python 3.9 or later and the Google GenAI SDK.

```bash
pip install -r requirements.txt
```

**3. API credentials.** Copy `.env.example.txt` to `.env` and add your Gemini API key. Never commit `.env`.

```bash
cp .env.example.txt
```
```text
GEMINI_API_KEY="your_api_key_here"
```

**4. R (Stage 2).** R and JAGS are needed only for `Classification_performance_analysis/`. Versions used: R (version 4.6.1), JAGS (version 4.3.2). See `Classification_performance_analysis/README_analysis.md`.

## Stage 1: Python pipeline

Run from the repository root, in order.

| Step | Script | Input | Output |
|---|---|---|---|
| 1 | `src/01_frame_extraction.py` | videos (e.g. `data/test run/`) | `output/frame_cache/` |
| 2 | `src/02_codebook_pdf_caching.py` | `Codebook/final_codebook.pdf`, `prompt/system_instruction.txt`, `prompt/user_prompt_schema.py` | Gemini context cache |
| 3 | `src/03_gemini_inference.py` | frames in `output/frame_cache/` | `output/sample_gemini_result.csv` |

**01_frame_extraction.py.** Hybrid temporal sampling for short-form video. Frames are always taken at 0.5 s, 1.5 s and 2.5 s to capture rapid visual hooks (for example stitches and quick brand flashes). Remaining frames are spaced at mathematically even intervals across the entire duration of the video. The total is capped at 15 RGB frames per video (720 × 1280) to limit API payload size. Frames are therefore sparser in longer videos.

**02_codebook_pdf_caching.py.** Uploads `Codebook/final_codebook.pdf` and stores it in the Gemini model cache together with the system instruction. This avoids reprocessing the codebook for every video and keeps the operational definitions fixed during batch inference.

**03_gemini_inference.py.** Reads the extracted frames from `output/frame_cache/`, calls the cached model and requests structured JSON output for the five strategies. [CONFIRM and edit: "The schema permits yes, no or unsure for each strategy. A missing or invalid classification is exported as error, not as no.] Raw decisions are written to a CSV log.


Synthetic data verify that the code runs. They will not reproduce the manuscript numbers.

## Stage 2: Statistical analysis (R)

Validation metrics, majority-class baseline, creator clustering, Bayesian misclassification adjustment and targeted verification are in [`Classification_performance_analysis/`](Classification_performance_analysis/README_analysis.md). The README there lists the scripts, inputs and the manuscript table or figure each script produces.

## Responsible use

This is research code. Model flags are intended to prioritise videos for human review, not to make enforcement decisions on their own. Results apply to Gemini 3.1 Pro with this codebook and prompt, on the sampled Malaysian TikTok videos.

