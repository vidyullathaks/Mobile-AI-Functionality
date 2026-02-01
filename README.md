# Mobile-AI-Functionality
Market Analysis for AI Features (R)



# Mobile AI Functionality: Market Analysis & Conjoint Study

## 📌 Project Overview
This project analyzes consumer preferences for a personal mobile AI software. The goal was to understand what features users value most—specifically focusing on **Price**, **Functionality**, and **Question Limits**.

We conducted a survey with approximately 200+ (180 after cleaning) respondents and used statistical modeling to predict market share against competitors like Apple Siri, ChatGPT, and Google Gemini.

## 📂 Repository Structure
This repository is organized into the phases of the project lifecycle, from proposal to final reporting. All analysis and reporting were done using **R** and **R Markdown**.

* **1. Project Proposal:** Initial scope, objectives, and research questions.
* **2. Survey Plan:** Design of the conjoint analysis attributes and levels.
* **3. Pilot Survey:** Initial testing of the survey instrument.
* **4. Final Survey:** Full data collection phase.
* **5. Pilot Analysis:** Preliminary data cleaning and testing of models.
* **6. Final Analysis:**
    * Data cleaning and demographic processing.
    * Logit Modeling (Simple, Mixed, and Sub-group).
    * Willingness to Pay (WTP) calculations.
    * Market Simulation.
* **7. Final Presentation:** Slide deck summarizing the project for stakeholders.
* **8. Final Report:** The comprehensive paper detailing methodology, results, and strategic recommendations.

## 📊 Methodology
We used a **Conjoint Analysis** survey design to force respondents to make trade-offs between different product features.

### Key Attributes Tested:
1.  **Price:** $5, $10, or $25 per month.
2.  **Functionality:** Low (single source), Medium (3 sources), High (all sources/integrated).
3.  **Question Limit:** 50, 250, or 500 questions per day.

### Demographics
The final dataset included **181 valid responses** after data cleaning. The respondent pool was diverse:
* **Age:** Primarily 25-34 years old.
* **Tech Literacy:** High digital literacy (most rated themselves 4/5).
* **Race/Ethnicity:** The sample included White (122), African American (38), Hispanic/Latino (14), Asian (13), and others.

## 📈 Key Findings
Using Logit models and Market Simulation, we found:
* **Price Sensitivity:** Users are highly sensitive to cost. Pricing the product at **$10** yields the best balance of market share and revenue.
* **Functionality Matters:** High functionality is critical to competing with premium tools like Google Gemini.
* **Market Share Simulation:**
    * **Apple Siri:** 54% (Dominant due to being free).
    * **Google Gemini:** 26% (Strong due to high functionality).
    * **Our Product:** Predicted **11%** share with current attributes, but could rise to **28%** with a price drop to $10.

## 🛠️ Tools & Technologies
* **Language:** R
* **Documentation:** R Markdown (`.qmd`)
* **Analysis:** Conjoint Analysis, Logit Models, Sensitivity Analysis

## 👥 Authors
* Vidyullatha KS
* Taekwon Choi
* Stephen Hilton
* Bryce Huffman
* Faizan Mufti
