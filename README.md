# ⚽ Manchester United Performance Analysis: Custom Player Metrics

## Project Overview
This project moves beyond surface-level statistics to quantify player value through two custom, minute-weighted metrics. Using **R** and **FBRef** data, I analysed Manchester United’s performance across Gameweeks 1-7 to identify systemic trends and individual outliers.

## Professional Background
I am a **Sports Data Analytics MSc** graduate with an **MA (Hons) in International Business**. My experience as a **golf analyst/app developer at the University of Stirling**,  **hockey video analyst at The Glasgow Academy** allows me to bridge the gap between these data-driven metrics and actual tactical applications on the pitch.

### The Custom Metrics
To move away from "volume-based" stats, I developed two high-leverage scores:
1. **Match Impact Score:** Rewards offensive progression (Progressive Passes, Key Passes, and Progressive Carries).
2. **Defensive Score:** Prioritises quality over quantity (Tackles Won and Blocks weighted higher than general Clearances).

## Key Insights
* **Systemic Volatility:** The analysis highlights a high variance in Match Impact. High peaks show attacking potential, but sharp drops suggest a struggle to sustain play against low blocks.
* **The "Bruno" Dependency:** Bruno Fernandes leads in Match Impact per 90, but his efficiency is highly sensitive to match flow—dropping significantly when the team is forced into a reactive style.
* **Defensive Foundation:** Matthijs de Ligt emerged as the most consistent defensive anchor, maintaining high scores even during high-pressure phases.

## Tech Stack
* **Language:** R
* **Data Source:** FBRef (via WorldFootballR)
* **Visualisation:** ggplot2
* **Focus:** Metric Weighting, Performance Modelling, and Trend Analysis.

