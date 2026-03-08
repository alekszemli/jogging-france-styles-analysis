# Jogging Styles in France: Trendy Leisure vs. Health Habit (ACM & CAH Analysis)

## Research Question
What are the different styles of jogging practice among French runners? Can we distinguish intensive social runners from solo health joggers?

## Data Source
French National Sports Practices Survey (Baromètre 2023, INJEP). Subsample: 699 joggers (self-reported at least once last year) out of ~4,300 adults 15+.

## Methods
- **Multiple Correspondence Analysis (MCA)**: 7 active variables on practice (sport level 1-5, start age, with whom: solo/family/couple/friends/other, guidance: app/internet/coach/club/autonomous, intensity: moderate/intense, weekly frequency: occasional/≥2x, yearly: all year/seasonal).
- Supplementary: socio-demographics (sex, age, education, occupation, marital status, children).
- **Hierarchical Clustering (HCPC)**: Optimal partition into 2 clusters (excluding non-responders).
- R script: descriptives, MCA (3 axes: 21%/9%/7% variance), dendrogram, factor maps, chi-square tests.

## Key Findings
**3 MCA Axes:**
1. **Refusal to describe** (21% var): 117 "incidental runners" (jogged casually, e.g., chasing bus; multi-sport but not runners; educated/regular athletes).
2. **Intensity** (9%): Adult starters/low level/occasional vs. young starters/high level/≥2x/week.
3. **Social vs. Health** (7%): Occasional/family/friends/apps/social media ("trendy leisure") vs. regular/solo/autonomous/all year ("health habit").

**2 Clusters (HCPC, excluding refusers):**
- **Passionate Runners** (intensive): High level/intense/≥2x/week/all year/with friends/fitness clubs/25-39y/educated.
- **Health Joggers** (moderate): Low level/moderate/occasional/solo/autonomous/bac-/older.

**Insights:** Young adults socialize via running (Strava communities); seniors prioritize health solo. Confirms jogging's diversity: bourgeois ideal vs. accessible habit.

Files: `rendu2_jogging2_ZEMLIANAIA.docx` (French report), `quanti2_rendu2_jogging_ZEMLIANAIA.R` (full analysis).
