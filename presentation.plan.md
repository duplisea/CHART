# CHART presentation: proposed revisions and delivery plan

21 Oct 2026

## 1. Overall framing

Present CHART as a way to make existing judgements about habitat compensation **more transparent, consistent, auditable and open to challenge** when ecological evidence is incomplete—not as a model that replaces professional judgement or produces objectively correct compensation ratios.

Core message:

> We already have to make judgements about compensation when the ecological evidence is incomplete. CHART makes those judgements and their consequences explicit, rather than leaving them implicit in an arbitrary ratio or undocumented expert judgement.

Avoid implying that current practice is inadequate or that CHART should be adopted immediately. The objective is to secure agreement to test it on a real case.

## 2. Presentation content and slide changes

Retain the existing visual style and core storyline; refine rather than rebuild. Aim for **10–12 main slides and approximately 25–30 minutes of formal presentation**.

- **Slides 1–2:** Keep the introduction and problem framing, but lead with a concrete compensation decision that the audience recognises. Ask how they currently approach it.
- **Slides 3–5:** Condense the scoring system, weights, ecosystem functions and parsimony discussion. Emphasise transparent assumptions, evidence and avoidance of double-counting rather than methodological detail.
- **Slide 6:** Retain the distinction between destruction, deterioration and perturbation (DDP), explaining why impact type matters.
- **Slides 7–8:** Make temporal compensation and baseline/additionality adjustments more intuitive, ideally with a simple visual showing how time lags and baseline conditions affect compensation.
- **Slides 9–10:** Combine the Monte Carlo and risk-quantile material. Explain what the uncertainty distribution tells us and how different quantiles support different risk tolerances.
- **Slide 11:** Make the case study the central demonstration that connects the method to a practical decision.
- **Slide 12:** Keep habitat banking brief unless it is directly relevant to the audience’s work.
- **Slide 13:** Demonstrate the Shiny application live rather than walking through screenshots or interface features.
- **Slide 14:** Retain the roadmap, emphasising practical pilots, regional calibration and evaluation.

Add a simple conceptual flow diagram:

1. Describe the impact and proposed compensation.
2. Specify the ecological functions involved and the uncertainties.
3. Calculate compensation, accounting for function, time lag, baseline and impact type.
4. Examine the resulting distribution, quantiles and sensitivity to assumptions.
5. Use the results to inform and document a decision.

Keep detailed technical material available as backup/reference slides rather than forcing it all into the main presentation.

## 3. Two-hour session structure

| Time | Activity | Duration |
|---|---|---:|
| 00–10 | Introduce a practical problem and ask how participants currently handle it | 10 min |
| 10–35 | Formal presentation | 25 min |
| 35–50 | Live demonstration using one case | 15 min |
| 50–65 | Discuss assumptions and interpretation | 15 min |
| 65–95 | Work through an actual or anonymised case from participants’ practice | 30 min |
| 95–115 | Discuss operational fit, calibration and pilot requirements | 20 min |
| 115–120 | Summarise conclusions and agree a next step | 5 min |

This gives 40 minutes of presentation and demonstration (one-third of the session) and 80 minutes for discussion and application (two-thirds).

## 4. How to run the demonstration

Use one concrete example, such as eelgrass loss compensated by kelp habitat. Make it a question-driven demonstration, not a tour of the interface.

- Establish the baseline result.
- Ask participants which assumptions they think matter most.
- Change one consequential assumption at a time, such as the time lag or the relative nursery function of the habitats.
- Compare the median with a more precautionary quantile.
- Show the resulting compensation requirement and the report/audit output.

The purpose is to show how assumptions influence decisions, not merely that the software runs.

## 5. Technical points to handle carefully

- **Monte Carlo simulation does not validate its assumptions.** Results depend on the input ranges or distributions, their justification and any dependencies between inputs.
- **A median is not automatically a 50% probability of ecological under-compensation.** That interpretation depends on how the simulated outcome and compensation target are defined. Revise any claim on Slide 10 so it says only what the method actually establishes.
- Explain that factor selection, weights, scoring scales, correlations and uncertainty assumptions can all influence the resulting compensation ratio.
- Distinguish between a transparent calculation and an empirically validated or calibrated method. Do not imply that numerical precision establishes ecological validity.

## 6. Questions to engage participants

Use questions throughout, particularly in the discussion and case exercise:

- Which compensation cases are hardest to assess using current practice?
- Where does the process rely on undocumented judgement?
- Which CHART inputs can be supported by evidence, and which remain contentious?
- What would make the output credible enough to inform an assessment without determining the decision?
- Which types of cases are unsuitable for CHART?
- What evidence, calibration or testing would be needed before using it on a real project file?

## 7. Desired outcome

Do not define success as endorsement or immediate adoption. Aim instead for agreement to **test CHART alongside the existing approach on a real case**, compare what each approach reveals, and identify the criteria, expertise and evidence needed to evaluate its operational usefulness.

Explicitly distinguish three stages:

- **Ready to demonstrate:** the framework and calculations.
- **Ready to evaluate:** the assumptions and inputs in specific assessment settings.
- **Still to be established through testing:** performance, operational usefulness and suitability across a broader range of cases.

Close with a concrete proposal for a pilot, rather than a general request for feedback or adoption.