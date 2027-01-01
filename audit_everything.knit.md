---
title: "Registry audit report"
subtitle: "Replication health across the registry"
author: "replicate-anything/registry"
embed-resources: true
date: last-modified
params:
  patience: 120
  install_deps: false
  dois: !expr NULL
  collections: !expr NULL
  refresh: false
execute:
  echo: false
  warning: false
  message: false
format:
  html:
    toc: true
    toc-depth: 2
    toc-expand: 1
    code-fold: true
    theme: flatly
---




::: {.cell}
<style type="text/css">
.study-pills-wrap {
  margin: 0.75rem 0 1rem;
}
.study-pills {
  display: flex;
  flex-wrap: wrap;
  gap: 0.4rem;
  align-items: center;
}
button.study-pill,
button.unsuccessful-pill {
  appearance: none;
  border: 1px solid #2c3e50;
  background: #fff;
  color: #2c3e50;
  border-radius: 999px;
  padding: 0.22rem 0.72rem;
  font-size: 0.82rem;
  line-height: 1.35;
  cursor: pointer;
}
button.study-pill:hover,
button.unsuccessful-pill:hover {
  background: #ecf0f1;
}
button.study-pill.is-active,
button.unsuccessful-pill.is-active {
  background: #2c3e50;
  color: #fff;
}
button.study-pill.study-pill-issue {
  border-color: #a93226;
}
button.study-pill.study-pill-skip {
  border-color: #b9770e;
}
button.study-pill.study-pill-issue.is-active,
button.study-pill.study-pill-skip.is-active {
  color: #fff;
}
.study-nav-note {
  margin-bottom: 0.75rem;
}
.study-detail-empty,
.unsuccessful-detail-empty {
  color: #555;
}
body.study-nav-ready .study-detail {
  display: none;
}
body.study-nav-ready .study-detail.is-open {
  display: block;
}
.unsuccessful-pills-wrap {
  margin: 0.75rem 0 1rem;
}
.unsuccessful-pills {
  display: flex;
  flex-wrap: wrap;
  gap: 0.4rem;
  align-items: center;
}
body.unsuccessful-nav-ready .unsuccessful-detail {
  display: none;
}
body.unsuccessful-nav-ready .unsuccessful-detail.is-open {
  display: block;
}
</style>
:::


[Registry](index.html) · [Shiny](https://shiny.wzb.eu/replicate/)

We provide a health report for studies replicated on [replicateEverything](https://replicate-anything.github.io/replicateEverything/index.html). The report is generated from saved audit jobs after each registry audit write (full or partial). Do not hand-edit the HTML. A stale report date compared with job `last_checked_at` means the recompile hook did not run.

Runnable jobs stop at the cap recorded on each job. This portfolio includes jobs audited at 120s, 1200s, and 1800s. The tables below list Cap (s) for each job. Incomplete or unavailable steps are Skipped.

**Started:** 2026-12-31T17:54:43Z  
**Finished:** 2026-12-31T17:54:43Z  
**Jobs last checked:** 2026-12-31T17:53:43Z



## Portfolio summary

<table class="caption-top table table-sm table-striped small">
 <thead>
  <tr>
   <th style="text-align:left;"> Metric </th>
   <th style="text-align:right;"> Count </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> Studies </td>
   <td style="text-align:right;"> 22 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Jobs </td>
   <td style="text-align:right;"> 200 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Successful </td>
   <td style="text-align:right;"> 185 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Failed </td>
   <td style="text-align:right;"> 13 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Timed out </td>
   <td style="text-align:right;"> 10 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Skipped </td>
   <td style="text-align:right;"> 2 </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Substantive failed </td>
   <td style="text-align:right;"> 6 </td>
  </tr>
</tbody>
</table>

**Pass rate (excluding skipped):** 93.4%

The table below lists each study. Rows follow the registry cover, by first-author last name. Columns record the last check, the number of jobs, and the counts that succeeded, failed, timed out, or were skipped.

<table class="caption-top table table-sm table-striped small">
 <thead>
  <tr>
   <th> Study </th>
   <th> Last checked </th>
   <th> Jobs </th>
   <th> OK </th>
   <th> Failed </th>
   <th> Timed out </th>
   <th> Skipped </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td> The Colonial Origins of Comparative Development </td>
   <td> 2026-12-31T17:53:43Z </td>
   <td> 16 </td>
   <td> 12 </td>
   <td> 4 </td>
   <td> 4 </td>
   <td> 0 </td>
  </tr>
  <tr>
   <td> Migration, Families, and Counterfactual Families </td>
   <td> 2026-12-31T17:53:43Z </td>
   <td> 19 </td>
   <td> 19 </td>
   <td> 0 </td>
   <td> 0 </td>
   <td> 0 </td>
  </tr>
  <tr>
   <td> Preventing Rebel Resurgence after Civil War: A Field Experiment in Security and Justice Provision in Rural Colombia </td>
   <td> 2026-12-31T17:53:43Z </td>
   <td> 1 </td>
   <td> 0 </td>
   <td> 1 </td>
   <td> 1 </td>
   <td> 0 </td>
  </tr>
  <tr>
   <td> Combining Double Sampling and Bounds to Address Nonignorable Missing Outcomes in Randomized Experiments </td>
   <td> 2026-12-31T17:53:43Z </td>
   <td> 8 </td>
   <td> 8 </td>
   <td> 0 </td>
   <td> 0 </td>
   <td> 0 </td>
  </tr>
  <tr>
   <td> The Long-lasting Effects of Newspaper Op-Eds on Public Opinion </td>
   <td> 2026-12-31T17:53:43Z </td>
   <td> 11 </td>
   <td> 11 </td>
   <td> 0 </td>
   <td> 0 </td>
   <td> 0 </td>
  </tr>
  <tr>
   <td> Bounding Causes of Effects With Mediators </td>
   <td> 2026-12-31T17:53:43Z </td>
   <td> 1 </td>
   <td> 1 </td>
   <td> 0 </td>
   <td> 0 </td>
   <td> 0 </td>
  </tr>
  <tr>
   <td> Ethnicity, Insurgency, and Civil War </td>
   <td> 2026-12-31T17:53:43Z </td>
   <td> 2 </td>
   <td> 2 </td>
   <td> 0 </td>
   <td> 0 </td>
   <td> 0 </td>
  </tr>
  <tr>
   <td> Ideological Alignment and Evidence-Based Policy Adoption </td>
   <td> 2026-12-31T17:53:43Z </td>
   <td> 6 </td>
   <td> 4 </td>
   <td> 1 </td>
   <td> 1 </td>
   <td> 1 </td>
  </tr>
  <tr>
   <td> Public support for global vaccine sharing in the COVID-19 pandemic: Evidence from Germany </td>
   <td> 2026-12-31T17:53:43Z </td>
   <td> 11 </td>
   <td> 10 </td>
   <td> 0 </td>
   <td> 0 </td>
   <td> 1 </td>
  </tr>
  <tr>
   <td> A Welfare Analysis of Policies Impacting Climate Change </td>
   <td> 2026-12-31T17:53:43Z </td>
   <td> 10 </td>
   <td> 6 </td>
   <td> 4 </td>
   <td> 4 </td>
   <td> 0 </td>
  </tr>
  <tr>
   <td> Natural Resources, Conflict, and Conflict Resolution </td>
   <td> 2026-12-31T17:53:43Z </td>
   <td> 5 </td>
   <td> 5 </td>
   <td> 0 </td>
   <td> 0 </td>
   <td> 0 </td>
  </tr>
  <tr>
   <td> Handling and Manhandling Civilians in Civil War </td>
   <td> 2026-12-31T17:53:43Z </td>
   <td> 6 </td>
   <td> 6 </td>
   <td> 0 </td>
   <td> 0 </td>
   <td> 0 </td>
  </tr>
  <tr>
   <td> Demobilization and Reintegration </td>
   <td> 2026-12-31T17:53:43Z </td>
   <td> 8 </td>
   <td> 8 </td>
   <td> 0 </td>
   <td> 0 </td>
   <td> 0 </td>
  </tr>
  <tr>
   <td> Who Fights? The Determinants of Participation in Civil War </td>
   <td> 2026-12-31T17:53:43Z </td>
   <td> 5 </td>
   <td> 2 </td>
   <td> 3 </td>
   <td> 0 </td>
   <td> 0 </td>
  </tr>
  <tr>
   <td> Portraits of Power: Facial Appearance and the Tacit Domain of Political Selection in China </td>
   <td> 2026-12-31T17:53:43Z </td>
   <td> 6 </td>
   <td> 6 </td>
   <td> 0 </td>
   <td> 0 </td>
   <td> 0 </td>
  </tr>
  <tr>
   <td> Sovereignty, Substance, and Public Support for European Courts' Human Rights Rulings </td>
   <td> 2026-12-31T17:53:43Z </td>
   <td> 15 </td>
   <td> 15 </td>
   <td> 0 </td>
   <td> 0 </td>
   <td> 0 </td>
  </tr>
  <tr>
   <td> Digital literacy alters engagement with emotionally manipulative political content on social media </td>
   <td> 2026-12-31T17:53:43Z </td>
   <td> 60 </td>
   <td> 60 </td>
   <td> 0 </td>
   <td> 0 </td>
   <td> 0 </td>
  </tr>
  <tr>
   <td> Minimal folder-backed template study </td>
   <td> 2026-12-31T17:53:43Z </td>
   <td> 1 </td>
   <td> 1 </td>
   <td> 0 </td>
   <td> 0 </td>
   <td> 0 </td>
  </tr>
  <tr>
   <td> Minimal reanalysis template repo </td>
   <td> 2026-12-31T17:53:43Z </td>
   <td> 1 </td>
   <td> 1 </td>
   <td> 0 </td>
   <td> 0 </td>
   <td> 0 </td>
  </tr>
  <tr>
   <td> COVID-19 vaccine acceptance and hesitancy in low- and middle-income countries </td>
   <td> 2026-12-31T17:53:43Z </td>
   <td> 6 </td>
   <td> 6 </td>
   <td> 0 </td>
   <td> 0 </td>
   <td> 0 </td>
  </tr>
  <tr>
   <td> Beyond Belief Change: The Persuasive Returns of Targeting Attitude-Relevant Beliefs </td>
   <td> 2026-12-31T17:53:43Z </td>
   <td> 2 </td>
   <td> 2 </td>
   <td> 0 </td>
   <td> 0 </td>
   <td> 0 </td>
  </tr>
</tbody>
</table>

## Results by study

The pills list studies in the same order as the registry cover, by first-author last name. Select a pill to open that study's job table. Other studies stay hidden. A red outline marks a study with a failed or timed-out job. An amber outline marks a study whose remaining jobs succeeded and that also has skipped steps.

<div class="study-pills-wrap">
<div class="study-pills" role="tablist" aria-label="Studies">
<button type="button" class="study-pill study-pill-issue" role="tab" data-study-target="study-10-1257-aer-91-5-1369" title="The Colonial Origins of Comparative Development" aria-controls="study-10-1257-aer-91-5-1369" aria-selected="false">Acemoglu et al. (2001)</button>
<button type="button" class="study-pill" role="tab" data-study-target="study-10-1596-1813-9450-10626" title="Migration, Families, and Counterfactual Families" aria-controls="study-10-1596-1813-9450-10626" aria-selected="false">Bertoli et al. (2023)</button>
<button type="button" class="study-pill study-pill-issue" role="tab" data-study-target="study-10-1017-s0003055422000284" title="Preventing Rebel Resurgence after Civil War: A Field Experiment in Security and Justice Provision in Rural Colombia" aria-controls="study-10-1017-s0003055422000284" aria-selected="false">Blair et al. (2022)</button>
<button type="button" class="study-pill" role="tab" data-study-target="study-10-1017-pan-2016-6" title="Combining Double Sampling and Bounds to Address Nonignorable Missing Outcomes in Randomized Experiments" aria-controls="study-10-1017-pan-2016-6" aria-selected="false">Coppock et al. (2017)</button>
<button type="button" class="study-pill" role="tab" data-study-target="study-10-1561-100-00016112" title="The Long-lasting Effects of Newspaper Op-Eds on Public Opinion" aria-controls="study-10-1561-100-00016112" aria-selected="false">Coppock et al. (2018)</button>
<button type="button" class="study-pill" role="tab" data-study-target="study-10-1177-00491241211036161" title="Bounding Causes of Effects With Mediators" aria-controls="study-10-1177-00491241211036161" aria-selected="false">Dawid et al. (2022)</button>
<button type="button" class="study-pill" role="tab" data-study-target="study-10-1017-s0003055403000534" title="Ethnicity, Insurgency, and Civil War" aria-controls="study-10-1017-s0003055403000534" aria-selected="false">Fearon and Laitin (2003)</button>
<button type="button" class="study-pill study-pill-issue" role="tab" data-study-target="study-10-1257-aer-20240673" title="Ideological Alignment and Evidence-Based Policy Adoption" aria-controls="study-10-1257-aer-20240673" aria-selected="false">García-Hombrados et al. (2026)</button>
<button type="button" class="study-pill study-pill-skip" role="tab" data-study-target="study-10-1371-journal-pone-0278337" title="Public support for global vaccine sharing in the COVID-19 pandemic: Evidence from Germany" aria-controls="study-10-1371-journal-pone-0278337" aria-selected="false">Geissler et al. (2022)</button>
<button type="button" class="study-pill study-pill-issue" role="tab" data-study-target="study-10-1257-aer-20250166" title="A Welfare Analysis of Policies Impacting Climate Change" aria-controls="study-10-1257-aer-20250166" aria-selected="false">Hahn et al. (2026)</button>
<button type="button" class="study-pill" role="tab" data-study-target="study-10-1177-0022002705277545" title="Natural Resources, Conflict, and Conflict Resolution" aria-controls="study-10-1177-0022002705277545" aria-selected="false">Humphreys (2005)</button>
<button type="button" class="study-pill" role="tab" data-study-target="study-10-1017-s0003055406062289" title="Handling and Manhandling Civilians in Civil War" aria-controls="study-10-1017-s0003055406062289" aria-selected="false">Humphreys and Weinstein (2006)</button>
<button type="button" class="study-pill" role="tab" data-study-target="study-10-1177-0022002707302790" title="Demobilization and Reintegration" aria-controls="study-10-1177-0022002707302790" aria-selected="false">Humphreys and Weinstein (2007)</button>
<button type="button" class="study-pill study-pill-issue" role="tab" data-study-target="study-10-1111-j-1540-5907-2008-00322-x" title="Who Fights? The Determinants of Participation in Civil War" aria-controls="study-10-1111-j-1540-5907-2008-00322-x" aria-selected="false">Humphreys and Weinstein (2008)</button>
<button type="button" class="study-pill" role="tab" data-study-target="study-10-1017-s0003055426101749" title="Portraits of Power: Facial Appearance and the Tacit Domain of Political Selection in China" aria-controls="study-10-1017-s0003055426101749" aria-selected="false">Jiang and Yang (2026)</button>
<button type="button" class="study-pill" role="tab" data-study-target="study-10-1017-s0003055421001143" title="Sovereignty, Substance, and Public Support for European Courts' Human Rights Rulings" aria-controls="study-10-1017-s0003055421001143" aria-selected="false">Madsen et al. (2021)</button>
<button type="button" class="study-pill" role="tab" data-study-target="study-10-1073-pnas-2618942123" title="Digital literacy alters engagement with emotionally manipulative political content on social media" aria-controls="study-10-1073-pnas-2618942123" aria-selected="false">Pedersen et al. (2026)</button>
<button type="button" class="study-pill" role="tab" data-study-target="study-rep-template" title="Minimal folder-backed template study" aria-controls="study-rep-template" aria-selected="false">ReplicateEverything Team (2026a)</button>
<button type="button" class="study-pill" role="tab" data-study-target="study-rep-10-1017-s0003055403000534-alt-1" title="Minimal reanalysis template repo" aria-controls="study-rep-10-1017-s0003055403000534-alt-1" aria-selected="false">ReplicateEverything Team (2026b)</button>
<button type="button" class="study-pill" role="tab" data-study-target="study-10-1038-s41591-021-01454-y" title="COVID-19 vaccine acceptance and hesitancy in low- and middle-income countries" aria-controls="study-10-1038-s41591-021-01454-y" aria-selected="false">Solís Arce et al. (2021)</button>
<button type="button" class="study-pill" role="tab" data-study-target="study-10-1017-s0003055426101622" title="Beyond Belief Change: The Persuasive Returns of Targeting Attitude-Relevant Beliefs" aria-controls="study-10-1017-s0003055426101622" aria-selected="false">Velez et al. (2026)</button>
</div>
</div>
<p id="study-detail-empty" class="study-detail-empty">No study is selected. Choose a pill to open one study at a time.</p>
<div class="study-detail" id="study-10-1257-aer-91-5-1369" role="tabpanel">
<h3>The Colonial Origins of Comparative Development</h3>
<table class="caption-top table table-sm table-striped small">
 <thead>
  <tr>
   <th> Object </th>
   <th> ID </th>
   <th> Type </th>
   <th> Engine </th>
   <th> Status </th>
   <th> Run OK </th>
   <th> Substantive </th>
   <th> Seconds </th>
   <th> Cap (s) </th>
   <th> Note </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td> Table 1 </td>
   <td> tab_1 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 0.16 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 1 </td>
   <td> tab_1_stata </td>
   <td> table </td>
   <td> stata </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 21.69 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 2 </td>
   <td> tab_2 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 0.07 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 2 </td>
   <td> tab_2_stata </td>
   <td> table </td>
   <td> stata </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 39.31 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 3 </td>
   <td> tab_3 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 0.10 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 3 </td>
   <td> tab_3_stata </td>
   <td> table </td>
   <td> stata </td>
   <td> Timed out </td>
   <td> FALSE </td>
   <td> NA </td>
   <td> 1200.07 </td>
   <td> 1200 </td>
   <td> Timed out after 1200 seconds (audit cap; timeout_seconds: 1200) | ! Native call to `processx_wait` failed | Caused by error in `chain_clean_call(...)`: | ! reached elapsed time limit </td>
  </tr>
  <tr>
   <td> Table 4 </td>
   <td> tab_4 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 0.11 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 4 </td>
   <td> tab_4_stata </td>
   <td> table </td>
   <td> stata </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 28.56 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 5 </td>
   <td> tab_5 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 0.17 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 5 </td>
   <td> tab_5_stata </td>
   <td> table </td>
   <td> stata </td>
   <td> Timed out </td>
   <td> FALSE </td>
   <td> NA </td>
   <td> 3525.38 </td>
   <td> 1200 </td>
   <td> Timed out after 1200 seconds (audit cap; timeout_seconds: 1200) | ! Native call to `processx_wait` failed | Caused by error in `chain_clean_call(...)`: | ! reached elapsed time limit </td>
  </tr>
  <tr>
   <td> Table 6 </td>
   <td> tab_6 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 0.11 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 6 </td>
   <td> tab_6_stata </td>
   <td> table </td>
   <td> stata </td>
   <td> Timed out </td>
   <td> FALSE </td>
   <td> NA </td>
   <td> 1200.31 </td>
   <td> 1200 </td>
   <td> Timed out after 1200 seconds (audit cap; timeout_seconds: 1200) | ! Native call to `processx_wait` failed | Caused by error in `chain_clean_call(...)`: | ! reached elapsed time limit </td>
  </tr>
  <tr>
   <td> Table 7 </td>
   <td> tab_7 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 0.27 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 7 </td>
   <td> tab_7_stata </td>
   <td> table </td>
   <td> stata </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 58.28 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 8 </td>
   <td> tab_8 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 0.72 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 8 </td>
   <td> tab_8_stata </td>
   <td> table </td>
   <td> stata </td>
   <td> Timed out </td>
   <td> FALSE </td>
   <td> NA </td>
   <td> 1200.38 </td>
   <td> 1200 </td>
   <td> Timed out after 1200 seconds (audit cap; timeout_seconds: 1200) | ! Native call to `processx_wait` failed | Caused by error in `chain_clean_call(...)`: | ! reached elapsed time limit </td>
  </tr>
</tbody>
</table>
</div>
<div class="study-detail" id="study-10-1596-1813-9450-10626" role="tabpanel">
<h3>Migration, Families, and Counterfactual Families</h3>
<table class="caption-top table table-sm table-striped small">
 <thead>
  <tr>
   <th> Object </th>
   <th> ID </th>
   <th> Type </th>
   <th> Engine </th>
   <th> Status </th>
   <th> Run OK </th>
   <th> Substantive </th>
   <th> Seconds </th>
   <th> Cap (s) </th>
   <th> Note </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td> Figure 1 </td>
   <td> fig_1 </td>
   <td> figure </td>
   <td> stata </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 722.84 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure 1 </td>
   <td> fig_1_panel_b </td>
   <td> figure </td>
   <td> stata </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 417.48 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure 2 </td>
   <td> fig_2_panel_a </td>
   <td> figure </td>
   <td> stata </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 564.72 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure 2 </td>
   <td> fig_2_panel_b </td>
   <td> figure </td>
   <td> stata </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 580.53 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure 3 </td>
   <td> fig_3_panel_a </td>
   <td> figure </td>
   <td> stata </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 528.56 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure 3 </td>
   <td> fig_3_panel_b </td>
   <td> figure </td>
   <td> stata </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 599.14 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure 4 </td>
   <td> fig_4_panel_a </td>
   <td> figure </td>
   <td> stata </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 633.07 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure 4 </td>
   <td> fig_4_panel_b </td>
   <td> figure </td>
   <td> stata </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 768.47 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure A.1 </td>
   <td> fig_A_1_panel_a </td>
   <td> figure </td>
   <td> stata </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 633.33 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure A.1 </td>
   <td> fig_A_1_panel_b </td>
   <td> figure </td>
   <td> stata </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 606.64 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure A.2 </td>
   <td> fig_A_2 </td>
   <td> figure </td>
   <td> stata </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 611.88 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 1 </td>
   <td> tab_1 </td>
   <td> table </td>
   <td> stata </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 76.78 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 2 </td>
   <td> tab_2 </td>
   <td> table </td>
   <td> stata </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 62.44 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 3 </td>
   <td> tab_3 </td>
   <td> table </td>
   <td> stata </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 74.83 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table A.1 </td>
   <td> tab_A_1 </td>
   <td> table </td>
   <td> stata </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 78.20 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table A.2 </td>
   <td> tab_A_2 </td>
   <td> table </td>
   <td> stata </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 55.30 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table A.3 </td>
   <td> tab_A_3 </td>
   <td> table </td>
   <td> stata </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 50.93 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table A.4 </td>
   <td> tab_A_4 </td>
   <td> table </td>
   <td> stata </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 49.97 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table A.5 </td>
   <td> tab_A_5 </td>
   <td> table </td>
   <td> stata </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 51.19 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
</tbody>
</table>
</div>
<div class="study-detail" id="study-10-1017-s0003055422000284" role="tabpanel">
<h3>Preventing Rebel Resurgence after Civil War: A Field Experiment in Security and Justice Provision in Rural Colombia</h3>
<table class="caption-top table table-sm table-striped small">
 <thead>
  <tr>
   <th> Object </th>
   <th> ID </th>
   <th> Type </th>
   <th> Engine </th>
   <th> Status </th>
   <th> Run OK </th>
   <th> Substantive </th>
   <th> Seconds </th>
   <th> Cap (s) </th>
   <th> Note </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td> Table 1 </td>
   <td> tab_1 </td>
   <td> table </td>
   <td> stata </td>
   <td> Timed out </td>
   <td> FALSE </td>
   <td> NA </td>
   <td> 1200.08 </td>
   <td> 1200 </td>
   <td> Timed out after 1200 seconds (audit cap; timeout_seconds: 1200) | ! Native call to `processx_wait` failed | Caused by error in `chain_clean_call(...)`: | ! reached elapsed time limit </td>
  </tr>
</tbody>
</table>
</div>
<div class="study-detail" id="study-10-1017-pan-2016-6" role="tabpanel">
<h3>Combining Double Sampling and Bounds to Address Nonignorable Missing Outcomes in Randomized Experiments</h3>
<table class="caption-top table table-sm table-striped small">
 <thead>
  <tr>
   <th> Object </th>
   <th> ID </th>
   <th> Type </th>
   <th> Engine </th>
   <th> Status </th>
   <th> Run OK </th>
   <th> Substantive </th>
   <th> Seconds </th>
   <th> Cap (s) </th>
   <th> Note </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td> Figure 1 </td>
   <td> fig_1 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 5.56 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure 2 </td>
   <td> fig_2 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 1.17 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure A1 </td>
   <td> fig_a1 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 5.34 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 1 </td>
   <td> tab_1 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 0.26 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 2 </td>
   <td> tab_2 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 0.27 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 3 </td>
   <td> tab_3 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 0.26 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table A1 </td>
   <td> tab_a1 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 1.72 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table A2 </td>
   <td> tab_a2 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 0.21 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
</tbody>
</table>
</div>
<div class="study-detail" id="study-10-1561-100-00016112" role="tabpanel">
<h3>The Long-lasting Effects of Newspaper Op-Eds on Public Opinion</h3>
<table class="caption-top table table-sm table-striped small">
 <thead>
  <tr>
   <th> Object </th>
   <th> ID </th>
   <th> Type </th>
   <th> Engine </th>
   <th> Status </th>
   <th> Run OK </th>
   <th> Substantive </th>
   <th> Seconds </th>
   <th> Cap (s) </th>
   <th> Note </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td> Figure 1 </td>
   <td> fig_1 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 1.98 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure 2 </td>
   <td> fig_2 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 2.59 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 1 </td>
   <td> tab_1 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 0.37 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 11 </td>
   <td> tab_11 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 0.53 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 3 </td>
   <td> tab_3 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 1.20 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 4 </td>
   <td> tab_4 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 1.34 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 5 </td>
   <td> tab_5 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 0.45 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 6 </td>
   <td> tab_6 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 1.04 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 7 </td>
   <td> tab_7 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 1.19 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 8 </td>
   <td> tab_8 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 0.61 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 9 </td>
   <td> tab_9 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 0.53 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
</tbody>
</table>
</div>
<div class="study-detail" id="study-10-1177-00491241211036161" role="tabpanel">
<h3>Bounding Causes of Effects With Mediators</h3>
<table class="caption-top table table-sm table-striped small">
 <thead>
  <tr>
   <th> Object </th>
   <th> ID </th>
   <th> Type </th>
   <th> Engine </th>
   <th> Status </th>
   <th> Run OK </th>
   <th> Substantive </th>
   <th> Seconds </th>
   <th> Cap (s) </th>
   <th> Note </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td> Figure 1 </td>
   <td> fig_1 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 0.13 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
</tbody>
</table>
</div>
<div class="study-detail" id="study-10-1017-s0003055403000534" role="tabpanel">
<h3>Ethnicity, Insurgency, and Civil War</h3>
<table class="caption-top table table-sm table-striped small">
 <thead>
  <tr>
   <th> Object </th>
   <th> ID </th>
   <th> Type </th>
   <th> Engine </th>
   <th> Status </th>
   <th> Run OK </th>
   <th> Substantive </th>
   <th> Seconds </th>
   <th> Cap (s) </th>
   <th> Note </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td> Table 1 </td>
   <td> tab_1 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 0.66 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 1 </td>
   <td> tab_1_stata </td>
   <td> table </td>
   <td> stata </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 77.91 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
</tbody>
</table>
</div>
<div class="study-detail" id="study-10-1257-aer-20240673" role="tabpanel">
<h3>Ideological Alignment and Evidence-Based Policy Adoption</h3>
<table class="caption-top table table-sm table-striped small">
 <thead>
  <tr>
   <th> Object </th>
   <th> ID </th>
   <th> Type </th>
   <th> Engine </th>
   <th> Status </th>
   <th> Run OK </th>
   <th> Substantive </th>
   <th> Seconds </th>
   <th> Cap (s) </th>
   <th> Note </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td> Figure 2 </td>
   <td> fig_2 </td>
   <td> figure </td>
   <td> stata </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 599.26 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 1 </td>
   <td> tab_1 </td>
   <td> table </td>
   <td> stata </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 228.89 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 2 </td>
   <td> tab_2 </td>
   <td> table </td>
   <td> stata </td>
   <td> Timed out </td>
   <td> FALSE </td>
   <td> NA </td>
   <td> 1200.09 </td>
   <td> 1200 </td>
   <td> Timed out after 1200 seconds (audit cap; timeout_seconds: 1200) | ! Native call to `processx_wait` failed | Caused by error in `chain_clean_call(...)`: | ! reached elapsed time limit </td>
  </tr>
  <tr>
   <td> Table 3 </td>
   <td> tab_3 </td>
   <td> table </td>
   <td> stata </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 67.06 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 4 </td>
   <td> tab_4 </td>
   <td> table </td>
   <td> stata </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 171.19 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table H.1 </td>
   <td> tab_h1 </td>
   <td> table </td>
   <td> stata </td>
   <td> Skipped </td>
   <td> NA </td>
   <td> NA </td>
   <td> NA </td>
   <td> 120 </td>
   <td> Table H.1 not available because of proprietary data </td>
  </tr>
</tbody>
</table>
</div>
<div class="study-detail" id="study-10-1371-journal-pone-0278337" role="tabpanel">
<h3>Public support for global vaccine sharing in the COVID-19 pandemic: Evidence from Germany</h3>
<table class="caption-top table table-sm table-striped small">
 <thead>
  <tr>
   <th> Object </th>
   <th> ID </th>
   <th> Type </th>
   <th> Engine </th>
   <th> Status </th>
   <th> Run OK </th>
   <th> Substantive </th>
   <th> Seconds </th>
   <th> Cap (s) </th>
   <th> Note </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td> Figure 1 </td>
   <td> fig_1 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 1.62 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure 2 </td>
   <td> fig_2 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 0.40 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure 3 </td>
   <td> fig_3 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 0.14 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure 4 </td>
   <td> fig_4 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 0.16 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure 5 </td>
   <td> fig_5 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 0.16 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure 6 </td>
   <td> fig_6 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 0.46 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure 7 </td>
   <td> fig_7 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 0.43 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure 8 </td>
   <td> fig_8 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 0.42 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Build wave 4 conjoint and wave 2 survey data </td>
   <td> prep_data </td>
   <td> transform </td>
   <td> r </td>
   <td> Skipped </td>
   <td> NA </td>
   <td> NA </td>
   <td> NA </td>
   <td> 120 </td>
   <td> Build wave 4 conjoint and wave 2 survey data not available because of missing data </td>
  </tr>
  <tr>
   <td> Table 1 </td>
   <td> tab_1 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 1.64 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 2 </td>
   <td> tab_2 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 1.39 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
</tbody>
</table>
</div>
<div class="study-detail" id="study-10-1257-aer-20250166" role="tabpanel">
<h3>A Welfare Analysis of Policies Impacting Climate Change</h3>
<table class="caption-top table table-sm table-striped small">
 <thead>
  <tr>
   <th> Object </th>
   <th> ID </th>
   <th> Type </th>
   <th> Engine </th>
   <th> Status </th>
   <th> Run OK </th>
   <th> Substantive </th>
   <th> Seconds </th>
   <th> Cap (s) </th>
   <th> Note </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td> Figure 1 </td>
   <td> fig_1 </td>
   <td> figure </td>
   <td> stata </td>
   <td> Timed out </td>
   <td> FALSE </td>
   <td> NA </td>
   <td> 1200.05 </td>
   <td> 1200 </td>
   <td> Timed out after 1200 seconds (audit cap; timeout_seconds: 1200) | ! Native call to `processx_wait` failed | Caused by error in `chain_clean_call(...)`: | ! reached elapsed time limit </td>
  </tr>
  <tr>
   <td> Figure 2 </td>
   <td> fig_2 </td>
   <td> figure </td>
   <td> stata </td>
   <td> Timed out </td>
   <td> FALSE </td>
   <td> NA </td>
   <td> 1200.09 </td>
   <td> 1200 </td>
   <td> Timed out after 1200 seconds (audit cap; timeout_seconds: 1200) | ! Native call to `processx_wait` failed | Caused by error in `chain_clean_call(...)`: | ! reached elapsed time limit </td>
  </tr>
  <tr>
   <td> Figure 3 </td>
   <td> fig_3 </td>
   <td> figure </td>
   <td> stata </td>
   <td> Timed out </td>
   <td> FALSE </td>
   <td> NA </td>
   <td> 1200.14 </td>
   <td> 1200 </td>
   <td> Timed out after 1200 seconds (audit cap; timeout_seconds: 1200) | ! Native call to `processx_wait` failed | Caused by error in `chain_clean_call(...)`: | ! reached elapsed time limit </td>
  </tr>
  <tr>
   <td> Figure 4 </td>
   <td> fig_4 </td>
   <td> figure </td>
   <td> stata </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 496.41 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure 5 </td>
   <td> fig_5 </td>
   <td> figure </td>
   <td> stata </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 732.51 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure 6 </td>
   <td> fig_6 </td>
   <td> figure </td>
   <td> stata </td>
   <td> Timed out </td>
   <td> FALSE </td>
   <td> NA </td>
   <td> 1200.12 </td>
   <td> 1200 </td>
   <td> Timed out after 1200 seconds (audit cap; timeout_seconds: 1200) | ! Native call to `processx_wait` failed | Caused by error in `chain_clean_call(...)`: | ! reached elapsed time limit </td>
  </tr>
  <tr>
   <td> Figure 7 </td>
   <td> fig_7 </td>
   <td> figure </td>
   <td> stata </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 442.39 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure 8 </td>
   <td> fig_8 </td>
   <td> figure </td>
   <td> stata </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 414.42 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 1 </td>
   <td> tab_1 </td>
   <td> table </td>
   <td> stata </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 258.12 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 2 </td>
   <td> tab_2 </td>
   <td> table </td>
   <td> stata </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 265.17 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
</tbody>
</table>
</div>
<div class="study-detail" id="study-10-1177-0022002705277545" role="tabpanel">
<h3>Natural Resources, Conflict, and Conflict Resolution</h3>
<table class="caption-top table table-sm table-striped small">
 <thead>
  <tr>
   <th> Object </th>
   <th> ID </th>
   <th> Type </th>
   <th> Engine </th>
   <th> Status </th>
   <th> Run OK </th>
   <th> Substantive </th>
   <th> Seconds </th>
   <th> Cap (s) </th>
   <th> Note </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td> Table 1 </td>
   <td> tab_1 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 0.22 </td>
   <td> NA </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 2 </td>
   <td> tab_2 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 0.48 </td>
   <td> NA </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 3 </td>
   <td> tab_3 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> FALSE </td>
   <td> 0.62 </td>
   <td> NA </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 4 </td>
   <td> tab_4 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 0.55 </td>
   <td> NA </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 5 </td>
   <td> tab_5 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> FALSE </td>
   <td> 0.14 </td>
   <td> NA </td>
   <td>  </td>
  </tr>
</tbody>
</table>
</div>
<div class="study-detail" id="study-10-1017-s0003055406062289" role="tabpanel">
<h3>Handling and Manhandling Civilians in Civil War</h3>
<table class="caption-top table table-sm table-striped small">
 <thead>
  <tr>
   <th> Object </th>
   <th> ID </th>
   <th> Type </th>
   <th> Engine </th>
   <th> Status </th>
   <th> Run OK </th>
   <th> Substantive </th>
   <th> Seconds </th>
   <th> Cap (s) </th>
   <th> Note </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td> Figure 1 </td>
   <td> fig_1 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 0.31 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure 2 </td>
   <td> fig_2 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 0.36 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 1 </td>
   <td> tab_1 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 1.51 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 2 </td>
   <td> tab_2 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 0.48 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 3 </td>
   <td> tab_3 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 0.36 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 4 </td>
   <td> tab_4 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 0.22 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
</tbody>
</table>
</div>
<div class="study-detail" id="study-10-1177-0022002707302790" role="tabpanel">
<h3>Demobilization and Reintegration</h3>
<table class="caption-top table table-sm table-striped small">
 <thead>
  <tr>
   <th> Object </th>
   <th> ID </th>
   <th> Type </th>
   <th> Engine </th>
   <th> Status </th>
   <th> Run OK </th>
   <th> Substantive </th>
   <th> Seconds </th>
   <th> Cap (s) </th>
   <th> Note </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td> Table 2 </td>
   <td> tab_2 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 1.80 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 3 </td>
   <td> tab_3 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 1.30 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 4 </td>
   <td> tab_4 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 0.53 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 5 </td>
   <td> tab_5 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 0.76 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 6 </td>
   <td> tab_6 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> FALSE </td>
   <td> 1.06 </td>
   <td> 120 </td>
   <td> tab_6 published check failed under current display rules </td>
  </tr>
  <tr>
   <td> Table 7 </td>
   <td> tab_7 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 0.81 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 8 </td>
   <td> tab_8 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 2.23 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Appendix </td>
   <td> tab_a </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 0.20 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
</tbody>
</table>
</div>
<div class="study-detail" id="study-10-1111-j-1540-5907-2008-00322-x" role="tabpanel">
<h3>Who Fights? The Determinants of Participation in Civil War</h3>
<table class="caption-top table table-sm table-striped small">
 <thead>
  <tr>
   <th> Object </th>
   <th> ID </th>
   <th> Type </th>
   <th> Engine </th>
   <th> Status </th>
   <th> Run OK </th>
   <th> Substantive </th>
   <th> Seconds </th>
   <th> Cap (s) </th>
   <th> Note </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td> Figure 1 </td>
   <td> fig_1 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 215.50 </td>
   <td> 1800 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 1 </td>
   <td> tab_1 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 2.07 </td>
   <td> 1800 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 2 </td>
   <td> tab_2 </td>
   <td> table </td>
   <td> r </td>
   <td> Failed </td>
   <td> TRUE </td>
   <td> FALSE </td>
   <td> 138.84 </td>
   <td> 1800 </td>
   <td> Table 2 published check failed: |  - t2_SLPP_mnp_abd_coef: expected -0.23, got -0.235491 |  - t2_SLPP_mnp_abd_se: expected 0.33, got 0.324042 |  - t2_SLPP_mnp_vol_se: expected 0.3, got 0.28684 |  - t2_Mende_ruf_logit_se: expected 0.88, got ... </td>
  </tr>
  <tr>
   <td> Table 3 </td>
   <td> tab_3 </td>
   <td> table </td>
   <td> r </td>
   <td> Failed </td>
   <td> TRUE </td>
   <td> FALSE </td>
   <td> 552.03 </td>
   <td> 1800 </td>
   <td> Table 3 published check failed: |  - t3_p1_abd_RUFMONEY_se: expected 0.72, got 0.711334 |  - t3_p1_abd_INTER_se: expected 0.83, got 0.822871 |  - t3_p1_vol_RUFMONEY_coef: expected 2.14, got 2.14695 |  - t3_p1_cdf_MUD_coef: expected 1.58, go... </td>
  </tr>
  <tr>
   <td> Appendix </td>
   <td> tab_a1 </td>
   <td> table </td>
   <td> r </td>
   <td> Failed </td>
   <td> TRUE </td>
   <td> FALSE </td>
   <td> 0.13 </td>
   <td> 1800 </td>
   <td> Appendix published check failed: |  - ta1_MUD_mean: expected 0.42, got 0.438291 |  - ta1_MUD_sd: expected 0.08, got 0.501746 |  - ta1_EDUCATION_sd: expected 0.11, got 0.649979 |  - ta1_SLPP_mean: expected 0.37, got 0.342169 |  - ta1_SLPP_sd... </td>
  </tr>
</tbody>
</table>
</div>
<div class="study-detail" id="study-10-1017-s0003055426101749" role="tabpanel">
<h3>Portraits of Power: Facial Appearance and the Tacit Domain of Political Selection in China</h3>
<table class="caption-top table table-sm table-striped small">
 <thead>
  <tr>
   <th> Object </th>
   <th> ID </th>
   <th> Type </th>
   <th> Engine </th>
   <th> Status </th>
   <th> Run OK </th>
   <th> Substantive </th>
   <th> Seconds </th>
   <th> Cap (s) </th>
   <th> Note </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td> Figure 2 </td>
   <td> fig_2 </td>
   <td> figure </td>
   <td> python </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 9.95 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure 4 </td>
   <td> fig_4 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 0.20 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure 5 </td>
   <td> fig_5 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 0.28 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 1 </td>
   <td> tab_1 </td>
   <td> table </td>
   <td> stata </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 116.84 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 2 </td>
   <td> tab_2 </td>
   <td> table </td>
   <td> stata </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 115.96 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 3 </td>
   <td> tab_3 </td>
   <td> table </td>
   <td> stata </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 106.95 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
</tbody>
</table>
</div>
<div class="study-detail" id="study-10-1017-s0003055421001143" role="tabpanel">
<h3>Sovereignty, Substance, and Public Support for European Courts' Human Rights Rulings</h3>
<table class="caption-top table table-sm table-striped small">
 <thead>
  <tr>
   <th> Object </th>
   <th> ID </th>
   <th> Type </th>
   <th> Engine </th>
   <th> Status </th>
   <th> Run OK </th>
   <th> Substantive </th>
   <th> Seconds </th>
   <th> Cap (s) </th>
   <th> Note </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td> Figure 1 — Treatment summaries </td>
   <td> fig_1 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 4.72 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure 2a — Effect of EC disagreeing with domestic court (H1) </td>
   <td> fig_2a </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 1.76 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure 2b — Effect of EC disagreeing with domestic court, by country </td>
   <td> fig_2b </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 1.87 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure 2c — Effect of EC disagreeing with domestic court, by country (averaged over vignettes) </td>
   <td> fig_2c </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 1.44 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure 3a — H1 heterogeneity by domestic rule-of-law satisfaction </td>
   <td> fig_3a </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 2.81 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure 3b — H1 heterogeneity by domestic rule-of-law satisfaction (UK/Denmark only) </td>
   <td> fig_3b </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 1.95 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure 3c — Difference in EC-disagreement effect by rule-of-law satisfaction (UK/Denmark only) </td>
   <td> fig_3c </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 1.52 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure 4a — Effect of case outcome (H2) </td>
   <td> fig_4a </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 1.39 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure 4b — Difference between case outcome effect and sovereignty effect </td>
   <td> fig_4b </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 1.30 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure 5a — H2 interactions by sympathy toward applicant </td>
   <td> fig_5a </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 2.87 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure 5b — Difference in outcome effect between sympathetic and unsympathetic respondents </td>
   <td> fig_5b </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 1.80 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure 6 — Heterogeneity by nationalism </td>
   <td> fig_6 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 5.61 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure 7 — Heterogeneity by authoritarianism </td>
   <td> fig_7 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 5.54 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 3a — Summary statistics, Deportation vignette </td>
   <td> tab_3a </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 0.83 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 3b — Summary statistics, Quran burning and Eviction vignettes </td>
   <td> tab_3b </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 0.88 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
</tbody>
</table>
</div>
<div class="study-detail" id="study-10-1073-pnas-2618942123" role="tabpanel">
<h3>Digital literacy alters engagement with emotionally manipulative political content on social media</h3>
<table class="caption-top table table-sm table-striped small">
 <thead>
  <tr>
   <th> Object </th>
   <th> ID </th>
   <th> Type </th>
   <th> Engine </th>
   <th> Status </th>
   <th> Run OK </th>
   <th> Substantive </th>
   <th> Seconds </th>
   <th> Cap (s) </th>
   <th> Note </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td> Figure 1 </td>
   <td> fig_1 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 12.84 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure 2 </td>
   <td> fig_2 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 11.55 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure S10 </td>
   <td> fig_s10 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 1.33 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure S11 </td>
   <td> fig_s11 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 0.39 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure S12 </td>
   <td> fig_s12 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 0.34 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure S13 </td>
   <td> fig_s13 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 0.33 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure S14 </td>
   <td> fig_s14 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 5.35 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure S15 </td>
   <td> fig_s15 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 7.60 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure S2 </td>
   <td> fig_s2 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 0.45 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure S3 </td>
   <td> fig_s3 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 20.84 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure S4 </td>
   <td> fig_s4 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 3.90 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure S5 </td>
   <td> fig_s5 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 4.24 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure S6 </td>
   <td> fig_s6 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 2.02 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure S7 </td>
   <td> fig_s7 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 2.50 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure S8 </td>
   <td> fig_s8 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 3.96 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure S9 </td>
   <td> fig_s9 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 3.34 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Key numbers </td>
   <td> key_numbers </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 1.42 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table S1 </td>
   <td> tab_s1 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 2.00 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table S10 </td>
   <td> tab_s10 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 0.34 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table S11 </td>
   <td> tab_s11 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 0.45 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table S12 </td>
   <td> tab_s12 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 0.66 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table S13 </td>
   <td> tab_s13 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 1.86 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table S14 </td>
   <td> tab_s14 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 4.56 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table S3 </td>
   <td> tab_s3 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 0.22 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table S4 experiment sample </td>
   <td> tab_s4_experiment </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 1.11 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table S5 </td>
   <td> tab_s5 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 0.30 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table S6 </td>
   <td> tab_s6 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 0.31 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table S7 </td>
   <td> tab_s7 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 0.29 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table S8 </td>
   <td> tab_s8 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 0.33 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table S9 </td>
   <td> tab_s9 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 0.63 </td>
   <td> 1200 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure 1 </td>
   <td> fig_1 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> NA </td>
   <td> NA </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure 2 </td>
   <td> fig_2 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> NA </td>
   <td> NA </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure S10 </td>
   <td> fig_s10 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> NA </td>
   <td> NA </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure S11 </td>
   <td> fig_s11 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> NA </td>
   <td> NA </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure S12 </td>
   <td> fig_s12 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> NA </td>
   <td> NA </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure S13 </td>
   <td> fig_s13 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> NA </td>
   <td> NA </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure S14 </td>
   <td> fig_s14 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> NA </td>
   <td> NA </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure S15 </td>
   <td> fig_s15 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> NA </td>
   <td> NA </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure S2 </td>
   <td> fig_s2 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> NA </td>
   <td> NA </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure S3 </td>
   <td> fig_s3 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> NA </td>
   <td> NA </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure S4 </td>
   <td> fig_s4 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> NA </td>
   <td> NA </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure S5 </td>
   <td> fig_s5 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> NA </td>
   <td> NA </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure S6 </td>
   <td> fig_s6 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> NA </td>
   <td> NA </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure S7 </td>
   <td> fig_s7 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> NA </td>
   <td> NA </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure S8 </td>
   <td> fig_s8 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> NA </td>
   <td> NA </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Figure S9 </td>
   <td> fig_s9 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> NA </td>
   <td> NA </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Key numbers </td>
   <td> key_numbers </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> NA </td>
   <td> NA </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table S1 </td>
   <td> tab_s1 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> NA </td>
   <td> NA </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table S10 </td>
   <td> tab_s10 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> NA </td>
   <td> NA </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table S11 </td>
   <td> tab_s11 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> NA </td>
   <td> NA </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table S12 </td>
   <td> tab_s12 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> NA </td>
   <td> NA </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table S13 </td>
   <td> tab_s13 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> NA </td>
   <td> NA </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table S14 </td>
   <td> tab_s14 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> NA </td>
   <td> NA </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table S3 </td>
   <td> tab_s3 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> NA </td>
   <td> NA </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table S4 experiment sample </td>
   <td> tab_s4_experiment </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> NA </td>
   <td> NA </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table S5 </td>
   <td> tab_s5 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> NA </td>
   <td> NA </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table S6 </td>
   <td> tab_s6 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> NA </td>
   <td> NA </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table S7 </td>
   <td> tab_s7 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> NA </td>
   <td> NA </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table S8 </td>
   <td> tab_s8 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> NA </td>
   <td> NA </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table S9 </td>
   <td> tab_s9 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> NA </td>
   <td> NA </td>
   <td>  </td>
  </tr>
</tbody>
</table>
</div>
<div class="study-detail" id="study-rep-template" role="tabpanel">
<h3>Minimal folder-backed template study</h3>
<table class="caption-top table table-sm table-striped small">
 <thead>
  <tr>
   <th> Object </th>
   <th> ID </th>
   <th> Type </th>
   <th> Engine </th>
   <th> Status </th>
   <th> Run OK </th>
   <th> Substantive </th>
   <th> Seconds </th>
   <th> Cap (s) </th>
   <th> Note </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td> Simple table </td>
   <td> tab_1 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 0.04 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
</tbody>
</table>
</div>
<div class="study-detail" id="study-rep-10-1017-s0003055403000534-alt-1" role="tabpanel">
<h3>Minimal reanalysis template repo</h3>
<table class="caption-top table table-sm table-striped small">
 <thead>
  <tr>
   <th> Object </th>
   <th> ID </th>
   <th> Type </th>
   <th> Engine </th>
   <th> Status </th>
   <th> Run OK </th>
   <th> Substantive </th>
   <th> Seconds </th>
   <th> Cap (s) </th>
   <th> Note </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td> Table 1 </td>
   <td> tab_1 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 0.11 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
</tbody>
</table>
</div>
<div class="study-detail" id="study-10-1038-s41591-021-01454-y" role="tabpanel">
<h3>COVID-19 vaccine acceptance and hesitancy in low- and middle-income countries</h3>
<table class="caption-top table table-sm table-striped small">
 <thead>
  <tr>
   <th> Object </th>
   <th> ID </th>
   <th> Type </th>
   <th> Engine </th>
   <th> Status </th>
   <th> Run OK </th>
   <th> Substantive </th>
   <th> Seconds </th>
   <th> Cap (s) </th>
   <th> Note </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td> Extended Data Fig. 1 </td>
   <td> ext_fig_1 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 6.31 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Extended Data Fig. 2 </td>
   <td> ext_fig_2 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 27.60 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Fig. 1 </td>
   <td> fig_1 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 3.70 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Fig. 2 </td>
   <td> fig_2 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 3.12 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Fig. 3 </td>
   <td> fig_3 </td>
   <td> figure </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 5.97 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 2 </td>
   <td> tab_2 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 0.11 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
</tbody>
</table>
</div>
<div class="study-detail" id="study-10-1017-s0003055426101622" role="tabpanel">
<h3>Beyond Belief Change: The Persuasive Returns of Targeting Attitude-Relevant Beliefs</h3>
<table class="caption-top table table-sm table-striped small">
 <thead>
  <tr>
   <th> Object </th>
   <th> ID </th>
   <th> Type </th>
   <th> Engine </th>
   <th> Status </th>
   <th> Run OK </th>
   <th> Substantive </th>
   <th> Seconds </th>
   <th> Cap (s) </th>
   <th> Note </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td> Table 1 </td>
   <td> tab_1 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> NA </td>
   <td> 12.86 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
  <tr>
   <td> Table 3 </td>
   <td> tab_3 </td>
   <td> table </td>
   <td> r </td>
   <td> OK </td>
   <td> TRUE </td>
   <td> TRUE </td>
   <td> 3.63 </td>
   <td> 120 </td>
   <td>  </td>
  </tr>
</tbody>
</table>
</div>

## Unsuccessful audits

The pills list unsuccessful jobs by kind: timed out, failed, and skipped. Select a pill to open that table. Other unsuccessful tables stay hidden.

<div class="unsuccessful-pills-wrap">
<div class="unsuccessful-pills" role="tablist" aria-label="Unsuccessful audits">
<button type="button" class="unsuccessful-pill" role="tab" data-unsuccessful-target="unsuccessful-timed-out" aria-controls="unsuccessful-timed-out" aria-selected="false">Timed out</button>
<button type="button" class="unsuccessful-pill" role="tab" data-unsuccessful-target="unsuccessful-failed" aria-controls="unsuccessful-failed" aria-selected="false">Failed</button>
<button type="button" class="unsuccessful-pill" role="tab" data-unsuccessful-target="unsuccessful-skipped" aria-controls="unsuccessful-skipped" aria-selected="false">Skipped</button>
</div>
</div>
<p id="unsuccessful-detail-empty" class="unsuccessful-detail-empty">No unsuccessful table is selected. Choose a pill to open one table at a time.</p>
<div class="unsuccessful-detail" id="unsuccessful-timed-out" role="tabpanel">
<table class="caption-top table table-sm table-striped small">
 <thead>
  <tr>
   <th> Study </th>
   <th> Object </th>
   <th> ID </th>
   <th> Engine </th>
   <th> Seconds </th>
   <th> Cap (s) </th>
   <th> Note </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td> Preventing Rebel Resurgence after Civil War: A Field Experiment in Security and Justice Provision in Rural Colombia </td>
   <td> Table 1 </td>
   <td> tab_1 </td>
   <td> stata </td>
   <td> 1200.08 </td>
   <td> 1200 </td>
   <td> Timed out after 1200 seconds (audit cap; timeout_seconds: 1200) | ! Native call to `processx_wait` failed | Caused by error in `chain_clean_call(...)`: | ! reached elapsed time limit </td>
  </tr>
  <tr>
   <td> Ideological Alignment and Evidence-Based Policy Adoption </td>
   <td> Table 2 </td>
   <td> tab_2 </td>
   <td> stata </td>
   <td> 1200.09 </td>
   <td> 1200 </td>
   <td> Timed out after 1200 seconds (audit cap; timeout_seconds: 1200) | ! Native call to `processx_wait` failed | Caused by error in `chain_clean_call(...)`: | ! reached elapsed time limit </td>
  </tr>
  <tr>
   <td> A Welfare Analysis of Policies Impacting Climate Change </td>
   <td> Figure 1 </td>
   <td> fig_1 </td>
   <td> stata </td>
   <td> 1200.05 </td>
   <td> 1200 </td>
   <td> Timed out after 1200 seconds (audit cap; timeout_seconds: 1200) | ! Native call to `processx_wait` failed | Caused by error in `chain_clean_call(...)`: | ! reached elapsed time limit </td>
  </tr>
  <tr>
   <td> A Welfare Analysis of Policies Impacting Climate Change </td>
   <td> Figure 2 </td>
   <td> fig_2 </td>
   <td> stata </td>
   <td> 1200.09 </td>
   <td> 1200 </td>
   <td> Timed out after 1200 seconds (audit cap; timeout_seconds: 1200) | ! Native call to `processx_wait` failed | Caused by error in `chain_clean_call(...)`: | ! reached elapsed time limit </td>
  </tr>
  <tr>
   <td> A Welfare Analysis of Policies Impacting Climate Change </td>
   <td> Figure 3 </td>
   <td> fig_3 </td>
   <td> stata </td>
   <td> 1200.14 </td>
   <td> 1200 </td>
   <td> Timed out after 1200 seconds (audit cap; timeout_seconds: 1200) | ! Native call to `processx_wait` failed | Caused by error in `chain_clean_call(...)`: | ! reached elapsed time limit </td>
  </tr>
  <tr>
   <td> A Welfare Analysis of Policies Impacting Climate Change </td>
   <td> Figure 6 </td>
   <td> fig_6 </td>
   <td> stata </td>
   <td> 1200.12 </td>
   <td> 1200 </td>
   <td> Timed out after 1200 seconds (audit cap; timeout_seconds: 1200) | ! Native call to `processx_wait` failed | Caused by error in `chain_clean_call(...)`: | ! reached elapsed time limit </td>
  </tr>
  <tr>
   <td> The Colonial Origins of Comparative Development </td>
   <td> Table 3 </td>
   <td> tab_3_stata </td>
   <td> stata </td>
   <td> 1200.07 </td>
   <td> 1200 </td>
   <td> Timed out after 1200 seconds (audit cap; timeout_seconds: 1200) | ! Native call to `processx_wait` failed | Caused by error in `chain_clean_call(...)`: | ! reached elapsed time limit </td>
  </tr>
  <tr>
   <td> The Colonial Origins of Comparative Development </td>
   <td> Table 5 </td>
   <td> tab_5_stata </td>
   <td> stata </td>
   <td> 3525.38 </td>
   <td> 1200 </td>
   <td> Timed out after 1200 seconds (audit cap; timeout_seconds: 1200) | ! Native call to `processx_wait` failed | Caused by error in `chain_clean_call(...)`: | ! reached elapsed time limit </td>
  </tr>
  <tr>
   <td> The Colonial Origins of Comparative Development </td>
   <td> Table 6 </td>
   <td> tab_6_stata </td>
   <td> stata </td>
   <td> 1200.31 </td>
   <td> 1200 </td>
   <td> Timed out after 1200 seconds (audit cap; timeout_seconds: 1200) | ! Native call to `processx_wait` failed | Caused by error in `chain_clean_call(...)`: | ! reached elapsed time limit </td>
  </tr>
  <tr>
   <td> The Colonial Origins of Comparative Development </td>
   <td> Table 8 </td>
   <td> tab_8_stata </td>
   <td> stata </td>
   <td> 1200.38 </td>
   <td> 1200 </td>
   <td> Timed out after 1200 seconds (audit cap; timeout_seconds: 1200) | ! Native call to `processx_wait` failed | Caused by error in `chain_clean_call(...)`: | ! reached elapsed time limit </td>
  </tr>
</tbody>
</table>
</div>
<div class="unsuccessful-detail" id="unsuccessful-failed" role="tabpanel">
<table class="caption-top table table-sm table-striped small">
 <thead>
  <tr>
   <th> Study </th>
   <th> Object </th>
   <th> ID </th>
   <th> Engine </th>
   <th> Status </th>
   <th> Substantive </th>
   <th> Seconds </th>
   <th> Cap (s) </th>
   <th> Note </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td> Preventing Rebel Resurgence after Civil War: A Field Experiment in Security and Justice Provision in Rural Colombia </td>
   <td> Table 1 </td>
   <td> tab_1 </td>
   <td> stata </td>
   <td> Timed out </td>
   <td> NA </td>
   <td> 1200.08 </td>
   <td> 1200 </td>
   <td> Timed out after 1200 seconds (audit cap; timeout_seconds: 1200) | ! Native call to `processx_wait` failed | Caused by error in `chain_clean_call(...)`: | ! reached elapsed time limit </td>
  </tr>
  <tr>
   <td> Who Fights? The Determinants of Participation in Civil War </td>
   <td> Table 2 </td>
   <td> tab_2 </td>
   <td> r </td>
   <td> Failed </td>
   <td> FALSE </td>
   <td> 138.84 </td>
   <td> 1800 </td>
   <td> Table 2 published check failed: |  - t2_SLPP_mnp_abd_coef: expected -0.23, got -0.235491 |  - t2_SLPP_mnp_abd_se: expected 0.33, got 0.324042 |  - t2_SLPP_mnp_vol_se: expected 0.3, got 0.28684 |  - t2_Mende_ruf_logit_se: expected 0.88, got ... </td>
  </tr>
  <tr>
   <td> Who Fights? The Determinants of Participation in Civil War </td>
   <td> Table 3 </td>
   <td> tab_3 </td>
   <td> r </td>
   <td> Failed </td>
   <td> FALSE </td>
   <td> 552.03 </td>
   <td> 1800 </td>
   <td> Table 3 published check failed: |  - t3_p1_abd_RUFMONEY_se: expected 0.72, got 0.711334 |  - t3_p1_abd_INTER_se: expected 0.83, got 0.822871 |  - t3_p1_vol_RUFMONEY_coef: expected 2.14, got 2.14695 |  - t3_p1_cdf_MUD_coef: expected 1.58, go... </td>
  </tr>
  <tr>
   <td> Who Fights? The Determinants of Participation in Civil War </td>
   <td> Appendix </td>
   <td> tab_a1 </td>
   <td> r </td>
   <td> Failed </td>
   <td> FALSE </td>
   <td> 0.13 </td>
   <td> 1800 </td>
   <td> Appendix published check failed: |  - ta1_MUD_mean: expected 0.42, got 0.438291 |  - ta1_MUD_sd: expected 0.08, got 0.501746 |  - ta1_EDUCATION_sd: expected 0.11, got 0.649979 |  - ta1_SLPP_mean: expected 0.37, got 0.342169 |  - ta1_SLPP_sd... </td>
  </tr>
  <tr>
   <td> Ideological Alignment and Evidence-Based Policy Adoption </td>
   <td> Table 2 </td>
   <td> tab_2 </td>
   <td> stata </td>
   <td> Timed out </td>
   <td> NA </td>
   <td> 1200.09 </td>
   <td> 1200 </td>
   <td> Timed out after 1200 seconds (audit cap; timeout_seconds: 1200) | ! Native call to `processx_wait` failed | Caused by error in `chain_clean_call(...)`: | ! reached elapsed time limit </td>
  </tr>
  <tr>
   <td> A Welfare Analysis of Policies Impacting Climate Change </td>
   <td> Figure 1 </td>
   <td> fig_1 </td>
   <td> stata </td>
   <td> Timed out </td>
   <td> NA </td>
   <td> 1200.05 </td>
   <td> 1200 </td>
   <td> Timed out after 1200 seconds (audit cap; timeout_seconds: 1200) | ! Native call to `processx_wait` failed | Caused by error in `chain_clean_call(...)`: | ! reached elapsed time limit </td>
  </tr>
  <tr>
   <td> A Welfare Analysis of Policies Impacting Climate Change </td>
   <td> Figure 2 </td>
   <td> fig_2 </td>
   <td> stata </td>
   <td> Timed out </td>
   <td> NA </td>
   <td> 1200.09 </td>
   <td> 1200 </td>
   <td> Timed out after 1200 seconds (audit cap; timeout_seconds: 1200) | ! Native call to `processx_wait` failed | Caused by error in `chain_clean_call(...)`: | ! reached elapsed time limit </td>
  </tr>
  <tr>
   <td> A Welfare Analysis of Policies Impacting Climate Change </td>
   <td> Figure 3 </td>
   <td> fig_3 </td>
   <td> stata </td>
   <td> Timed out </td>
   <td> NA </td>
   <td> 1200.14 </td>
   <td> 1200 </td>
   <td> Timed out after 1200 seconds (audit cap; timeout_seconds: 1200) | ! Native call to `processx_wait` failed | Caused by error in `chain_clean_call(...)`: | ! reached elapsed time limit </td>
  </tr>
  <tr>
   <td> A Welfare Analysis of Policies Impacting Climate Change </td>
   <td> Figure 6 </td>
   <td> fig_6 </td>
   <td> stata </td>
   <td> Timed out </td>
   <td> NA </td>
   <td> 1200.12 </td>
   <td> 1200 </td>
   <td> Timed out after 1200 seconds (audit cap; timeout_seconds: 1200) | ! Native call to `processx_wait` failed | Caused by error in `chain_clean_call(...)`: | ! reached elapsed time limit </td>
  </tr>
  <tr>
   <td> The Colonial Origins of Comparative Development </td>
   <td> Table 3 </td>
   <td> tab_3_stata </td>
   <td> stata </td>
   <td> Timed out </td>
   <td> NA </td>
   <td> 1200.07 </td>
   <td> 1200 </td>
   <td> Timed out after 1200 seconds (audit cap; timeout_seconds: 1200) | ! Native call to `processx_wait` failed | Caused by error in `chain_clean_call(...)`: | ! reached elapsed time limit </td>
  </tr>
  <tr>
   <td> The Colonial Origins of Comparative Development </td>
   <td> Table 5 </td>
   <td> tab_5_stata </td>
   <td> stata </td>
   <td> Timed out </td>
   <td> NA </td>
   <td> 3525.38 </td>
   <td> 1200 </td>
   <td> Timed out after 1200 seconds (audit cap; timeout_seconds: 1200) | ! Native call to `processx_wait` failed | Caused by error in `chain_clean_call(...)`: | ! reached elapsed time limit </td>
  </tr>
  <tr>
   <td> The Colonial Origins of Comparative Development </td>
   <td> Table 6 </td>
   <td> tab_6_stata </td>
   <td> stata </td>
   <td> Timed out </td>
   <td> NA </td>
   <td> 1200.31 </td>
   <td> 1200 </td>
   <td> Timed out after 1200 seconds (audit cap; timeout_seconds: 1200) | ! Native call to `processx_wait` failed | Caused by error in `chain_clean_call(...)`: | ! reached elapsed time limit </td>
  </tr>
  <tr>
   <td> The Colonial Origins of Comparative Development </td>
   <td> Table 8 </td>
   <td> tab_8_stata </td>
   <td> stata </td>
   <td> Timed out </td>
   <td> NA </td>
   <td> 1200.38 </td>
   <td> 1200 </td>
   <td> Timed out after 1200 seconds (audit cap; timeout_seconds: 1200) | ! Native call to `processx_wait` failed | Caused by error in `chain_clean_call(...)`: | ! reached elapsed time limit </td>
  </tr>
</tbody>
</table>
</div>
<div class="unsuccessful-detail" id="unsuccessful-skipped" role="tabpanel">
<table class="caption-top table table-sm table-striped small">
 <thead>
  <tr>
   <th> Study </th>
   <th> Object </th>
   <th> ID </th>
   <th> Engine </th>
   <th> Reason </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td> Ideological Alignment and Evidence-Based Policy Adoption </td>
   <td> Table H.1 </td>
   <td> tab_h1 </td>
   <td> stata </td>
   <td> Table H.1 not available because of proprietary data </td>
  </tr>
  <tr>
   <td> Public support for global vaccine sharing in the COVID-19 pandemic: Evidence from Germany </td>
   <td> Build wave 4 conjoint and wave 2 survey data </td>
   <td> prep_data </td>
   <td> r </td>
   <td> Build wave 4 conjoint and wave 2 survey data not available because of missing data </td>
  </tr>
</tbody>
</table>
</div>

## Deviation memos

Study repos may keep `notes/mismatches.md` with explained and unexplained deviations, each split into major and minor deviations. The notes below are copies of those memos.

<h3 id="deviation-memo-10-1017_pan-2016-6">Combining Double Sampling and Bounds to Address Nonignorable Missing Outcomes in Randomized Experiments</h3>
<p><a href="notes/10.1017_pan.2016.6.html">Open memo</a></p>
<h3>Explained deviations</h3>
<h4>Major deviations</h4>
<p>None.</p>
<h4>Minor deviations</h4>
<p>The published article has errata for prose, labels, and bibliography. The maintained rewrite matches the published table and figure numbers. Three printed quantities round to the published digits: Figure 2 and the text report delta star as 0.07, and the text reports a 0.65 reduction.</p>
<h3>Unexplained deviations</h3>
<h4>Major deviations</h4>
<p>None.</p>
<h4>Minor deviations</h4>
<p>None.</p>
<h3 id="deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</h3>
<p><a href="notes/10.1111_j.1540-5907.2008.00322.x.html">Open memo</a></p>
<h3>Explained deviations</h3>
<h4>Major deviations</h4>
<p>None.</p>
<h4>Minor deviations</h4>
<p>Table 1 reports eight self-reported reasons for joining. The posted analysis file stores only the abduction item, so the other Table 1 shares cannot be reconstructed from `RECRUIT_SIMPLE.dta`. The table prints those cells as missing. N and the abduction shares match the published table.</p>
<p>The multinomial-probit models add the posted `0.001` jitter to `RUFFRIENDS` before estimation. Stata and R do not share a random-number stream, so the friends coefficients and some nearby multinomial-probit cells differ from the published Table 2 values.</p>
<p>The appendix summary statistics have several published errors. The minimum and maximum for Offered Money and Felt Safer in Group are swapped. Infant Mortality is printed with range 0 to 1; in the file the range is 0.14 to 0.52. The published standard deviation column appears to record standard errors rather than standard deviations. The replication reports the weighted means and standard deviations, and adds a grey column of standard errors. These errors do not change the substantive conclusions. The paper uses the summary statistics only to note that the noncombatant sample is 65 percent male, and that share is 65 percent in the posted file.</p>
<h3>Unexplained deviations</h3>
<h4>Major deviations</h4>
<p>Table 3 CDF money-interaction panels do not match the published coefficients when the posted `simple.do` specification is estimated on `RECRUIT_SIMPLE.dta`. Panel I CDF interaction is near zero in the reconstruction and positive in the article. Panel IV CDF safety interactions match the published table.</p>
<h4>Minor deviations</h4>
<ul>
<li>Several Table 2 standard errors differ from the published values at the printed digits, including the CDF money standard error.</li>
<li>Figure 1 is reconstructed as the published scatter of 10,000 simulated first differences. The article does not tabulate those draws, and the R jitter stream differs from Stata.</li>
</ul>
<h3 id="deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</h3>
<p><a href="notes/10.1177_0022002705277545.html">Open memo</a></p>
<h3>Explained deviations</h3>
<h4>Major deviations</h4>
<p>None.</p>
<h4>Minor deviations</h4>
<p>Table 3 equation IX is reported in the paper with computational problems (note a). The R translation hits the same singularity and displays the unstable diamond cells as missing.</p>
<p>Table 5 deviations for the Fearon-Laitin variables appear because the published summary statistics match a broader Fearon-Laitin 1960-1999 sample rather than the posted analysis file:</p>
<ul>
<li>Published GDP max 66.74 matches Fearon-Laitin 1960-1999 lagged GDP (66.735). The posted analysis file max is 53.90.</li>
<li>Published Polity mean -0.58 matches Fearon-Laitin 1960-1999 lagged Polity (-0.589). The posted analysis file Polity mean is -0.44.</li>
<li>Published GDP mean 3.96 is close to the Fearon-Laitin 1960-1999 mean (3.95) and differs from the posted analysis file mean (3.93).</li>
</ul>
<h3>Unexplained deviations</h3>
<h4>Major deviations</h4>
<p>None.</p>
<h4>Minor deviations</h4>
<ul>
<li>Table 3 equation IX Weberian coefficient and z-statistic differ from the published values.</li>
<li>Table 5 oil, diamond, agriculture, and Weberian summary cells differ from the posted analysis file. These variables are not in the Fearon-Laitin replication file.</li>
</ul>
<h3 id="deviation-memo-10-1177_0022002707302790">Demobilization and Reintegration</h3>
<p><a href="notes/10.1177_0022002707302790.html">Open memo</a></p>
<h3>Explained deviations</h3>
<h4>Major deviations</h4>
<p>None.</p>
<h4>Minor deviations</h4>
<p>None.</p>
<h3>Unexplained deviations</h3>
<h4>Major deviations</h4>
<p>None.</p>
<h4>Minor deviations</h4>
<p>Table 6 marginal effects and observation counts for the DDR main terms and interaction terms match the published table. Several published z-statistics differ from the R reconstruction by more than one unit in the last printed place:</p>
<ul>
<li>Column 1 Distrust x DDR and Dissatisfaction x DDR</li>
<li>Column 2 Enter DDR and Dissatisfaction x DDR</li>
<li>Column 4 Enter DDR</li>
<li>Column 5 Distrust x DDR and Dissatisfaction x DDR</li>
<li>Column 6 Completed DDR and Dissatisfaction x DDR</li>
<li>Column 7 Distrust x DDR</li>
<li>Column 8 Distrust x DDR and Dissatisfaction x DDR</li>
</ul>
<p>Five published appendix cells differ at the printed digits:</p>
<ul>
<li>Educated mean 1.08, replication 1.07</li>
<li>Officer standard deviation 0.32, replication 0.33</li>
<li>Abusiveness mean 0.20, replication 0.19</li>
<li>Community suffering maximum 0.53, replication 0.54</li>
<li>Share demobilized standard deviation 0.17, replication 0.16</li>
</ul>
<p>The Educated and Abusiveness means are in the audited set and stay within the recorded slack. The other three appendix cells are not in the current truth table. These appendix differences are still standard deviations, not standard errors.</p>
<h3 id="deviation-memo-10-1257_aer-91-5-1369">The Colonial Origins of Comparative Development</h3>
<p><a href="notes/10.1257_aer.91.5.1369.html">Open memo</a></p>
<h3>Explained deviations</h3>
<h4>Major deviations</h4>
<p>None.</p>
<h4>Minor deviations</h4>
<p>The R Table 2 display reports HC1 standard errors. The published Table 2 standard errors match the classical OLS standard errors. Columns (1) and (7) display 0.029, which prints as 0.03, while the paper prints 0.04. The classical standard errors for those two columns round to 0.04. The substantive check uses the classical standard errors and matches the published table.</p>
<h3>Unexplained deviations</h3>
<h4>Major deviations</h4>
<p>None.</p>
<h4>Minor deviations</h4>
<p>None.</p>
<h3 id="deviation-memo-10-1561_100-00016112">The Long-lasting Effects of Newspaper Op-Eds on Public Opinion</h3>
<p><a href="notes/10.1561_100.00016112.html">Open memo</a></p>
<h3>Explained deviations</h3>
<h4>Major deviations</h4>
<p>None.</p>
<h4>Minor deviations</h4>
<p>The published article has text corrections recorded in the study errata. The rewrite reports 3,571 Mechanical Turk subjects rather than 3,567, 2,181 completed elite surveys rather than 2,169, and 1,358 Wave 2 elite responses rather than 1,349. The elite reading-time sentence, the elite significance threshold, the non-target cell count, and the discussion effect range are also corrected in the errata. Table labels and bibliography entries have further published corrections. The replication tables follow the rewrite.</p>
<h3>Unexplained deviations</h3>
<h4>Major deviations</h4>
<p>None.</p>
<h4>Minor deviations</h4>
<p>None.</p>

## Coefficient checks

The table lists audited numbers that differ from the printed paper after rounding, or that move past the recorded tolerance. Default pass remains printed digits or recorded slack. A printed-digit mismatch can still pass when the recorded slack covers the gap; a gap inside printed rounding can still fail if it exceeds that slack.

<p>784 audited claim(s); 211 printed-digit deviation(s); 92 deviation(s) past recorded tolerance.</p>
<table class="caption-top table table-sm table-striped small">
 <thead>
  <tr>
   <th style="text-align:left;"> Study </th>
   <th style="text-align:left;"> Exhibit </th>
   <th style="text-align:left;"> Claim </th>
   <th style="text-align:left;"> Statistic </th>
   <th style="text-align:right;"> Published </th>
   <th style="text-align:right;"> Displayed </th>
   <th style="text-align:left;"> Printed digits </th>
   <th style="text-align:left;"> Within tolerance </th>
  </tr>
 </thead>
<tbody>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_cdf_n </td>
   <td style="text-align:left;"> nobs </td>
   <td style="text-align:right;"> 689.0000000 </td>
   <td style="text-align:right;"> NA </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_CONST_cdf_logit_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 3.4500000 </td>
   <td style="text-align:right;"> 3.580 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_CONST_mnp_abd_coef </td>
   <td style="text-align:left;"> coef </td>
   <td style="text-align:right;"> -5.5000000 </td>
   <td style="text-align:right;"> -5.520 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_CONST_mnp_abd_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 1.6400000 </td>
   <td style="text-align:right;"> 1.620 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_CONST_mnp_vol_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 1.6000000 </td>
   <td style="text-align:right;"> 1.580 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_FREETOWN_mnp_abd_coef </td>
   <td style="text-align:left;"> coef </td>
   <td style="text-align:right;"> -0.0520000 </td>
   <td style="text-align:right;"> -0.047 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_FRIENDS_mnp_abd_coef </td>
   <td style="text-align:left;"> coef </td>
   <td style="text-align:right;"> -3.1000000 </td>
   <td style="text-align:right;"> -2.990 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_FRIENDS_mnp_abd_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 0.6800000 </td>
   <td style="text-align:right;"> 0.710 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_INFMORT_mnp_abd_coef </td>
   <td style="text-align:left;"> coef </td>
   <td style="text-align:right;"> 5.1250000 </td>
   <td style="text-align:right;"> 5.177 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_INFMORT_mnp_abd_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 5.1400000 </td>
   <td style="text-align:right;"> 5.090 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_INFMORT_mnp_vol_coef </td>
   <td style="text-align:left;"> coef </td>
   <td style="text-align:right;"> 9.8200000 </td>
   <td style="text-align:right;"> 9.840 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_INFMORT_mnp_vol_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 4.1200000 </td>
   <td style="text-align:right;"> 4.080 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_INFMORT_ruf_logit_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 6.7500000 </td>
   <td style="text-align:right;"> 6.730 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_Mende_mnp_vol_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 0.4500000 </td>
   <td style="text-align:right;"> 0.446 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_MONEY_cdf_logit_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 0.6500000 </td>
   <td style="text-align:right;"> 0.670 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_SAFER_mnp_vol_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 0.2120000 </td>
   <td style="text-align:right;"> 0.210 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_p1_cdf_CDFMONEY_coef </td>
   <td style="text-align:left;"> coef </td>
   <td style="text-align:right;"> 3.0300000 </td>
   <td style="text-align:right;"> 3.200 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_p1_cdf_CDFMONEY_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 1.0400000 </td>
   <td style="text-align:right;"> 1.110 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_p1_cdf_INTER_coef </td>
   <td style="text-align:left;"> coef </td>
   <td style="text-align:right;"> 0.3200000 </td>
   <td style="text-align:right;"> -0.020 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_p1_cdf_MUD_coef </td>
   <td style="text-align:left;"> coef </td>
   <td style="text-align:right;"> 1.5800000 </td>
   <td style="text-align:right;"> 1.610 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_p2_cdf_CDFMONEY_coef </td>
   <td style="text-align:left;"> coef </td>
   <td style="text-align:right;"> 2.1000000 </td>
   <td style="text-align:right;"> 2.320 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_p2_cdf_CDFMONEY_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 0.9200000 </td>
   <td style="text-align:right;"> 0.940 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_p2_cdf_INTER_coef </td>
   <td style="text-align:left;"> coef </td>
   <td style="text-align:right;"> 1.5300000 </td>
   <td style="text-align:right;"> 1.180 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_p2_cdf_INTER_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 0.9300000 </td>
   <td style="text-align:right;"> 0.880 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_p3_cdf_CDFsafer_coef </td>
   <td style="text-align:left;"> coef </td>
   <td style="text-align:right;"> 2.4100000 </td>
   <td style="text-align:right;"> 2.390 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_p3_cdf_INTER_coef </td>
   <td style="text-align:left;"> coef </td>
   <td style="text-align:right;"> -0.1000000 </td>
   <td style="text-align:right;"> -0.060 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_p3_cdf_MUD_coef </td>
   <td style="text-align:left;"> coef </td>
   <td style="text-align:right;"> 1.8500000 </td>
   <td style="text-align:right;"> 1.760 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_p3_vol_INTER_coef </td>
   <td style="text-align:left;"> coef </td>
   <td style="text-align:right;"> -0.0100000 </td>
   <td style="text-align:right;"> 0.010 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_a1 </td>
   <td style="text-align:left;"> ta1_age2_sd </td>
   <td style="text-align:left;"> sd </td>
   <td style="text-align:right;"> 0.1100000 </td>
   <td style="text-align:right;"> 1.140 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_a1 </td>
   <td style="text-align:left;"> ta1_EDUCATION_sd </td>
   <td style="text-align:left;"> sd </td>
   <td style="text-align:right;"> 0.1100000 </td>
   <td style="text-align:right;"> 0.650 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_a1 </td>
   <td style="text-align:left;"> ta1_FARMER_sd </td>
   <td style="text-align:left;"> sd </td>
   <td style="text-align:right;"> 0.0300000 </td>
   <td style="text-align:right;"> 0.250 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_a1 </td>
   <td style="text-align:left;"> ta1_FREETOWN_mean </td>
   <td style="text-align:left;"> mean </td>
   <td style="text-align:right;"> 0.2300000 </td>
   <td style="text-align:right;"> 0.300 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_a1 </td>
   <td style="text-align:left;"> ta1_FREETOWN_sd </td>
   <td style="text-align:left;"> sd </td>
   <td style="text-align:right;"> 0.0800000 </td>
   <td style="text-align:right;"> 0.460 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_a1 </td>
   <td style="text-align:left;"> ta1_gender_mean </td>
   <td style="text-align:left;"> mean </td>
   <td style="text-align:right;"> 0.6700000 </td>
   <td style="text-align:right;"> 0.640 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_a1 </td>
   <td style="text-align:left;"> ta1_gender_sd </td>
   <td style="text-align:left;"> sd </td>
   <td style="text-align:right;"> 0.0300000 </td>
   <td style="text-align:right;"> 0.490 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_a1 </td>
   <td style="text-align:left;"> ta1_INF_MORT_sd </td>
   <td style="text-align:left;"> sd </td>
   <td style="text-align:right;"> 0.0040000 </td>
   <td style="text-align:right;"> 0.030 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_a1 </td>
   <td style="text-align:left;"> ta1_Mende_sd </td>
   <td style="text-align:left;"> sd </td>
   <td style="text-align:right;"> 0.1300000 </td>
   <td style="text-align:right;"> 0.470 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_a1 </td>
   <td style="text-align:left;"> ta1_MUD_mean </td>
   <td style="text-align:left;"> mean </td>
   <td style="text-align:right;"> 0.4200000 </td>
   <td style="text-align:right;"> 0.440 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_a1 </td>
   <td style="text-align:left;"> ta1_MUD_sd </td>
   <td style="text-align:left;"> sd </td>
   <td style="text-align:right;"> 0.0800000 </td>
   <td style="text-align:right;"> 0.500 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_a1 </td>
   <td style="text-align:left;"> ta1_NOPARTY_mean </td>
   <td style="text-align:left;"> mean </td>
   <td style="text-align:right;"> 0.2800000 </td>
   <td style="text-align:right;"> 0.310 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_a1 </td>
   <td style="text-align:left;"> ta1_NOPARTY_sd </td>
   <td style="text-align:left;"> sd </td>
   <td style="text-align:right;"> 0.0700000 </td>
   <td style="text-align:right;"> 0.470 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_a1 </td>
   <td style="text-align:left;"> ta1_pctvillaccessfootboat_mean </td>
   <td style="text-align:left;"> mean </td>
   <td style="text-align:right;"> 28.4700000 </td>
   <td style="text-align:right;"> 27.930 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_a1 </td>
   <td style="text-align:left;"> ta1_pctvillaccessfootboat_sd </td>
   <td style="text-align:left;"> sd </td>
   <td style="text-align:right;"> 2.1000000 </td>
   <td style="text-align:right;"> 17.670 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_a1 </td>
   <td style="text-align:left;"> ta1_RUFFRIENDS_mean </td>
   <td style="text-align:left;"> mean </td>
   <td style="text-align:right;"> 0.1700000 </td>
   <td style="text-align:right;"> 0.050 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_a1 </td>
   <td style="text-align:left;"> ta1_RUFFRIENDS_sd </td>
   <td style="text-align:left;"> sd </td>
   <td style="text-align:right;"> 0.0300000 </td>
   <td style="text-align:right;"> 0.210 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_a1 </td>
   <td style="text-align:left;"> ta1_RUFMONEY_max </td>
   <td style="text-align:left;"> max </td>
   <td style="text-align:right;"> 3.0000000 </td>
   <td style="text-align:right;"> 1.000 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_a1 </td>
   <td style="text-align:left;"> ta1_RUFMONEY_mean </td>
   <td style="text-align:left;"> mean </td>
   <td style="text-align:right;"> 0.1400000 </td>
   <td style="text-align:right;"> 0.030 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_a1 </td>
   <td style="text-align:left;"> ta1_RUFMONEY_min </td>
   <td style="text-align:left;"> min </td>
   <td style="text-align:right;"> 1.0000000 </td>
   <td style="text-align:right;"> 0.000 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_a1 </td>
   <td style="text-align:left;"> ta1_RUFMONEY_sd </td>
   <td style="text-align:left;"> sd </td>
   <td style="text-align:right;"> 0.0700000 </td>
   <td style="text-align:right;"> 0.170 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_a1 </td>
   <td style="text-align:left;"> ta1_RUFsafer_max </td>
   <td style="text-align:left;"> max </td>
   <td style="text-align:right;"> 1.0000000 </td>
   <td style="text-align:right;"> 3.000 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_a1 </td>
   <td style="text-align:left;"> ta1_RUFsafer_mean </td>
   <td style="text-align:left;"> mean </td>
   <td style="text-align:right;"> 1.3900000 </td>
   <td style="text-align:right;"> 1.740 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_a1 </td>
   <td style="text-align:left;"> ta1_RUFsafer_min </td>
   <td style="text-align:left;"> min </td>
   <td style="text-align:right;"> 0.0000000 </td>
   <td style="text-align:right;"> 1.000 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_a1 </td>
   <td style="text-align:left;"> ta1_RUFsafer_sd </td>
   <td style="text-align:left;"> sd </td>
   <td style="text-align:right;"> 0.0600000 </td>
   <td style="text-align:right;"> 0.610 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_a1 </td>
   <td style="text-align:left;"> ta1_SLPP_mean </td>
   <td style="text-align:left;"> mean </td>
   <td style="text-align:right;"> 0.3700000 </td>
   <td style="text-align:right;"> 0.340 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_a1 </td>
   <td style="text-align:left;"> ta1_SLPP_sd </td>
   <td style="text-align:left;"> sd </td>
   <td style="text-align:right;"> 0.1000000 </td>
   <td style="text-align:right;"> 0.480 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_a1 </td>
   <td style="text-align:left;"> ta1_STUDENT_mean </td>
   <td style="text-align:left;"> mean </td>
   <td style="text-align:right;"> 0.3700000 </td>
   <td style="text-align:right;"> 0.420 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_a1 </td>
   <td style="text-align:left;"> ta1_STUDENT_sd </td>
   <td style="text-align:left;"> sd </td>
   <td style="text-align:right;"> 0.0700000 </td>
   <td style="text-align:right;"> 0.500 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_ACCESS_mnp_abd_coef </td>
   <td style="text-align:left;"> coef </td>
   <td style="text-align:right;"> -0.0020000 </td>
   <td style="text-align:right;"> -0.003 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_AGE_cdf_logit_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 1.2200000 </td>
   <td style="text-align:right;"> 1.230 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_AGE_mnp_abd_coef </td>
   <td style="text-align:left;"> coef </td>
   <td style="text-align:right;"> 0.0300000 </td>
   <td style="text-align:right;"> 0.040 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_AGE_mnp_abd_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 0.5700000 </td>
   <td style="text-align:right;"> 0.560 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_AGE_mnp_vol_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 0.6800000 </td>
   <td style="text-align:right;"> 0.670 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_AGE_ruf_logit_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 1.2100000 </td>
   <td style="text-align:right;"> 1.200 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_AGESQ_mnp_abd_coef </td>
   <td style="text-align:left;"> coef </td>
   <td style="text-align:right;"> -0.0470000 </td>
   <td style="text-align:right;"> -0.048 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_CONST_ruf_logit_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 3.1600000 </td>
   <td style="text-align:right;"> 3.170 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_FARMER_cdf_logit_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 0.4700000 </td>
   <td style="text-align:right;"> 0.460 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_FARMER_mnp_vol_coef </td>
   <td style="text-align:left;"> coef </td>
   <td style="text-align:right;"> -0.6400000 </td>
   <td style="text-align:right;"> -0.630 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_FARMER_mnp_vol_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 0.3900000 </td>
   <td style="text-align:right;"> 0.380 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_FREETOWN_ruf_logit_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 0.7300000 </td>
   <td style="text-align:right;"> 0.720 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_FRIENDS_mnp_vol_coef </td>
   <td style="text-align:left;"> coef </td>
   <td style="text-align:right;"> 3.0900000 </td>
   <td style="text-align:right;"> 3.080 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_FRIENDS_mnp_vol_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 0.4400000 </td>
   <td style="text-align:right;"> 0.430 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_FRIENDS_ruf_logit_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 0.9000000 </td>
   <td style="text-align:right;"> 0.890 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_INFMORT_cdf_logit_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 6.0700000 </td>
   <td style="text-align:right;"> 6.080 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_MALE_cdf_logit_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 0.9000000 </td>
   <td style="text-align:right;"> 0.890 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_Mende_ruf_logit_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 0.8800000 </td>
   <td style="text-align:right;"> 0.870 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_MONEY_mnp_vol_coef </td>
   <td style="text-align:left;"> coef </td>
   <td style="text-align:right;"> 0.7800000 </td>
   <td style="text-align:right;"> 0.790 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_NOPARTY_cdf_logit_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 0.5100000 </td>
   <td style="text-align:right;"> 0.500 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_SAFER_ruf_logit_coef </td>
   <td style="text-align:left;"> coef </td>
   <td style="text-align:right;"> -0.5600000 </td>
   <td style="text-align:right;"> -0.550 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_SLPP_mnp_abd_coef </td>
   <td style="text-align:left;"> coef </td>
   <td style="text-align:right;"> -0.2300000 </td>
   <td style="text-align:right;"> -0.240 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_SLPP_mnp_abd_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 0.3300000 </td>
   <td style="text-align:right;"> 0.320 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_SLPP_mnp_vol_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 0.3000000 </td>
   <td style="text-align:right;"> 0.290 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_STUDENT_mnp_vol_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 0.2800000 </td>
   <td style="text-align:right;"> 0.270 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_STUDENT_ruf_logit_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 0.5500000 </td>
   <td style="text-align:right;"> 0.540 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_p1_abd_INTER_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 0.8300000 </td>
   <td style="text-align:right;"> 0.820 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_p1_abd_RUFMONEY_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 0.7200000 </td>
   <td style="text-align:right;"> 0.710 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_p1_cdf_INTER_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 1.4600000 </td>
   <td style="text-align:right;"> 1.450 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_p1_vol_RUFMONEY_coef </td>
   <td style="text-align:left;"> coef </td>
   <td style="text-align:right;"> 2.1400000 </td>
   <td style="text-align:right;"> 2.150 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_p2_vol_EDUCATION_coef </td>
   <td style="text-align:left;"> coef </td>
   <td style="text-align:right;"> 0.4500000 </td>
   <td style="text-align:right;"> 0.460 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_p2_vol_RUFMONEY_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 0.6700000 </td>
   <td style="text-align:right;"> 0.660 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_p3_abd_MUD_coef </td>
   <td style="text-align:left;"> coef </td>
   <td style="text-align:right;"> 0.8500000 </td>
   <td style="text-align:right;"> 0.860 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_p3_abd_MUD_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 0.7100000 </td>
   <td style="text-align:right;"> 0.700 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_p3_vol_INTER_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 0.3200000 </td>
   <td style="text-align:right;"> 0.330 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_p3_vol_RUFsafer_coef </td>
   <td style="text-align:left;"> coef </td>
   <td style="text-align:right;"> 0.9700000 </td>
   <td style="text-align:right;"> 0.980 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_p3_vol_RUFsafer_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 0.3400000 </td>
   <td style="text-align:right;"> 0.330 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_p4_abd_EDUCATION_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 0.4500000 </td>
   <td style="text-align:right;"> 0.440 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_p4_cdf_CDFsafer_coef </td>
   <td style="text-align:left;"> coef </td>
   <td style="text-align:right;"> 3.0900000 </td>
   <td style="text-align:right;"> 3.100 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_p4_cdf_INTER_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 0.3500000 </td>
   <td style="text-align:right;"> 0.340 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_p4_vol_EDUCATION_coef </td>
   <td style="text-align:left;"> coef </td>
   <td style="text-align:right;"> 0.8200000 </td>
   <td style="text-align:right;"> 0.830 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_p4_vol_EDUCATION_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 0.4800000 </td>
   <td style="text-align:right;"> 0.470 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_a1 </td>
   <td style="text-align:left;"> ta1_age2_mean </td>
   <td style="text-align:left;"> mean </td>
   <td style="text-align:right;"> 3.3000000 </td>
   <td style="text-align:right;"> 3.240 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_a1 </td>
   <td style="text-align:left;"> ta1_age2_min </td>
   <td style="text-align:left;"> min </td>
   <td style="text-align:right;"> 1.5000000 </td>
   <td style="text-align:right;"> 1.400 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_a1 </td>
   <td style="text-align:left;"> ta1_INF_MORT_max </td>
   <td style="text-align:left;"> max </td>
   <td style="text-align:right;"> 1.0000000 </td>
   <td style="text-align:right;"> 0.520 </td>
   <td style="text-align:left;"> TRUE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_a1 </td>
   <td style="text-align:left;"> ta1_INF_MORT_min </td>
   <td style="text-align:left;"> min </td>
   <td style="text-align:right;"> 0.0000000 </td>
   <td style="text-align:right;"> 0.140 </td>
   <td style="text-align:left;"> TRUE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1111_j-1540-5907-2008-00322-x">Who Fights? The Determinants of Participation in Civil War</a> </td>
   <td style="text-align:left;"> tab_a1 </td>
   <td style="text-align:left;"> ta1_Mende_mean </td>
   <td style="text-align:left;"> mean </td>
   <td style="text-align:right;"> 0.3200000 </td>
   <td style="text-align:right;"> 0.310 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_m9_Lerweber_coef </td>
   <td style="text-align:left;"> coef </td>
   <td style="text-align:right;"> -0.0470000 </td>
   <td style="text-align:right;"> -0.036 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_m9_Lerweber_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 0.5500000 </td>
   <td style="text-align:right;"> 0.420 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_m9_LerweberLPCDIAMONDS_coef </td>
   <td style="text-align:left;"> coef </td>
   <td style="text-align:right;"> -800.6490000 </td>
   <td style="text-align:right;"> NA </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_m9_LPCDIAMONDS_coef </td>
   <td style="text-align:left;"> coef </td>
   <td style="text-align:right;"> 3204.0000000 </td>
   <td style="text-align:right;"> NA </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_5 </td>
   <td style="text-align:left;"> t5_gdpenl_max </td>
   <td style="text-align:left;"> max </td>
   <td style="text-align:right;"> 66.7400000 </td>
   <td style="text-align:right;"> 53.900 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_5 </td>
   <td style="text-align:left;"> t5_gdpenl_mean </td>
   <td style="text-align:left;"> mean </td>
   <td style="text-align:right;"> 3.9600000 </td>
   <td style="text-align:right;"> 3.930 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_5 </td>
   <td style="text-align:left;"> t5_L_DIAMONDS_mean </td>
   <td style="text-align:left;"> mean </td>
   <td style="text-align:right;"> 0.3700000 </td>
   <td style="text-align:right;"> 0.420 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_5 </td>
   <td style="text-align:left;"> t5_L_er_weber_mean </td>
   <td style="text-align:left;"> mean </td>
   <td style="text-align:right;"> 7.1000000 </td>
   <td style="text-align:right;"> 7.040 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_5 </td>
   <td style="text-align:left;"> t5_L_PC_PRODUCTION_max </td>
   <td style="text-align:left;"> max </td>
   <td style="text-align:right;"> 5.1400000 </td>
   <td style="text-align:right;"> 4.920 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_5 </td>
   <td style="text-align:left;"> t5_L_PC_RESERVES_max </td>
   <td style="text-align:left;"> max </td>
   <td style="text-align:right;"> 176.9700000 </td>
   <td style="text-align:right;"> 161.990 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_5 </td>
   <td style="text-align:left;"> t5_L_PC_RESERVES_mean </td>
   <td style="text-align:left;"> mean </td>
   <td style="text-align:right;"> 0.8800000 </td>
   <td style="text-align:right;"> 0.770 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_5 </td>
   <td style="text-align:left;"> t5_L_PRODUCTION_max </td>
   <td style="text-align:left;"> max </td>
   <td style="text-align:right;"> 12.2800000 </td>
   <td style="text-align:right;"> 10.090 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_5 </td>
   <td style="text-align:left;"> t5_L_PRODUCTION_mean </td>
   <td style="text-align:left;"> mean </td>
   <td style="text-align:right;"> 0.2900000 </td>
   <td style="text-align:right;"> 0.320 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_5 </td>
   <td style="text-align:left;"> t5_L_PRODUCTION_min </td>
   <td style="text-align:left;"> min </td>
   <td style="text-align:right;"> 0.0000000 </td>
   <td style="text-align:right;"> -0.020 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_5 </td>
   <td style="text-align:left;"> t5_L_RESERVES_max </td>
   <td style="text-align:left;"> max </td>
   <td style="text-align:right;"> 263.5000000 </td>
   <td style="text-align:right;"> 261.500 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_5 </td>
   <td style="text-align:left;"> t5_L_RESERVES_mean </td>
   <td style="text-align:left;"> mean </td>
   <td style="text-align:right;"> 3.4500000 </td>
   <td style="text-align:right;"> 3.760 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_5 </td>
   <td style="text-align:left;"> t5_L_wdiagdp_mean </td>
   <td style="text-align:left;"> mean </td>
   <td style="text-align:right;"> 22.3000000 </td>
   <td style="text-align:right;"> 23.380 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_5 </td>
   <td style="text-align:left;"> t5_polity2_mean </td>
   <td style="text-align:left;"> mean </td>
   <td style="text-align:right;"> -0.5800000 </td>
   <td style="text-align:right;"> -0.440 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_1 </td>
   <td style="text-align:left;"> t1_m1_LPCPRODUCTION_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 1.4900000 </td>
   <td style="text-align:right;"> 1.480 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_1 </td>
   <td style="text-align:left;"> t1_m3_LPCPRODUCTION_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 1.8800000 </td>
   <td style="text-align:right;"> 1.860 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_1 </td>
   <td style="text-align:left;"> t1_m4_LPCDIAMONDS_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 3.5300000 </td>
   <td style="text-align:right;"> 3.500 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_1 </td>
   <td style="text-align:left;"> t1_m5_Lwdiagdp_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 2.2800000 </td>
   <td style="text-align:right;"> 2.260 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_1 </td>
   <td style="text-align:left;"> t1_m6_LPCDIAMONDS_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 3.9700000 </td>
   <td style="text-align:right;"> 3.930 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_1 </td>
   <td style="text-align:left;"> t1_m6_LPCPRODUCTION_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 2.0000000 </td>
   <td style="text-align:right;"> 1.980 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_1 </td>
   <td style="text-align:left;"> t1_m6_Lwdiagdp_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 2.3700000 </td>
   <td style="text-align:right;"> 2.350 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_m1_LPCPRODUCTION_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 3.9300000 </td>
   <td style="text-align:right;"> 3.920 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_m2_LPCRESERVES_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 5.3100000 </td>
   <td style="text-align:right;"> 5.300 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_m3_LPCPRODUCTION_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 4.4300000 </td>
   <td style="text-align:right;"> 4.420 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_m4_LPCDIAMONDS_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 3.6700000 </td>
   <td style="text-align:right;"> 3.660 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_m5_Lwdiagdp_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 1.8700000 </td>
   <td style="text-align:right;"> 1.860 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_m6_LPCDIAMONDS_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 5.0900000 </td>
   <td style="text-align:right;"> 5.070 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_m6_LPCPRODUCTION_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 6.2400000 </td>
   <td style="text-align:right;"> 6.210 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_m6_LPCRESERVES_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 2.5900000 </td>
   <td style="text-align:right;"> 2.580 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_m6_Lwdiagdp_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 2.1700000 </td>
   <td style="text-align:right;"> 2.160 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_m1_LPCPRODUCTION_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 3.9400000 </td>
   <td style="text-align:right;"> 3.930 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_m2_LstrengthLPCPRODUCTION_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 1.9300000 </td>
   <td style="text-align:right;"> 1.920 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_m3_Lerweber_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 0.7200000 </td>
   <td style="text-align:right;"> 0.710 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_m3_LerweberLPCPRODUCTION_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 1.9300000 </td>
   <td style="text-align:right;"> 1.920 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_m3_LPCPRODUCTION_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 1.7000000 </td>
   <td style="text-align:right;"> 1.690 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_m4_LPCRESERVES_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 5.6700000 </td>
   <td style="text-align:right;"> 5.660 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_m5_Lstrength_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 1.8000000 </td>
   <td style="text-align:right;"> 1.790 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_m6_Lerweber_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 0.6600000 </td>
   <td style="text-align:right;"> 0.650 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_m6_LerweberLPCRESERVES_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 1.2400000 </td>
   <td style="text-align:right;"> 1.230 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_m7_Linstab_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 2.4900000 </td>
   <td style="text-align:right;"> 2.480 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_3 </td>
   <td style="text-align:left;"> t3_m8_Lstrength_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 1.8500000 </td>
   <td style="text-align:right;"> 1.840 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_4 </td>
   <td style="text-align:left;"> t4_diamondspooledefz </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 2.5000000 </td>
   <td style="text-align:right;"> 2.470 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_4 </td>
   <td style="text-align:left;"> t4_diamondspooledInterceptz </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 0.7800000 </td>
   <td style="text-align:right;"> 0.770 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_4 </td>
   <td style="text-align:left;"> t4_diamondspooledLDIAMONDSz </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 2.3100000 </td>
   <td style="text-align:right;"> 2.280 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_4 </td>
   <td style="text-align:left;"> t4_diamondspooledlpopl1z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 3.0000000 </td>
   <td style="text-align:right;"> 2.960 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_4 </td>
   <td style="text-align:left;"> t4_diamondspooledpolity2z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 0.3600000 </td>
   <td style="text-align:right;"> 0.350 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_4 </td>
   <td style="text-align:left;"> t4_diamondspooledyearz </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 0.8700000 </td>
   <td style="text-align:right;"> 0.860 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_4 </td>
   <td style="text-align:left;"> t4_productionpooledafr2z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 0.7000000 </td>
   <td style="text-align:right;"> 0.690 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_4 </td>
   <td style="text-align:left;"> t4_productionpooledefz </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 2.3200000 </td>
   <td style="text-align:right;"> 2.290 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_4 </td>
   <td style="text-align:left;"> t4_productionpooledInterceptz </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 0.5500000 </td>
   <td style="text-align:right;"> 0.540 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_4 </td>
   <td style="text-align:left;"> t4_productionpooledlpopl1z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 3.0700000 </td>
   <td style="text-align:right;"> 3.030 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_4 </td>
   <td style="text-align:left;"> t4_productionpooledLPRODUCTIONz </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 2.1600000 </td>
   <td style="text-align:right;"> 2.140 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_4 </td>
   <td style="text-align:left;"> t4_productionpooledpolity2z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 0.1400000 </td>
   <td style="text-align:right;"> 0.130 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_4 </td>
   <td style="text-align:left;"> t4_reservespooledefz </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 2.3800000 </td>
   <td style="text-align:right;"> 2.350 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_4 </td>
   <td style="text-align:left;"> t4_reservespooledInterceptz </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 0.8000000 </td>
   <td style="text-align:right;"> 0.790 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_4 </td>
   <td style="text-align:left;"> t4_reservespooledlpopl1z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 2.7900000 </td>
   <td style="text-align:right;"> 2.760 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_4 </td>
   <td style="text-align:left;"> t4_reservespooledLRESERVESz </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 1.6600000 </td>
   <td style="text-align:right;"> 1.640 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_4 </td>
   <td style="text-align:left;"> t4_reservespooledyearz </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 0.8800000 </td>
   <td style="text-align:right;"> 0.870 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_5 </td>
   <td style="text-align:left;"> t5_afr2_mean </td>
   <td style="text-align:left;"> mean </td>
   <td style="text-align:right;"> 0.2800000 </td>
   <td style="text-align:right;"> 0.290 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002705277545">Natural Resources, Conflict, and Conflict Resolution</a> </td>
   <td style="text-align:left;"> tab_5 </td>
   <td style="text-align:left;"> t5_ethfrac_mean </td>
   <td style="text-align:left;"> mean </td>
   <td style="text-align:right;"> 0.4000000 </td>
   <td style="text-align:right;"> 0.410 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002707302790">Demobilization and Reintegration</a> </td>
   <td style="text-align:left;"> tab_6 </td>
   <td style="text-align:left;"> t6_c1_dxd_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 0.8000000 </td>
   <td style="text-align:right;"> 0.670 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002707302790">Demobilization and Reintegration</a> </td>
   <td style="text-align:left;"> tab_6 </td>
   <td style="text-align:left;"> t6_c1_sxd_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 1.1700000 </td>
   <td style="text-align:right;"> 0.960 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002707302790">Demobilization and Reintegration</a> </td>
   <td style="text-align:left;"> tab_6 </td>
   <td style="text-align:left;"> t6_c2_ddr_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 1.6200000 </td>
   <td style="text-align:right;"> 1.450 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002707302790">Demobilization and Reintegration</a> </td>
   <td style="text-align:left;"> tab_6 </td>
   <td style="text-align:left;"> t6_c2_sxd_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 2.5900000 </td>
   <td style="text-align:right;"> 2.360 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002707302790">Demobilization and Reintegration</a> </td>
   <td style="text-align:left;"> tab_6 </td>
   <td style="text-align:left;"> t6_c4_ddr_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 0.7000000 </td>
   <td style="text-align:right;"> 0.750 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002707302790">Demobilization and Reintegration</a> </td>
   <td style="text-align:left;"> tab_6 </td>
   <td style="text-align:left;"> t6_c5_dxd_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 1.2900000 </td>
   <td style="text-align:right;"> 1.150 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002707302790">Demobilization and Reintegration</a> </td>
   <td style="text-align:left;"> tab_6 </td>
   <td style="text-align:left;"> t6_c5_sxd_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 1.5000000 </td>
   <td style="text-align:right;"> 1.330 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002707302790">Demobilization and Reintegration</a> </td>
   <td style="text-align:left;"> tab_6 </td>
   <td style="text-align:left;"> t6_c6_ddr_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 2.9000000 </td>
   <td style="text-align:right;"> 2.690 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002707302790">Demobilization and Reintegration</a> </td>
   <td style="text-align:left;"> tab_6 </td>
   <td style="text-align:left;"> t6_c6_sxd_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 0.7900000 </td>
   <td style="text-align:right;"> 0.750 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002707302790">Demobilization and Reintegration</a> </td>
   <td style="text-align:left;"> tab_6 </td>
   <td style="text-align:left;"> t6_c8_dxd_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 1.7900000 </td>
   <td style="text-align:right;"> 1.250 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002707302790">Demobilization and Reintegration</a> </td>
   <td style="text-align:left;"> tab_6 </td>
   <td style="text-align:left;"> t6_c8_sxd_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 0.5500000 </td>
   <td style="text-align:right;"> 0.630 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002707302790">Demobilization and Reintegration</a> </td>
   <td style="text-align:left;"> tab_4 </td>
   <td style="text-align:left;"> t4_c1_cdf </td>
   <td style="text-align:left;"> me </td>
   <td style="text-align:right;"> 0.0680000 </td>
   <td style="text-align:right;"> 0.066 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002707302790">Demobilization and Reintegration</a> </td>
   <td style="text-align:left;"> tab_4 </td>
   <td style="text-align:left;"> t4_c4_cdf </td>
   <td style="text-align:left;"> me </td>
   <td style="text-align:right;"> 0.0820000 </td>
   <td style="text-align:right;"> 0.083 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002707302790">Demobilization and Reintegration</a> </td>
   <td style="text-align:left;"> tab_5 </td>
   <td style="text-align:left;"> t5_c8_ddr </td>
   <td style="text-align:left;"> me </td>
   <td style="text-align:right;"> -0.0030000 </td>
   <td style="text-align:right;"> -0.002 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002707302790">Demobilization and Reintegration</a> </td>
   <td style="text-align:left;"> tab_6 </td>
   <td style="text-align:left;"> t6_c1_dxd </td>
   <td style="text-align:left;"> me </td>
   <td style="text-align:right;"> -0.1100000 </td>
   <td style="text-align:right;"> -0.109 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002707302790">Demobilization and Reintegration</a> </td>
   <td style="text-align:left;"> tab_6 </td>
   <td style="text-align:left;"> t6_c2_dxd_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 0.1400000 </td>
   <td style="text-align:right;"> 0.150 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002707302790">Demobilization and Reintegration</a> </td>
   <td style="text-align:left;"> tab_6 </td>
   <td style="text-align:left;"> t6_c3_ddr_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 1.4700000 </td>
   <td style="text-align:right;"> 1.480 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002707302790">Demobilization and Reintegration</a> </td>
   <td style="text-align:left;"> tab_6 </td>
   <td style="text-align:left;"> t6_c3_dxd_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 0.5100000 </td>
   <td style="text-align:right;"> 0.500 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002707302790">Demobilization and Reintegration</a> </td>
   <td style="text-align:left;"> tab_6 </td>
   <td style="text-align:left;"> t6_c3_sxd_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 1.0000000 </td>
   <td style="text-align:right;"> 1.010 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002707302790">Demobilization and Reintegration</a> </td>
   <td style="text-align:left;"> tab_6 </td>
   <td style="text-align:left;"> t6_c4_dxd_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 0.1500000 </td>
   <td style="text-align:right;"> 0.160 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002707302790">Demobilization and Reintegration</a> </td>
   <td style="text-align:left;"> tab_6 </td>
   <td style="text-align:left;"> t6_c4_sxd_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 0.0000000 </td>
   <td style="text-align:right;"> 0.010 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002707302790">Demobilization and Reintegration</a> </td>
   <td style="text-align:left;"> tab_6 </td>
   <td style="text-align:left;"> t6_c5_ddr_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 0.7100000 </td>
   <td style="text-align:right;"> 0.720 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002707302790">Demobilization and Reintegration</a> </td>
   <td style="text-align:left;"> tab_6 </td>
   <td style="text-align:left;"> t6_c5_sxd </td>
   <td style="text-align:left;"> me </td>
   <td style="text-align:right;"> -0.0690000 </td>
   <td style="text-align:right;"> -0.068 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002707302790">Demobilization and Reintegration</a> </td>
   <td style="text-align:left;"> tab_6 </td>
   <td style="text-align:left;"> t6_c6_dxd_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 0.4400000 </td>
   <td style="text-align:right;"> 0.460 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002707302790">Demobilization and Reintegration</a> </td>
   <td style="text-align:left;"> tab_6 </td>
   <td style="text-align:left;"> t6_c6_sxd </td>
   <td style="text-align:left;"> me </td>
   <td style="text-align:right;"> -0.0320000 </td>
   <td style="text-align:right;"> -0.031 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002707302790">Demobilization and Reintegration</a> </td>
   <td style="text-align:left;"> tab_6 </td>
   <td style="text-align:left;"> t6_c7_ddr_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 1.2300000 </td>
   <td style="text-align:right;"> 1.220 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002707302790">Demobilization and Reintegration</a> </td>
   <td style="text-align:left;"> tab_6 </td>
   <td style="text-align:left;"> t6_c7_dxd_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 1.2400000 </td>
   <td style="text-align:right;"> 1.260 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002707302790">Demobilization and Reintegration</a> </td>
   <td style="text-align:left;"> tab_6 </td>
   <td style="text-align:left;"> t6_c8_ddr_z </td>
   <td style="text-align:left;"> z </td>
   <td style="text-align:right;"> 0.1300000 </td>
   <td style="text-align:right;"> 0.120 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002707302790">Demobilization and Reintegration</a> </td>
   <td style="text-align:left;"> tab_7 </td>
   <td style="text-align:left;"> t7_c2_spill </td>
   <td style="text-align:left;"> me </td>
   <td style="text-align:right;"> 0.1310000 </td>
   <td style="text-align:right;"> 0.130 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002707302790">Demobilization and Reintegration</a> </td>
   <td style="text-align:left;"> tab_7 </td>
   <td style="text-align:left;"> t7_c8_spill </td>
   <td style="text-align:left;"> me </td>
   <td style="text-align:right;"> 0.0540000 </td>
   <td style="text-align:right;"> 0.053 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002707302790">Demobilization and Reintegration</a> </td>
   <td style="text-align:left;"> tab_a </td>
   <td style="text-align:left;"> ta_abusive_mean </td>
   <td style="text-align:left;"> mean </td>
   <td style="text-align:right;"> 0.2000000 </td>
   <td style="text-align:right;"> 0.190 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002707302790">Demobilization and Reintegration</a> </td>
   <td style="text-align:left;"> tab_a </td>
   <td style="text-align:left;"> ta_age_mean </td>
   <td style="text-align:left;"> mean </td>
   <td style="text-align:right;"> 31.0000000 </td>
   <td style="text-align:right;"> 31.280 </td>
   <td style="text-align:left;"> TRUE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1177_0022002707302790">Demobilization and Reintegration</a> </td>
   <td style="text-align:left;"> tab_a </td>
   <td style="text-align:left;"> ta_educate_mean </td>
   <td style="text-align:left;"> mean </td>
   <td style="text-align:right;"> 1.0800000 </td>
   <td style="text-align:right;"> 1.070 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1257_aer-91-5-1369">The Colonial Origins of Comparative Development</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_c1_avexpr_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 0.0400000 </td>
   <td style="text-align:right;"> 0.029 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1257_aer-91-5-1369">The Colonial Origins of Comparative Development</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_c7_avexpr_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 0.0400000 </td>
   <td style="text-align:right;"> 0.029 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1257_aer-91-5-1369">The Colonial Origins of Comparative Development</a> </td>
   <td style="text-align:left;"> tab_1 </td>
   <td style="text-align:left;"> t1_base_logpgp95_mean </td>
   <td style="text-align:left;"> Mean </td>
   <td style="text-align:right;"> 8.0500000 </td>
   <td style="text-align:right;"> 8.062 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1257_aer-91-5-1369">The Colonial Origins of Comparative Development</a> </td>
   <td style="text-align:left;"> tab_1 </td>
   <td style="text-align:left;"> t1_world_avexpr_mean </td>
   <td style="text-align:left;"> Mean </td>
   <td style="text-align:right;"> 7.0000000 </td>
   <td style="text-align:right;"> 6.989 </td>
   <td style="text-align:left;"> TRUE </td>
   <td style="text-align:left;"> FALSE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1257_aer-91-5-1369">The Colonial Origins of Comparative Development</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_c1_avexpr_coef </td>
   <td style="text-align:left;"> coef </td>
   <td style="text-align:right;"> 0.5400000 </td>
   <td style="text-align:right;"> 0.532 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1257_aer-91-5-1369">The Colonial Origins of Comparative Development</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_c2_avexpr_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 0.0600000 </td>
   <td style="text-align:right;"> 0.050 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1257_aer-91-5-1369">The Colonial Origins of Comparative Development</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_c3_avexpr_coef </td>
   <td style="text-align:left;"> coef </td>
   <td style="text-align:right;"> 0.4700000 </td>
   <td style="text-align:right;"> 0.463 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1257_aer-91-5-1369">The Colonial Origins of Comparative Development</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_c3_avexpr_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 0.0600000 </td>
   <td style="text-align:right;"> 0.052 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1257_aer-91-5-1369">The Colonial Origins of Comparative Development</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_c6_avexpr_coef </td>
   <td style="text-align:left;"> coef </td>
   <td style="text-align:right;"> 0.4100000 </td>
   <td style="text-align:right;"> 0.401 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1257_aer-91-5-1369">The Colonial Origins of Comparative Development</a> </td>
   <td style="text-align:left;"> tab_2 </td>
   <td style="text-align:left;"> t2_c8_avexpr_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 0.0600000 </td>
   <td style="text-align:right;"> 0.050 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> <a href="#deviation-memo-10-1257_aer-91-5-1369">The Colonial Origins of Comparative Development</a> </td>
   <td style="text-align:left;"> tab_4 </td>
   <td style="text-align:left;"> t4_iv8_avexpr_coef </td>
   <td style="text-align:left;"> coef </td>
   <td style="text-align:right;"> 1.1000000 </td>
   <td style="text-align:right;"> 1.107 </td>
   <td style="text-align:left;"> FALSE </td>
   <td style="text-align:left;"> TRUE </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Minimal folder-backed template study </td>
   <td style="text-align:left;"> tab_1 </td>
   <td style="text-align:left;"> t1_intercept_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 0.2500000 </td>
   <td style="text-align:right;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Minimal folder-backed template study </td>
   <td style="text-align:left;"> tab_1 </td>
   <td style="text-align:left;"> t1_nobs </td>
   <td style="text-align:left;"> nobs </td>
   <td style="text-align:right;"> 8.0000000 </td>
   <td style="text-align:right;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
  </tr>
  <tr>
   <td style="text-align:left;"> Minimal folder-backed template study </td>
   <td style="text-align:left;"> tab_1 </td>
   <td style="text-align:left;"> t1_x_se </td>
   <td style="text-align:left;"> se </td>
   <td style="text-align:right;"> 0.3535534 </td>
   <td style="text-align:right;"> NA </td>
   <td style="text-align:left;"> NA </td>
   <td style="text-align:left;"> NA </td>
  </tr>
</tbody>
</table>

```{=html}
<script>
(function () {
  function setHash(id) {
    if (history.replaceState) {
      history.replaceState(null, "", "#" + id);
    } else {
      location.hash = id;
    }
  }

  function bindPills(opts) {
    var details = Array.prototype.slice.call(document.querySelectorAll(opts.detailSelector));
    if (!details.length) {
      return null;
    }
    document.body.classList.add(opts.readyClass);

    function setEmptyVisible(visible) {
      var empty = document.getElementById(opts.emptyId);
      if (empty) {
        empty.hidden = !visible;
      }
    }

    function hideAll() {
      details.forEach(function (el) {
        el.classList.remove("is-open");
        el.hidden = true;
      });
      Array.prototype.forEach.call(document.querySelectorAll(opts.pillSelector), function (btn) {
        btn.classList.remove("is-active");
        btn.setAttribute("aria-selected", "false");
      });
      setEmptyVisible(true);
    }

    function show(id, showOpts) {
      showOpts = showOpts || {};
      var target = document.getElementById(id);
      if (!target || !target.classList.contains(opts.detailClass)) {
        return false;
      }
      hideAll();
      target.hidden = false;
      target.classList.add("is-open");
      Array.prototype.forEach.call(
        document.querySelectorAll(opts.pillSelector + "[" + opts.targetAttr + '="' + id + '"]'),
        function (btn) {
          btn.classList.add("is-active");
          btn.setAttribute("aria-selected", "true");
        }
      );
      setEmptyVisible(false);
      if (showOpts.scroll) {
        target.scrollIntoView({ behavior: "smooth", block: "start" });
      }
      if (showOpts.hash) {
        setHash(id);
      }
      return true;
    }

    Array.prototype.forEach.call(document.querySelectorAll(opts.pillSelector), function (btn) {
      btn.addEventListener("click", function () {
        var id = btn.getAttribute(opts.targetAttr);
        if (btn.classList.contains("is-active")) {
          hideAll();
          setHash(opts.sectionHash);
          return;
        }
        show(id, { scroll: true, hash: true });
      });
    });

    hideAll();
    return { show: show, hideAll: hideAll };
  }

  var studyNav = bindPills({
    detailSelector: ".study-detail",
    detailClass: "study-detail",
    pillSelector: ".study-pill",
    targetAttr: "data-study-target",
    emptyId: "study-detail-empty",
    readyClass: "study-nav-ready",
    sectionHash: "results-by-study"
  });

  var unsuccessfulNav = bindPills({
    detailSelector: ".unsuccessful-detail",
    detailClass: "unsuccessful-detail",
    pillSelector: ".unsuccessful-pill",
    targetAttr: "data-unsuccessful-target",
    emptyId: "unsuccessful-detail-empty",
    readyClass: "unsuccessful-nav-ready",
    sectionHash: "unsuccessful-audits"
  });

  var hash = (location.hash || "").replace(/^#/, "");
  if (hash) {
    if (!(studyNav && studyNav.show(hash, { scroll: true, hash: false }))) {
      if (unsuccessfulNav) {
        unsuccessfulNav.show(hash, { scroll: true, hash: false });
      }
    }
  }
})();
</script>
```

