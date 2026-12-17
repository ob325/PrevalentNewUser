# PrevalentNewUser — Implementation Plan (cm-layer)

**Architecture:** PNU builds time-conditional exposure-set risk sets and fits a TCPS
(conditional logistic regression stratified by exposure set). Everything downstream
(covariate extraction, matching, balance, outcome models, calibration, export,
run-analyses orchestration) is delegated to CohortMethod. PNU has a **runtime
dependency on CohortMethod**.

Each step is one session turn. Tick the checkbox and add a Decisions log entry when done.

---

## Intended user workflow

```r
# 1. Build exposure sets (PNU) ------------------------------------------------
exposureSets <- PrevalentNewUser::getDbExposureSets(
  connection,
  cohortDatabaseSchema, cohortTable,
  targetCohortId       = switcherCohortId,   # B-starters
  comparatorPoolCohortId = treatmentACohortId, # all A-users
  exposureSetDefinition = "time"
)

# 2. Write comparator cohort to cohort table (PNU) ----------------------------
PrevalentNewUser::writeComparatorCohort(
  connection,
  cohortDatabaseSchema, cohortTable,
  exposureSets,
  comparatorCohortId = 9999L
)

# 3. Load CohortMethodData (CohortMethod) -------------------------------------
cmData <- CohortMethod::getDbCohortMethodData(
  connectionDetails,
  cdmDatabaseSchema,
  targetId     = switcherCohortId,
  comparatorId = 9999L,
  covariateSettings = FeatureExtraction::createDefaultCovariateSettings()
)

# 4. Create study population (CohortMethod) -----------------------------------
population <- CohortMethod::createStudyPopulation(
  cohortMethodData = cmData,
  outcomeId        = outcomeCohortId,
  ...
)

# 5. Fit TCPS (PNU) -----------------------------------------------------------
population <- PrevalentNewUser::fitTcps(
  population, cmData, exposureSets, tcpsArgs
)

# 6. Everything downstream (CohortMethod) ------------------------------------
population <- CohortMethod::matchOnPs(population, ...)
balance    <- CohortMethod::computeCovariateBalance(population, cmData)
model      <- CohortMethod::fitOutcomeModel(population, cmData, ...)
```

---

## Phase 0: Teardown

### Step 0.1 — Delete duplicated files and update scaffold [x]

**Goal:** Remove all code that duplicates CohortMethod. Leave only what is
genuinely unique to PNU: `ExposureSets.R`, `Tcps.R`, `SettingsObjects.R`
(base class only), and their tests.

**R files deleted:**
`Balance.R`, `Bootstrap.R`, `Calibration.R`, `DataLoadingSaving.R`, `Export.R`,
`Matching.R`, `OutcomeModels.R`, `PnuData.R`, `ResultsDataModel.R`,
`RunAnalyses.R`, `Simulation.R`, `StudyPopulation.R`

**Test files deleted:**
`test-Balance.R`, `test-Bootstrap.R`, `test-Calibration.R`,
`test-DataLoadingSaving.R`, `test-Export.R`, `test-Matching.R`,
`test-OutcomeModels.R`, `test-PnuData.R`, `test-ResultsDataModel.R`,
`test-RunAnalyses.R`, `test-Simulation.R`, `test-StudyPopulation.R`,
`test-SettingsObjects.R` (all tests were for deleted `PnuCohortArgs`)

**SQL files deleted:** `GetCohorts.sql`, `DropCohorts.sql`

**`SettingsObjects.R`:** Remove `PnuCohortArgs` and `createPnuCohortArgs()`. Keep
`AbstractSerializableSettings` only.

**`PrevalentNewUser.R`:** Remove `@import` tags for deleted dependencies
(Andromeda, FeatureExtraction, EmpiricalCalibration, withr, cli, pillar).
Add `@import CohortMethod`. Keep Cyclops as `@importFrom`.

**`DESCRIPTION`:** Move `Cyclops` from Suggests to Imports. Add `CohortMethod` to
Imports. Remove `FeatureExtraction`, `Andromeda`, `EmpiricalCalibration`, `cli`,
`pillar` from Imports. Remove `ResultModelManager`, `quarto` from Suggests.

**`CLAUDE.md`:** Remove the rule "Don't add a runtime dependency on CohortMethod."

**`test-Tcps.R`:** Remove `fitTcps` tests (all depend on deleted Simulation /
StudyPopulation / PnuData). Keep `createTcpsArgs` settings tests. `fitTcps` tests
are rewritten in Step 2.2.

**Tests:** `devtools::check()` passes after teardown.

**Depends on:** nothing

---

## Phase 1: Exposure sets

### Step 1.1 — Tidy ExposureSets.R [x]

**Goal:** Clean up `ExposureSets.R` to remove all references to deleted
infrastructure (`PnuData`, etc.) and confirm the public API.

**Public API (unchanged):**
- `computeExposureSetsInR(treatmentA, treatmentB, observationPeriod, exposureSetDefinition)` — unexported pure-R reference
- `getDbExposureSets(connection, cohortDatabaseSchema, cohortTable, targetCohortId, comparatorPoolCohortId, tempEmulationSchema, exposureSetDefinition)` — returns tibble with columns `person_id`, `exposure_set`, `index_date`, `is_switcher`

The argument `comparatorPoolCohortId` replaces the old `comparatorCohortId`. In the
new design, the "comparator pool" is the full cohort of A-users; PNU derives the
actual comparator cohort from their exposure history.

**Tests:** `devtools::test(filter = "ExposureSets")` — existing tests pass.

**Depends on:** 0.1

---

### Step 1.2 — writeComparatorCohort() [x]

**Goal:** Write PNU-derived comparator rows (with correct index dates) into the
cohort table so that `CohortMethod::getDbCohortMethodData()` can load them.

**File:** `R/ExposureSets.R` (append to existing file)

**Function:**
```r
writeComparatorCohort(
  connection,
  cohortDatabaseSchema,
  cohortTable,
  exposureSets,
  comparatorCohortId,
  tempEmulationSchema = NULL
)
```

Takes the tibble from `getDbExposureSets()`, filters to `is_switcher == FALSE`,
and upserts rows into `cohortTable` as `comparatorCohortId`. Columns written:
`cohort_definition_id`, `subject_id`, `cohort_start_date`, `cohort_end_date`
(set to `cohort_start_date + 1` day as a placeholder; real end date comes from
the CDM observation period, which CohortMethod trims when loading).

A person who is a comparator in multiple exposure sets gets one row per exposure
set, with a different `cohort_start_date` (their index date in that set). This
means their `rowId` values in CohortMethodData are distinct, which is required
for `fitTcps()` to assign the correct exposure set per row.

**Tests:** `tests/testthat/test-ExposureSets.R` (append)
- Insert six-patient fixture into Eunomia, call `writeComparatorCohort()`, confirm
  correct rows in the cohort table (count, `cohort_start_date` values, no
  switcher rows written)

**Depends on:** 1.1

---

## Phase 2: TCPS

### Step 2.1 — Strip SettingsObjects.R; confirm TcpsArgs [x]

**Goal:** `SettingsObjects.R` now contains only `AbstractSerializableSettings`.
`TcpsArgs` and `createTcpsArgs()` live in `Tcps.R` unchanged. Confirm
`TcpsArgs` tests still pass.

**Tests:** `devtools::test(filter = "Tcps")` — `createTcpsArgs` tests pass.

**Depends on:** 0.1

---

### Step 2.2 — Rewrite fitTcps() [x]

**Goal:** Change `fitTcps()` to accept a CohortMethod population data frame and
`CohortMethodData` instead of a `PnuData` object.

**New signature:**
```r
fitTcps(population, cohortMethodData, exposureSets, tcpsArgs)
```

- `population` — data frame from `CohortMethod::createStudyPopulation()`.
  Must contain columns `rowId`, `subjectId`, `cohortStartDate`, `treatment`.
- `cohortMethodData` — `CohortMethodData` object from
  `CohortMethod::getDbCohortMethodData()`.
- `exposureSets` — tibble from `getDbExposureSets()` with columns
  `person_id`, `exposure_set`, `index_date`, `is_switcher`.
- `tcpsArgs` — `TcpsArgs` object from `createTcpsArgs()`.

**Internally:**
1. Join `population` with `exposureSets` on
   `subjectId == person_id & cohortStartDate == index_date` to assign
   `exposure_set_id` to each row.
2. Pull covariates from `cohortMethodData$covariates` for the population's
   `rowId`s (same pattern as CohortMethod's `createPs`).
3. Apply concept-ID inclusion/exclusion via `cohortMethodData$covariateRef`.
4. Run Cyclops CLR with `stratumId = exposure_set_id`.
5. Return `population` with added `propensityScore` column, ready for
   `CohortMethod::matchOnPs()`.

**Tests:** `tests/testthat/test-Tcps.R` — rewrite `fitTcps` tests using
`CohortMethod::simulateCohortMethodData()` for data, with exposure sets
added synthetically:
- Returns data frame with `propensityScore` in [0, 1]
- AUC > 0.6 with known covariate separation
- PS = 0.5 when no covariates
- Errors on wrong input types / missing columns

**Depends on:** 1.2, 2.1

---

## Phase 3: Vignette

### Step 3.1 — End-to-end walkthrough vignette [ ]

**File:** `vignettes/UsingWithCohortMethod.Rmd`

Shows the complete workflow from the top of this plan. All chunks are
`eval = FALSE` (standard HADES pattern for database-dependent vignettes).
Includes a diagram showing which steps are PNU vs CohortMethod.

**Depends on:** 2.2

---

## Decisions log

| Step | Decision | Choice | Rationale |
|------|----------|--------|-----------|
| 0.1 | CohortMethod accepted as runtime dependency | Yes | The 90% duplication is eliminated; PNU focuses on its unique contribution |
| 0.1 | Cyclops moved from Suggests to Imports | Yes | fitTcps() uses it unconditionally; Suggests is for optional features only |
| 2.2 | Cyclops predict() returns named linear-predictor vector | Use names(predict(fit)) as rowId index to map predictions back; apply sigmoid manually | Cyclops CLR predict() returns β'x (not probabilities), named by rowId in Cyclops input order (sorted by stratumId), not population row order |
| 2.2 | Andromeda added to Suggests | Yes | Tests use Andromeda:: to create CohortMethodData fixtures; R CMD check requires it be declared |
