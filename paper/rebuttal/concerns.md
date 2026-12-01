# ASPLOS '27 rebuttal: common concerns

This file gathers the points of `review-summary.md` into concerns that recur across reviews.
We still need to decide which concerns go above the fold.
I've respectfully ignored reviewers A and B from this plan.

## Concerns

### 1. Is the problem serious? (Reviews C and E)

Both reviewers doubt that a messy transition does much harm, and both ask for numbers.

- C: C3, C4, C5, C6, C7, C8, C22, C25a, C25b
- E: E5a, E5b, E6, E7, E16

### 2. Transitions are not atomic as a whole (Reviews C and F)

Each edit is atomic, but a transition passes through intermediate policies that nobody asked for.
C also asks whether non-disruption is the right goal at all.

- C: C9, C10, C11, C12, C13, C14, C15
- F: F4a, F5, F13

### 3. Baselines and comparison to related work (Reviews C, D and F)

The baselines are our own, and the evaluation has no head-to-head with prior systems.

- C: C21, C23
- D: D8, D11, D12
- F: F8

### 4. Scale and realism of the evaluation (Reviews C, E and F)

The workloads are synthetic and small, the metric is cycles, and the planner and the edits are not exercised much.

- C: C24
- E: E8, E9, E10, E11, E12, E13, E14, E17
- F: F7, F9, F14

### 5. Hardware cost and feasibility (Review C)

- C: C16, C17, C18a, C18b, C19, C20a, C20b, C26a, C26b

### 6. How the edit set was chosen (Review F)

- F: F6, F12

### 7. Presentation (Reviews D, E and F)

Organization, the split between body and appendix, unclear contributions and terms, and figures.

- D: D4, D5, D6a, D6b, D7, D9, D10
- E: E4, E15
- F: F4b, F10, F11

## Strengths

These are the points to echo back to the reviewers who made them.

- C: C1, C2
- D: D1, D2, D3
- E: E1, E2, E3
- F: F1, F2, F3
