# ASPLOS '27 rebuttal: common concerns

This file gathers the points of `review-summary.md` into concerns that recur across reviews.
I've respectfully ignored reviewers A and B from this plan.
We still need to decide which concerns go above the fold.
Items marked "Open" are still unresolved, and I would welcome your help!

## Concerns

### 1. Is the problem serious? (Reviews C and E)

Both reviewers doubt that a messy transition does much harm, and both ask for numbers.

- C: C3, C4, C5, C6, C7, C8, C22, C25a, C25b
- E: E5a, E5b, E6, E7, E16

#### Plan

- No real switch runs a reconfigurable PIFO tree, so measuring real workloads is not feasible. [Adrian]
- Nobody knows today what a scheduler does during reconfiguration. That gap in the literature is the problem, and our paper is the first step toward closing it. [Adrian]
- On today's P4 switches a scheduling change goes through the control plane at millisecond scale, in batches with no atomic transaction, and some steps wait for queues to drain. [Zhiyuan]
  Rio installs the Section 2 change in 28 cycles, which is well under a microsecond at any clock rate that the paper mentions.
  So the gap is milliseconds versus nanoseconds, which addresses C5 and C6.
- For how often changes happen (C7), cite Loom, PicNIC and Carousel from the paper.
- Open: search the telemetry literature for more on how often changes happen.
- For E5b, the survivor experiment already shows the alternative to our two-step transition. We just need to explain it again to the reviewer.
- Open: what to say about application-level effects (C8, E7, E16).

### 2. Transitions are not atomic as a whole (Reviews C and F)

Each edit is atomic, but a transition passes through intermediate policies that the operator did not request.
C also asks whether non-disruption is the right goal at all.

- C: C9, C10, C11, C12, C13, C14, C15
- F: F4a, F5, F13

#### Plan

- Agree that atomic edits are not the whole story. They are the beginning of any useful story, since the operator knows which policy is running at every step. [Adrian]
- Argue that atomicity is a good goal, and that building transitions out of atomic edits is a good goal too.
- Favoring old packets (C10, C12) is one transition among several that the edits can express. [Adrian]
- Open: describe a concrete alternative transition that our formalism can support, even if the paper does not presently describe it as the default.
- For F13, an atomic jump straight to the target would have to relocate the backlog. The survivor experiment shows that this cost grows with the backlog.
- For C14, say that we considered overlapping requests and left them for future work.
  A request that arrives mid-transition could skip straight to the new target.
  It could also name a different target and so end a transition that is stalled on a drain, which helps address C13.
  We have preliminary thoughts and think the idea is worth exploring.

### 3. Baselines and comparison to related work (Reviews C, D and F)

The baselines are our own, and the evaluation has no head-to-head with prior systems.

- C: C21, C23
- D: D8, D11, D12
- F: F8

#### Plan

- No prior system reconfigures a PIFO tree live, so there is nothing to compare head-to-head. vPIFO, which is Reviewer F's [25], names runtime updating as future work, and Gran Alcoz and Vanbever leave the mechanism to future data planes.
- Our stop-the-world baseline is generous. It never drops, has an unbounded queue, and pauses for only 1024 cycles. FlexCore reports about half a second, and the Tofino control plane takes milliseconds [Zhiyuan].
- For C23, the prefill and copy baselines avoid stop-the-world's long pause but still stall for each buffered packet, while Rio never stalls.

### 4. Scale and realism of the evaluation (Reviews C, E and F)

The workloads are synthetic and small, the metric is cycles, and the planner and the edits are not exercised much.

- C: C24
- E: E8, E9, E10, E11, E12, E13, E14, E17
- F: F7, F9, F14

#### Plan

- E8, where the reviewer says that the evaluation covers only the three flows of Section 2, is a misreading. The scaling experiment reaches 64 flows and the multi-edit experiment uses 14 flows on 7 PEs.
- Open: shall we offer new experiments? Stop-the-world with finite buffers (E11), delay in microseconds with tail latency (E12), and a longer sequence of tenant changes (E13).
- Answer F14 in words. We have the Spotify data but chose not to plot it, and we can add the panel to the final version. The data is in `paper/exp/data/r2-r4-delay-scatter/packets.csv`.
  In words: Spotify's worst delay with Rio is about 700 cycles, the same as a root-level replace and well below stop-the-world's 1600 cycles.
  Spotify waits because it lives in the new subtree behind the draining Gmail backlog. This is C12's point.

### 5. Hardware cost and feasibility (Review C)

- C: C16, C17, C18a, C18b, C19, C20a, C20b, C26a, C26b

#### Plan

- Rio is built in SpinalHDL on an existing open-source PIFO, and it is synthesized for a Xilinx FPGA (C17, C26).
- The survivor link adds no cycle to dequeue, and the design meets timing at 250 MHz (C19).
- The memory cost of double buffering is in the paper, at most 5.9% of the FPGA's BRAM (C18a).
- Open, for Zhiyuan: what happens when there are not enough free PIFOs for a survivor (C20b).

### 6. How the edit set was chosen (Review F)

- F: F6, F12

#### Plan

- Say that we did consider and reject some edits, and that the appendix discusses them.
  We take the point that the main paper should mention them too, and we are happy to add that.
- One rejected edit: delete an occupied subtree. There is no canonical choice of which ancestor entries to strike, and we would be happy to include a discussion of this interesting issue in the main paper.
- Inserting a node above a live subtree would move its packets between queues. `Designate` and `Undesignate` exist to avoid that. Again, we would be happy to discuss the counterfactual in the main paper.

### 7. Presentation (Reviews D, E and F)

Organization, the split between body and appendix, unclear contributions and terms, and figures.

- D: D4, D5, D6a, D6b, D7, D9, D10
- E: E4, E15
- F: F4b, F10, F11

#### Plan

- Promise to state the contributions, and to say that the PIFO tree model is adapted from Mohan et al. (D6a, D6b, F10).
- Promise to introduce PIFO trees before Section 2 (E4), and to say early that a whole transition is not atomic (F4b).
- Promise marker shapes in Figures 7 and 8 (F11).
- Open: whether to offer to move the hardware before the formalism (D4, D10).

## Strengths

These are the points to echo back to the reviewers who made them.

- C: C1, C2
- D: D1, D2, D3
- E: E1, E2, E3
- F: F1, F2, F3
