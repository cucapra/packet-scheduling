# ASPLOS '27 rebuttal: summary of reviews

This file summarizes the reviews point by point, one bullet per point.
I (Anshuman) have editorialized a little, but only a little:

- When one bullet turned out to hold two points, I split it into parts a and b under its original number.
- Some reviews have also been regrouped by theme, and the numbers give the provenance. This is for reviewers C and E only.

### Review A (rapid round, read two pages, low confidence)

#### Strengths

- A1 The edit grammar is an interesting DSL from a PL perspective.
- A2 The ISA extension brings an architecture view to atomic scheduler updates.
- A3 The language interface and hardware changes seem interesting, though consistent network update is not novel.

#### Weaknesses

- A4 No clear advance for operating systems research.

#### Questions

None.

### Review B (rapid round, read two pages)

#### Strengths

- B1 Interesting work that fits ASPLOS well.

#### Questions

None.

### Review C (reject, high confidence)

#### Strengths

- C1 Studies what to do with buffered packets during a policy change.
- C2 Formalizes policy transitions.

#### Weaknesses

##### The problem is not serious

- C3 No numbers on how bad dropping, recirculating or a chaotic period really is.
- C4 Scheduling inconsistency is milder than forwarding inconsistency, since it costs only order, bandwidth share and latency.
- C5 Switches run at nanosecond scale, so the chaotic period may be short.
- C6 Asks how long the chaotic period lasts and how many packets and flows it touches.
- C7 Asks how often operators make structural policy changes.
- C8 Asks what the effect is on application performance.

##### The properties are the wrong goals

- C9 The three properties (atomic, complete, non-disruptive) are not justified against real scheduling goals.
- C10 Keeping the old decisions for buffered packets may be counterproductive, e.g. when the change is meant to restore isolation.

##### Transitions as a whole

- C11 Each edit is atomic, but a sequence of atomic edits can still be an undesirable transition overall.
- C12 As an example of the above: the intermediate policy of Figure 1 favors old packets and may break the target's bandwidth and latency goals.
- C13 A transition waits for drainage, which may take arbitrarily long under some disciplines.
- C14 Asks about concurrent or overlapping change requests.
- C15 Asks about the trade-off between consistency and responsiveness.

##### Hardware cost and feasibility

- C16 Many parts (language, semantics, planner, ISA, compiler, hardware), so the complexity is unclear.
- C17 The PIFO modifications have not been realized yet.
- C18a Double buffering costs on-chip memory.
- C18b Commits must be coordinated across PEs.
- C19 The survivor link adds indirection on the dequeue path. Asks whether that costs timing at switch speed.
- C20a Coexisting subtrees need spare PIFOs, dynamic allocation and deferred reclamation.
- C20b Asks what happens when hardware resources are nearly exhausted.

##### Evaluation

- C21 The baseline is weak, so the wins are expected.
- C22 The chaotic behavior that motivates the paper is never evaluated.
- C23 Unclear whether the gain comes from consistency or just from not pausing.
- C24 Synthetic workloads and simple transitions say little about deployment.

#### Questions

- C25a Show the impact of inconsistency under realistic workloads.
- C25b Show when and why strong consistency is needed.
- C26a How would one build a PIFO?
- C26b How would one build Rio on top of a PIFO?

### Review D (weak reject)

#### Strengths

- D1 Fairly complete formalism with proofs.
- D2 Hardware realization with very good results, microsecond switching beyond the state of the art.
- D3 Well written, with an extensive related work section.

#### Weaknesses

- D4 Organization. The formalism comes before the concrete hardware and ISA.
- D5 The formalism in the body is a shell, and the important parts are in the appendix.
- D6a Contributions are not stated.
- D6b Unclear whether the tree formalism is ours or prior work.
- D7 Many terms are not explained well.
- D8 No comparison to related work in the evaluation.

#### Questions

- D9 Line 428. Why not give the complete grammar, and grammars for the other definitions too?
- D10 Line 766. Why not start with the ISA and hardware?
- D11 Line 1106. What are the delay characteristics of related work?
- D12 Can the policies and changes be defined in a competing system and compared head-to-head?

### Review E (weak accept)

#### Strengths

- E1 The DSL lets operators change policy without managing low-level state.
- E2 Trees for the old, intermediate and target policies make the transition clear.
- E3 The hardware extensions implement the guarantees, including coexistence while draining.

#### Weaknesses

##### Motivation

- E4 Organization: asks us to introduce PIFO trees before the Section 2 example.
- E5a Unclear why the two-step transition is needed.
- E5b Asks to quantify the cost of moving packets between queues.
- E6 Asks for packet sizes, the latency spike under the plain method, and how many packets would drop.
- E7 Doubts that drops matter for the example applications.

##### Evaluation

- E8 The evaluation only analyzes the three flows of the Section 2 example.
- E9 The other experiments give no clear sense of behavior at scale.
- E10 Cycles do not connect to application performance.
- E11 Asks for stop-the-world with finite buffers, to show packet loss.
- E12 Asks for delay in microseconds, with tail latency, flow completion time or deadline misses.
- E13 Asks for a realistic sequence of changes, with tenants arriving and leaving and weights changing.
- E14 The scaling paragraph is hard to follow.

##### Writing

- E15 Writing is sometimes hard to follow.

#### Questions

- E16 How many lost packets would hurt a Spotify stream? Would a retry after the change not suffice for Gmail?
- E17 What is the point of the scaling experiment? How does the size of the tree affect application performance?

### Review F (weak reject)

#### Strengths

- F1 The Section 2 example helps, with its step up from one edit to two.
- F2 The gradual-edit approach is clever.
- F3 Can believe an operator would trust a planned sequence of steps.

#### Weaknesses

- F4a The overall change is not atomic.
- F4b The introduction should say so earlier.
- F5 Non-atomic overall change is a limitation, perhaps a necessary one.
- F6 Unclear how the edit set was designed. Asks which edits were rejected for not being atomic.
- F7 Evaluation limited. Two experiments use a simple example and the other two are described briefly.
- F8 Baselines are our own. Asks for a comparison to related work, e.g. [25], which is vPIFO.
- F9 Unclear how much the evaluation exercises the planner, and whether it uses all six edits.
- F10 The introduction frames the PIFO tree formalism as a contribution, but it summarizes prior work.
- F11 Figures 7 and 8 are hard to read in black and white.

#### Questions

- F12 Are there edits we rejected because they could not be atomic?
- F13 How worrying are unexpected intermediate stages? Is there a fundamental barrier to an overall change that is both atomic and efficient?
- F14 What does the Spotify graph look like in the first experiment?
