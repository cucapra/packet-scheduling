# ASPLOS '27 paper 2275: author response, draft

Lines tagged "Open" need more discussion.

We thank the reviewers for their careful reading.
We first address the four concerns that several reviews share.
Beyond the word limit, we then reply to Reviews C, D, E and F in turn.

## Strengthening the motivation (Reviews C and E)

Some reviews asked about the motivation for "live" scheduling-policy updates.
To paraphrase the two main concerns:
(1) it would be helpful to have empirical evidence that scheduler reconfiguration in the status quo is problematic; and
(2) even if reconfiguration is disruptive, it might be rare.
Both are valid concerns, and we will strengthen the paper's argument on both counts:
that scheduler reconfigurations can be both disruptive and frequent, so understanding and mitigating that disruption is important.
We sketch those arguments here.

_How changes are made today, and what they cost._
In commercial switches, reconfiguring the packet scheduling policy typically entails traffic disruptions.
The impacts may not be as dire as forwarding loops or black holes, but they are nontrivial:

- In Juniper switches, [a class-of-service change drops packets][juniper].
- On Broadcom switches running Cumulus Linux, [reconfiguration requires restarting the switching daemon][cumulus].
- Advice on Tofino suggests that, while run-time configuration is possible, ["as long as these queues have packets in them the effects can be quite unpredictable"][tofino]; it is safer to make queuing changes only when traffic is not flowing.

PIFO-tree-based schedulers are not yet commercially available, but the architecture does not intrinsically prevent packet drops on reconfiguration.
Even a short glitch of one millisecond could drop up to 80,000 full-size packets (assuming 1 Tb/s and 1500-byte packets).
Rio's goals are to (1) ensure that the act of reconfiguring never itself disrupts a buffered packet and (2) provide clear, predictable rules for how in-flight traffic is handled.

[juniper]: https://networkingdocs.hpe.com/documentation/us/en/software/junos/traffic-mgmt-qfx/topics/concept/cos-qfx-series-overview.html
[cumulus]: https://docs.nvidia.com/networking-ethernet-software/cumulus-linux-43/Layer-1-and-Switch-Ports/Buffer-and-Queue-Management
[tofino]: https://community.intel.com/t/dynamic-queue-assignment-and-scheduling-in-tofino-is-runtime-modification-possible/128492

_Reconfiguration frequency._
We plan to focus the paper's motivation on practical scenarios where reconfiguration is frequent.
Public cloud networks are an example:
[the Azure Ananta load balancer][ananta] reported about 12,000 virtual-IP configuration changes per day in a 1,000-node cluster,
with bursts of hundreds per minute.
These changes come as tenants deploy, delete or migrate their services, and a scheduling policy that isolates tenants must rapidly add and remove arms to keep up with this churn.

Some systems reconfigure the network automatically in response to network telemetry.
For example, [ElasticSwitch][] reallocates rates on every server every 15 ms;
[Loom][] updates its rate limiters whenever a VM or a flow starts or stops;
and [PicNIC][] reacts to broken isolation within a millisecond.
These closed-loop approaches to reconfiguration raise the stakes for any disruptive changes.

[Open: Zhiyuan's citations on how often switch policies change.]

[Done? Or more to come? --AM]

[ananta]: https://dl.acm.org/doi/10.1145/2534169.2486026
[elasticswitch]: https://research.google/pubs/elasticswitch-practical-work-conserving-bandwidth-guarantees-for-cloud-computing/
[loom]: https://www.usenix.org/system/files/nsdi19-stephens.pdf
[picnic]: https://dl.acm.org/doi/10.1145/3341302.3342093

## Transitions as sequences of atomic edits (Reviews C and F)

Some reviews correctly note that Rio does not attempt to atomically transition between any two policies;
most require a sequence of atomic edits.
Indeed, one of our key theses is that many transitions _cannot_ be efficiently made atomic, and we will clarify this premise in the introduction.
If arbitrary atomic transitions are infeasible, the next best thing is to rigorously define what happens in the time between the old policy and the new policy—and this is what Rio provides (Theorem 6.1).

Reviewer C also critiques the transition in our running example (Figure 1), in which old packets under the old policy take priority over new packets.
This is a good point: we were trying to explain a specific case, but it presently reads like an overall prescription or restriction.
We will clarify that this is merely one possible edit sequence; that different applications may prefer different reconfiguration strategies; and that Rio supports a wide variety (demonstrated next).

Many changes give the operator a choice of strategies.
Suppose one tenant leaves as another arrives, so the operator asks to move from `Strict(hi: zoom, lo: gmail)` to `Strict(hi: zoom, lo: spotify)`.
In each of the following strategies, Rio quiesces Gmail so that it admits no new packets, waits for its backlog to drain, and then removes it.
The strategies differ in the intermediate policy that is in force while Gmail drains.
We write `gmail_q` as a reminder that `gmail` is quiesced.

- `Strict(hi: zoom, lo: gmail_q)`. Spotify traffic is dropped until Gmail is drained and removed. Then Spotify is added at the correct slot.
- `Strict(hi: zoom, lo: gmail_q, lower: spotify)`. Spotify is served at once, but yields to the Gmail backlog.
- `Strict(hi: zoom, mid: spotify, lo: gmail_q)`. Spotify takes priority, and the Gmail backlog drains on spare capacity.

In the last two strategies, a final edit moves Spotify to the `lo` priority that the operator asked for.
The last strategy answers Reviewer C's concern directly: _new traffic takes precedence over the old backlog from its very first packet_.
Every intermediate policy is something the operator can understand, and the trade-off among the three strategies is Spotify's delay versus the backlog's delay.

The specific case illustrated in Figure 1, where a new subtree takes over a flow that still has a backlog, does benefit from draining old packets before new ones.
The alternative is to move that backlog, and Section 8 shows that this stalls the scheduler in proportion to the backlog's size.

[TODO: I worry that our reviewers will not find the first sentence in the paragraph above convincing. It says, "because we are replacing Gmail with RR[Gmail, Spotify], we _must_ drain the old Gmail packets first." But the reviewer is trying to say: "but I don't want to drain the old Gmail packets first! I would like to smoothly transition from Gmail to RR[Gmail, Spotify] such that, the first time a Spotify packet arrives, it immediately starts doing a round-robin thing with the old Gmail packets. So the fact that you _must_ drain the old Gmail packets is exactly what I am complaining about!"

I don't believe we can give this reviewer what they want. Maybe I'm wrong? But I think what they want requires a costly copy of the Gmail packets between PEs, which is not something we support. (Right?) So that's too bad. But the next best thing would be to think of anything we _can_ do, to transition between P1 and P2 in Figure 1, that is at all different from what our default transition does. This would help make the case that there are multiple options, and Rio supports all the options.]

[Adrian, I tried to think of a different way to transition from Figure 1's p1 to Figure 1's p2, but I failed. That is why I invented a new source and target and showed three ways to transition between them. It is not as delightful a rebuttal as it could have been, but it is the next best thing. The truth is that Figure 1's p1-to-p2 transition is a hand-picked example that really only works with the Replace idiom. The only agency the operator has there is choosing how deep in the tree to apply Replace, and we know that deeper is better. In the current treatment, I concede briefly that giving precedence to old packets is sometimes the right move: see the paragraph that begins "The specific case illustrated in Figure 1". --AM]

## Baselines and comparison to related work (Reviews C, D and F)

To our knowledge, we are the first to tackle the problem of reconfiguring a live PIFO tree, so there is no existing system to compare against head-to-head.
Strong related work exists, but it leaves this problem open (Section 9).
For example, [vPIFO][vpifo] names runtime updating as future work, and [QVISOR][qvisor] poses seamless switching between scheduling policies as an open question.

Our stop-the-world baseline genuinely models the state of the art.
As shown above, Juniper, Broadcom and Tofino switches all stop or disturb traffic while a scheduling change is installed, and our baseline does the same.
Our baseline is generous in two ways:

- It has an unbounded input queue, so it never drops a packet.
- It stops for only 1024 cycles, about one microsecond. Real outages are tens of thousands of times longer: reprogramming a Tofino switch interrupts traffic for up to 50 ms ([Krude et al.][krude]), and even Barefoot's own optimized update path interrupts it for up to 31 ms ([Fast Refresh][fastrefresh]).

Reviewer C asks whether Rio's advantage comes from consistency or simply from not pausing.
We address this with our second baseline (Section 8).
It is built from Rio's own mechanisms, so it is just as consistent as Rio and never pauses the scheduler either.
But instead of confining the change to the smallest subtree, it replaces the whole tree at the root.
Under this root-level replace baseline, Zoom still sees a peak delay of 411 cycles, versus a peak delay of 23 cycles under Rio.
So avoiding a pause is not enough, and the gain comes from confining the change to the subtree that needs it.

[vpifo]: https://doi.org/10.1145/3651890.3672270
[qvisor]: https://conferences.sigcomm.org/hotnets/2023/papers/hotnets23_alcoz.pdf
[krude]: https://doi.org/10.1145/3359993.3366643
[fastrefresh]: https://opennetworking.org/wp-content/uploads/2018/12/Tofino_Fast_Refresh.pdf

## Scale and realism of the evaluation (Reviews C, E and F)

Reviewer E notes that the evaluation seems to cover only the three flows of Section 2.
It covers more: the scaling experiment grows the tree from 4 to 64 flows, and the multi-edit experiment reweights two tenants, admits four, and retires one in a fourteen-flow tree.
Across the experiments, all six edits in our grammar (Section 4.2) are exercised.
We will make this clearer in the paper.

Reviewer E also asks what the scaling experiment shows.
It picks one change—admitting a new tenant at the root—and attempts that same change on trees of different sizes.
The change happens to take Rio 21 instructions, and Rio stays at 21 as the tree grows, while both baselines grow by more than an order of magnitude because they reinstall every tenant.
Trees in deployment can be large, so it is a strength of Rio's design that the cost of a change does not grow with the size of the tree.
We will rewrite the paragraph to clarify.

Reviewers C and E also ask for larger and more realistic experiments.
PIFO trees have not yet reached commercial switches, so there are no production traces of a PIFO tree being reconfigured, and synthetic workloads let us control the backlog and isolate the transition.
We could run much larger trees, but they would repeat the scaling result: Rio's cost follows the change, not the tree.
An experiment is worth adding when it tests something new.
We have two ideas of that kind, and would be happy to add them to the paper:

- A stop-the-world baseline with finite buffers that drops packets during the stop, paired with senders that run congestion control and retransmit packets. This models what many would see as the natural alternative to Rio, and it would measure what a drop really costs in delay and throughput.
- An experiment in which a new change request arrives while an earlier transition is still in flight. Rio does not yet address this case, so the experiment would show where it falls short and would motivate a future-work section on overlapping requests.

We will also report delays in microseconds, with tail latency, alongside cycle counts.

[Adrian, a worry about the first idea. It will be tricky to build, since our simulator would need senders that run congestion control and retransmit. It may also... work really well: if congestion control recovers cheaply from short stops, the baseline could beat Rio on raw performance, which would be awkward. The philosophical point stands either way, since dropping packets and letting congestion control take over is _still a scheduling decision_, and Rio's point is that such decisions should be explicit and not implicit. Is it wise to offer this experiment anyway? --AM]

[Adrian, a second question: is the second idea wise in terms of sales? Scientifically I like it: it is honest, and it points to clear future work. It also answers Reviewer C's question about overlapping requests. But it does put a weakness of Rio on display. --AM]

## Replies per reviewer

### Review C

> However, the paper provides little quantitative results showing the severity of these problems in practice.

Please see "Strengthening the motivation" above.

> Specifically, unlike consistent forwarding updates, where transient inconsistencies can cause forwarding loops, black holes, and reachability violations, inconsistent scheduling updates primarily affect packet departure order, bandwidth allocation, and queueing latency. They occur over a short period and are not that severe. Modern switches process packets at nanosecond timescales and operate at terabit-per-second rates.

Some specifics to bear in mind, in addition to our replies above:

- Today's scheduling changes do not happen at nanosecond timescales, e.g., reprogramming a Tofino switch interrupts traffic for up to 50 ms, and even Barefoot's optimized update path interrupts it for up to 31 ms.
- Rio brings a change down to the nanosecond scale: it installs the change described in Section 2 in 28 cycles (Table 2).

> How long does the chaotic period actually last? How many packets and flows are affected?

To our knowledge, no one has measured the chaotic period itself, since today's switches do not define their behavior during a change.
The outages we know of last up to 50 ms on Tofino, and at 1 Tb/s a single millisecond affects up to 80,000 full-sized packets.

> How frequently do operators perform structural scheduling policy updates?

Please see "Strengthening the motivation" above.

> What are the implications for application-level performance?

One serious implication is for tenant isolation.
In a real deployment, the tenants that share a scheduler may compete with each other and may not trust each other.
The scheduler is a key part of the mechanism that keeps them isolated.

In our running example, the change (adding Spotify) is meant not to affect Zoom at all.
Under stop-the-world, Zoom's peak delay is a function of the length of the stop: we chose a generous stop of 1024 cycles, so Zoom's peak delay is 1050 cycles; a more realistic stop of 50 ms would cause a noticeable lag for Zoom.
Crucially, _Zoom may belong to one tenant who has paid top dollar for better priority_ and _Gmail and Spotify may belong to a competing tenant_.
So the competing tenant's change costs the Zoom tenant significant lag.
Under Rio, Zoom's peak delay stays at 23 cycles.

[Adrian, please look at the reply above. It answers with a tenant-isolation argument built on Table 2. Should we also make the stop-length point above the fold, in "Baselines and comparison to related work"? There, it would explain why the stop-the-world numbers in Table 2 look small: they _scale with the stop_, and we chose a super generous stop length.]

> The proposed consistency semantics are not justified. Rio defines atomicity, completeness, and non-disruption as desirable properties of policy edits, but it is unclear whether these properties align with practical scheduling objectives. For example, when an operator reconfigures a scheduler to avoid performance isolation, preserving the scheduling decisions of previously buffered packets may be counterproductive.

Atomicity tells the operator which policy is in force at every step (Theorem 6.1).
Completeness means any policy can be reached without stopping the world.
Non-disruption means the act of editing never drops, reorders, or re-ranks a buffered packet, so it adds no artifacts of its own to the schedule.
To the reviewer's example: the operator _can_ put new traffic ahead of the old backlog, as the third strategy in "Transitions as sequences of atomic edits" above shows.

> The atomicity of individual edits does not guarantee desirable end-to-end policy transitions. As shown in Figure 1, Rio introduces intermediate policies that prioritize previously buffered packets over newly arriving packets, potentially violating the bandwidth allocation and latency objectives of the target policy.

Please see "Transitions as sequences of atomic edits" above.

> The completion of a transition also depends on draining affected subtrees, which may take arbitrarily long under certain scheduling disciplines.

This is true: Rio guarantees safety (each edit is atomic and non-disruptive), but not liveness, as we admit in Section 7.2.

[Adrian, I am itching to make a stronger thesis-level claim here, that _no one can guarantee liveness_. The problem is that it requires me to explain Appendix A.4 here (where we argue that removing a subtree that still holds packets is ill-advised). It is a bit tricky, because the reviewers are not required to read the appendices. What are your thoughts? --AM]

> It would be good to discuss how Rio handles concurrent or overlapping reconfig. requets, explore the trade-offs between consistency and responsiveness, etc.

These are excellent follow-on ideas, and we hope to explore them in future work.
In particular, handling overlapping requests would let the operator abort a transition that is taking too long.
The three strategies in "Transitions as sequences of atomic edits" above already offer one such trade-off between consistency and responsiveness.

> The architectural complexity of Rio is unknown. ... Rio makes nontrivial modifications to the PIFO architecture (which have not been realized yet).

We implemented Rio's modifications in SpinalHDL on an existing open-source PIFO, and synthesized them for a Xilinx FPGA (Section 8).
Sections 7.3 and 7.4 and Table 3 detail the costs that the reviewer is concerned about.

[Open: Zhiyuan, the reviewer also asks what happens when there is no spare PIFO capacity for the survivor. What should we say?]

> The weak baseline makes Rio's performance advantages largely expected

Please see "Baselines and comparison to related work" above.

> the chaotic reconfiguration behavior motivating the paper is not evaluated.

The first experiment offered in "Scale and realism of the evaluation" above would explore this, and we look forward to adding it to the paper.
The _policy_ in force during that experiment will still be impossible to explain, but we will at least be able to measure how long the chaos lasts and which flows are affected the most.

> Without more competitive baselines, it is unclear whether the benefits stem from strong consistency or simply avoiding scheduler suspension.

Please see "Baselines and comparison to related work" above.

> The synthetic workloads and simple policy transitions provide limited insight into realistic deployment scenarios.

Please see "Scale and realism of the evaluation" above.

#### Questions to be addressed in the author response

> Please the impact of transient scheduling inconsistencies under realistic workloads and demonstrate when and why strong consistency is necessary.

PIFO trees have not yet reached commercial switches, so there are no realistic traces of their reconfiguration to replay.
"Scale and realism of the evaluation" above explains our synthetic workloads and offers two new experiments.

Strong consistency matters whenever the operator needs to know how traffic is treated during a change, for example to keep tenants isolated (see our reply on application-level performance above).
Today's alternatives—drops, recirculation, or undefined behavior—are each a tacit scheduling decision, and Rio makes that decision explicit.

> Please discuss the feasibility of implementing Rio's architecture, especially (a) how to build PIFO and (2) how to build Rio atop.

(a) [Sivaraman et al.][pifo] designed PIFO hardware for a 64-port, 10 Gb/s switch and synthesized it at 1 GHz in 16 nm, with under 4% area overhead.
Our implementation builds on their open-source PIFO code.

(b) Section 7 adds two mechanisms to a PIFO tree: double-buffered tables with a delay-aligned commit, and the survivor link.
Sections 7.3 and 7.4 and Table 3 give their costs.

[Adrian, the replies I've drafted above feel like they just restate the paper. Are you seeing anything that I'm not seeing? Is the reviewer asking something a bit more intelligent than I think? --AM]

[pifo]: https://doi.org/10.1145/2934872.2934899

### Review D

> The paper is poorly organized. The formalism and language and language and abstract parts are presented first. The concrete--the hardware, an ISA, the bottom up pieces is presented afterwards.

We will move the hardware and its ISA (Section 7) ahead of the formalism, so that the formal model abstracts over a concrete design.

> The formalism in the main paper is just a shell of the real thing, without enough detail to judge its value.

We will make the grammar at line 428 complete.
We will also move more of Appendix A into the main body, as space allows.

> The paper doesn't outline its major contributions. As an outsider, I wasn't sure if the tree formalism/language is based on prior work or whether it's introduced in this work.

We will add an explicit list of contributions to the introduction.
PIFO trees, and hardware to run them, are the work of [Sivaraman et al.][pifo], and the formal model we use is adapted from [Mohan et al.][mohan] (Section 5.1).
Our policy language is a formal core of the language of [vPIFO][vpifo], one of the many designs that have since extended PIFO trees (Section 9).
The edits, their semantics and proofs, the planner, and the hardware extensions are new.
We will also define each term where it first appears.

> The evaluation does not contain any comparison to related work. E.g. can we define scheduling policies and changes in any competing system and evaluate them head-to-head?

Please see "Baselines and comparison to related work" above.

> 1106: what are the delay characteristics of related work?

Please see "Strengthening the motivation" and "Baselines and comparison to related work" above, which give the delays of today's switches.
Among the systems we discuss, FlexCore reconfigures a running switch program without disruption in about half a second (Section 8).

### Review E

> The evaluation is limited, as it only analyzes the 3 flows presented in the example section 2

Please see "Scale and realism of the evaluation" above.

> The writing is sometimes difficult to follow.

We will revise the writing, starting with the passages that the reviewer points out.

> It would be good to introduce the concept of PIFO trees more before diving into the example in section 2 that needs PIFO trees.

We will introduce PIFO trees before the example in Section 2.

> From the introduction and the example in section 2, it is also unclear why the 2-step transition is needed.

A single step would have to move the Gmail backlog into the new subtree, so its cost would grow with the backlog.
Section 8 measures two alternatives: they stall the scheduler for about 1 and 3 cycles per buffered packet, while Rio does not stall it at all.
At the largest backlog we tested, 341 packets, that is a stall of about 340 or 1010 cycles.
We will explain this further in Section 2.

> For a spotify stream, how many packets would have to be lost to account for a negative user experience. Similarly, for gmail, wouldn't a retry after the new policy is in place suffice?

The answer depends on the application, and we do not claim a number.
The larger harm falls on traffic that is meant to be unaffected.
Under stop-the-world, Zoom's delay grows with the length of the stop, and a realistic stop of 50 ms would create noticeable lag on a Zoom call.
This is unacceptable because Zoom may belong to a different tenant than the tenant who runs Gmail and seeks to add Spotify.
A Gmail retry would recover Gmail's packets, but it cannot undo the lag imposed on the Zoom tenant.

> However, the other experiments are not providing a clear intuition of how the system performs at scale, and the cycles metric that is used does not give a clear intuition about how this relates to end-to-end application performance.

Please see "Scale and realism of the evaluation" above.

> Measure the consequences of finite buffering for stop-the-world and show how Rio addresses this problem.

Please see the first experiment offered in "Scale and realism of the evaluation" above.

> Figure 8 reports packet delay, but only in cycles. Report time (in msec/microsec), along with tail latency, flow completion time, or deadline violations for latency-sensitive traffic.

We will report delays in microseconds, with tail latency, alongside cycle counts.

> Evaluate more complex, or if possible, realistic sequences of policy changes. Show a scenario in which tenants arrive and depart, weights change, and traffic is reorganized through several successive policies.

Our fourth experiment (Section 8) makes such a change in one request: it reweights two tenants, admits four tenants, and retires one tenant.
Please see "Scale and realism of the evaluation" above.

> Specifically, the Scaling in the size of the tree paragraph is very difficult to follow. What is the point of this experiment? How does the size of the tree impact the application performance?

The point of this experiment is to show that the cost of a change under Rio depends on the size of the _change_, not the size of the _tree_.
Trees in deployment can be large, so this is a real strength of Rio's design.

The experiment fixes one change—admitting a new tenant at the root—and makes that change on trees of 4 to 64 flows.
Rio installs the change in 21 instructions, and stays at exactly 21 instructions on every tree.
Both baselines grow by more than an order of magnitude, because they reinstall every tenant, whether the change is meant to affect it or not.
Traffic sees the same pattern: under Rio, an untouched flow sees at most a few tens of cycles of added delay even in the 64-flow tree, while whole-tree prefill costs it hundreds of cycles, and more as the tree grows.

### Review F

> Each policy edit is atomic, but the overall policy change in not atomic--- a packet may be scheduled based on some (arbitrary?) partway transformed policy. I would have liked this to be more clear in the introduction, I was slightly confused/had to figure this out while reading Section 2. This does also seem like a limitation of the approach, although perhaps a necessary one for practical (efficiency) reasons.

Please see "Transitions as sequences of atomic edits" above.
We will make this clear in the introduction.

> The evaluation seems limited. The first two of the four experiments involve a fairly simple artifical example, the latter two seem a bit more interesting, but are described only briefly. From the descriptions, it is still not clear to me how realistic/real world the latter two experiements are.

Please see "Scale and realism of the evaluation" above.

> The baselines used are designed by the authors, it would be more convincing to see a comparison to related work (for instance [25]) in the evaluation.

Please see "Baselines and comparison to related work" above.

> It's not clear to me how much the evaluation stresses the transition planner, or if it even uses/involves all six possible edits.

Our fourth experiment exercises the planner most.
No single edit makes that change, so the planner decomposes the request into a sequence of edits, some of which must wait for a drain (Section 8).
Across the experiments, all six edits are exercised (see "Scale and realism of the evaluation" above).

> The introduction seems to frame the formalism of PIFO trees as a contribution, however, this is (I think fairly directly) a summary of existing work.

PIFO trees, and hardware to run them, are the work of [Sivaraman et al.][pifo], and the formal model we use is adapted from [Mohan et al.][mohan] (Section 5.1).
Many others have since extended PIFO trees, including [vPIFO][vpifo] and the designs we survey in Section 9.
We will credit this rich line of work clearly in the introduction, alongside an explicit list of our own contributions.

[mohan]: https://doi.org/10.1145/3622845

> Figure 7 and Figure 8 are hard to read in black and white

We will add distinct marker shapes to Figures 7 and 8.

#### Questions to be addressed in the author response

> Are there edits you considered but rejected because they could not be atomic?

Yes, two:

- Deleting a subtree that still holds packets.
  We explored this, and it is a bad idea in a PIFO tree because the deletion is not just limited to the dropped packets but also makes an implicit scheduling decision about the surviving packets.
  Appendix A.4 discusses this at length, and we would be happy to promote that discussion into the main paper.
- Inserting a new node above a live subtree.
  We ruled this out because it would move every buffered packet in the live subtree, which is expensive in a PIFO tree setting: the hardware maps each level of the tree to its own PE (Section 7.1), so this change would require a massive movement of buffered packets (Section 7.4).
  `Designate` and `Undesignate` exist to avoid that movement.

> How large of a concern are unwanted/unpredicted "intermediate stages" when translating from one policy to another? Do you think there are _fundamental_ barriers to _overall_ policy updates that are both atomic and efficient?

Unwanted intermediate stages are a modest concern, because none of them comes as a surprise.
The planner proposes the whole sequence of edits, and the operator can read the whole plan (every intermediate policy, and every guard it waits on) and then accept or reject the plan before it begins to run (Section 6.4).
An operator who prefers other intermediate policies can also write the sequence of edits directly (Section 2).

Yes, we believe there are fundamental barriers.
"Transitions as sequences of atomic edits" above, and our answer to the previous question, give the details.

> The evaluation shows graphs for gmail/zoom throughout the first experiment, but not for spotify--- what does the graph for spotify show?

We have the data, and we will add the panel.
Spotify's peak delay is 709 cycles under Rio, 714 cycles under root-level replace, and 1606 cycles under stop-the-world.
Its median delay is 45, 43 and 1256 cycles respectively.
Under both replace mechanisms, Spotify's earliest packets wait in the new subtree while the old Gmail backlog drains ahead of them, as the transitional policy of Figure 1 dictates.
