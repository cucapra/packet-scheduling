# ASPLOS '27 paper 2275: author response, draft

Lines tagged "Open" need more discussion.

We thank the reviewers for their careful reading.
We first address the four concerns that several reviews share.

## Strengthening the motivation (Reviews C and E)

Some reviews asked about the motivation for "live" scheduling-policy updates.
To paraphrase the two main concerns:
(1) it would be helpful to have empirical evidence that scheduler reconfiguration in the status quo is problematic; and
(2) even if reconfiguration is disruptive, it might be rare.
Both are valid concerns, and we plan to revise the paper to make stronger cases in both cases:
that scheduler reconfigurations can be both disruptive and frequent, so understanding and mitigating that disruption is important.
We sketch those arguments here.

_How changes are made today, and what they cost._
In commercial switches, reconfiguring the packet scheduling policy typically entails traffic disruptions.
The impacts may not be as dire as forwarding loops or black holes, but they are nontrivial:

* In Juniper switches, [a scheduling policy change causes dropped packets][juniper]. [TODO: I can't quite find the smoking gun behind that link... is it there? --AS]
* On on Broadcom switches running Cumulus Linux, [reconfiguration requires restarting the switching daemon][cumulus].
* Advice on Tofino suggests that, while run-time configuration is possible, ["as long as these queues have packets in them the effects can be quite unpredictable"][tofino]; it is safer to make queuing changes only when traffic is not flowing.

PIFO-tree-based schedulers are not yet commercially available, but the architecture does not intrinsically prevent packet drops on reconfiguration.
Even a short glitch of one millisecond would drop about 80,000 full-size packets (assuming 1 Tb/s and 1500-byte packets).
Rio's goals are to (1) avoid dropping packets and (2) provide clear, predictable rules for how in-flight traffic is handled.

[juniper]: https://www.juniper.net/documentation/en_US/junos/topics/concept/cos-qfx-series-overview.html
[cumulus]: https://docs.nvidia.com/networking-ethernet-software/cumulus-linux-43/Layer-1-and-Switch-Ports/Buffer-and-Queue-Management
[tofino]: https://community.intel.com/t/dynamic-queue-assignment-and-scheduling-in-tofino-is-runtime-modification-possible/128492

_Reconfiguration frequency._
We plan to focus the paper's motivation on practical scenarios where reconfiguration is frequent.
Public cloud networks are an example:
[the Azure Ananta load balancer][ananta] reported about 12,000 virtual-IP configuration changes per day in a 1,000-node cluster,
with bursts of hundreds per minute.
Scheduling policies must reflect these changes.

Some systems reconfigure the network automatically in response to network telemetry.
For example, [ElasticSwitch][] changes rate allocation on every server 60 times a second;
[Loom][] updates its rate limiters whenever a VM or a flow starts or stops;
and [PicNIC][] reacts to broken isolation within a millisecond.
These closed-loop approaches to reconfiguration raise the stakes for any disruptive changes.
[TODO: I took a look at the ElasticSwitch paper and couldn't find anything that was 60 Hz... is there any chance that it's an interval of 60 ms (the "GP period"), which is about 17 Hz? --AS]

[Open: Zhiyuan's citations on how often switch policies change.]

[flexcore]: https://www.usenix.org/system/files/nsdi22-paper-xing.pdf
[ananta]: https://dl.acm.org/doi/10.1145/2534169.2486026
[elasticswitch]: https://research.google/pubs/elasticswitch-practical-work-conserving-bandwidth-guarantees-for-cloud-computing/
[loom]: https://www.usenix.org/system/files/nsdi19-stephens.pdf
[picnic]: https://dl.acm.org/doi/10.1145/3341302.3342093

## Transitions as sequences of atomic edits (Reviews C and F)

Some reviews correctly note that Rio does not attempt to atomically transition between any two policies;
most require a sequence of atomic edits.
Indeed, one of our key theses is that many transitions _cannot_ be efficiently made atomic, and we will clarify this premise in the introduction.
If arbitrary atomic transitions are infeasible, the next best thing is to rigorously define what happens in the time between the old policy and the new policy—and this is what Rio provides (Theorem 6.1).

Reviewer C also critiques our planner's simple "fallback" approach to implementing arbitrary transitions, in which old packets under the old policy take priority over new packets (illustrated in Figure 1).
This is a good point: we placed too much emphasis on this specific example.
We will clarify that this is only one possible edit sequence; that different applications may prefer different reconfiguration strategies; and that Rio supports a wide variety.

The example in Figure 1 gives old packets priority because a new subtree takes over the flows of a running subtree, and the old subtree must drain before it can be removed.
Many other changes do not replace a running subtree.
Reweighting a subtree or adding a fresh arm, for example, affects every packet that arrives after the edit and gives old packets no particular priority.
In general, a change can usually be orchestrated in more than one way, and these ways have different trade-offs.
For instance, in Section 8 we compare replacing the whole tree with replacing only the Gmail leaf, and the two treat Zoom very differently.

[TODO: I worry that our reviewers will not find the first sentence in the paragraph above convincing. It says, "because we are replacing Gmail with RR[Gmail, Spotify], we *must* drain the old Gmail packets first." But the reviewer is trying to say: "but I don't want to drain the old Gmail packets first! I would like to smoothly transition from Gmail to RR[Gmail, Spotify] such that, the first time a Spotify packet arrives, it immediately starts doing a round-robin thing with the old Gmail packets. So the fact that you *must* drain the old Gmail packets is exactly what I am complaining about!"

I don't believe we can give this reviewer what they want. Maybe I'm wrong? But I think what they want requires a costly copy of the Gmail packets between PEs, which is not something we support. (Right?) So that's too bad. But the next best thing would be to think of anything we *can* do, to transition between P1 and P2 in Figure 1, that is at all different from what our default transition does. This would help make the case that there are multiple options, and Rio supports all the options.]

## Baselines and comparison to related work (Reviews C, D and F)

## Scale and realism of the evaluation (Reviews C, E and F)

## References

[1] Intel Community. Dynamic Queue Assignment and Scheduling in Tofino: Is Runtime Modification Possible? December 2024. https://community.intel.com/t/dynamic-queue-assignment-and-scheduling-in-tofino-is-runtime-modification-possible/128492

[2] Juniper Networks. Junos OS: Understanding CoS on QFX Series switches. https://www.juniper.net/documentation/en_US/junos/topics/concept/cos-qfx-series-overview.html

[3] NVIDIA. Cumulus Linux 4.3: Buffer and Queue Management. https://docs.nvidia.com/networking-ethernet-software/cumulus-linux-43/Layer-1-and-Switch-Ports/Buffer-and-Queue-Management

[4] J. Xing et al. Runtime Programmable Switches. NSDI 2022.

[5] P. Patel et al. Ananta: Cloud Scale Load Balancing. SIGCOMM 2013.

[6] ElasticSwitch, SIGCOMM 2013.
