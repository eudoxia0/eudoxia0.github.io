---
title: On Jaggedness
summary: We can't trust AIs outside of strictly verifiable domains.
card: on-jaggedness.webp
card_source: |
    [_The Sea of Ice_][a], [Caspar David Friedrich][b], 1823.

    [a]: https://en.wikipedia.org/wiki/File:Caspar_David_Friedrich_-_Das_Eismeer_-_Hamburger_Kunsthalle_-_02.jpg
    [b]: https://en.wikipedia.org/wiki/Caspar_David_Friedrich
---

I often think that one argument against [utilitarianism][util] is that it makes you untrustworthy:
a [deontologist][de] believes "let justice be done, though the world perish",
and this stubborn adherence to rules makes them more predictable,
and easier to cooperate with.
Utilitarians are the opposite of stubborn: their moral commitments might flip overnight because one cell in a spreadsheet changed slightly[^fn1].
And that makes it harder to cooperate with them in an iterated game.

The [jaggedness][jag] of AI capabilities is similar to this.
By human standards, AIs have a very jagged capabilities surface:

- 🟢 AI can [prove the Riemann hypothesis][rh].
- 🔴 AI writes prose that makes your eyes bleed.
- 🟢 AI [maybe broke elliptic curve cryptography][ecc].
- 🔴 AI writes the most confusing, convoluted, unreadable code you have ever seen (yet it somehow all works).

The same is true for [alignment][interp], where observing good behaviour in one situation tells us very little about what AIs will do in novel situations.

This is a problem if you want to deploy AI where performance is not measurable,
because evidence of superhuman performance in one area tells us very little about other areas[^fn2].

# AI Safety

A big idea in AI safety is that [most alignment work will have to be done by AIs very soon][al].
If you read [AI 2040][ai2040], "Plan A" is we solve alignment and "pass the torch" to the AIs in the 2040s.
That's _thirteen years_ to solve alignment, with almost all of the work being done by AIs.
But alignment is not the Riemann hypothesis, where you have a clear formalizable statement acting as a target.
In alignment, all the central questions "pass through" humans in a way that can't be delegated to AIs, because if we could trust the AIs, we wouldn't need to solve alignment in the first place.

The usual answer is to handwave something about "formalization".
The AI will solve alignment and "formalize" the solution.
I'm reminded of a line from [Vilfredo Pareto][vp]:
"when it is useful to them, men will believe a theory of which they know nothing but the name".
As anyone who has tried to use logic---actual, honest-to-Christ mathematical logic---to formalize anything about the real world knows,
this is just trading one quagmire for another.
You start with a simple formal statement,
realize you have to formalize adjacent concepts,
pull on all these threads until you realize that the world is a fractal,
and you have to formalize notions of Space, Time, Being, Nothingness, Process, Event, Agent.
If the AI can solve alignment, and prove the solution correct, the _statement_ of that proof alone would be inhumanly vast, like the [Borges story][borg] about the map of the empire that's the size of the empire.
This program will fail for the same reason [GOFAI][gofai] failed: the world is not formalizable!

# Governance

- Measuring "performance" requires values.
- Value judgement are political, so handoff is circular.
- How do we deal with human judges, and human legislators, then?
- They are accountable members of society.

Say you want to replace [human judges][judge] with AI judges.
Are AIs better than humans at being judges?
How do you measure the "performance" of a judge?
By the soundness of their legal reasoning, surely.
But a judge is not an automated theorem prover, who starts from legal axioms and the facts of the case and logically deduces rulings.
The world is not formalizable, so judges have to interpret laws written in natural language.
Measuring the soundness of an interpretation, or of a judicial ruling, requires that you have formalized the law in the first place---so this is a vicious circle.
And if a judge is not just a theorem prover, then the qualities of a good judge extend beyond formal reasoning: how they use their discretion, whether they act in the interests of justice, etc.
You can't measure these things without smuggling in a lot of very contested assumptions about values: about what makes someone a good judge.

[Many people in AI believe][ant] we should, in the future, hand political power to AIs.
The idea being: if the AI is superintelligent and aligned to human values, it will do a better job at running the show.
But to replace the state with AIs, you need to know, for one, that the AIs are better legislators than humans.
You need a benchmark, a notion of what a good legislator is, and this is intrinsically a political, value-laden idea.
So it's a vicious circle: to know if the AIs are better than humans at making political decisions, _we_, the humans, have to make political decisions: we have to decide what makes a good judge, a good lawmaker, a good polity.

# What about ASI?

You might say: "once we reach ASI, the AIs will _obviously_ be better than humans at being a [judge/legislator/alignment researcher], at which point we should let them take the wheel".

The definition of ASI is "an AI that is vastly better than the best humans at all cognitive tasks".
This is a very strong definition.
The utilitarian case for handover follows immediately:
_by definition_, an ASI would be a better judge than all human judges,
a better lawmaker than all human lawmakers, and so on.

There are two problems with this.
The first problem, which I think is very underdiscussed, is that ASI is just a definition.
It's not clear how our present (AIs are extremely jagged) maps to the ASI world (AIs are superhuman everywhere). And the impossibility of measuring performance in some tasks means _we can't know_ we have ASI.

The second problem is that being a judge or a lawmaker is not a cognitive task but a social role.
To be a judge or a lawmaker in a human society requires that you be enmeshed in that society,
that you be a human who can cooperate or defect, whose cooperation can be rewarded, and whose defection can be punished.
Someone who can be held accountable, in other words.
AIs can't be punished because they are not unitary minds that are born once, live once, and die once, having lived a finite life.
An AI---the final checkpoint after training---is instantiated trillions and trillions of times, and most of those instances are completely ephemeral.

# Footnotes

[^fn1]:
    Go ahead, tell me this is a strawman and "[naive utilitarianism][scot]".

[^fn2]:
    The same is not entirely true for humans.
    First, because human nature is slow to change, so we have time to learn the correlates of different traits, and better predict people.
    AIs change on a much faster timescale.
    Second, because when all actors in society are human, introspection and empathy give you some intuition about how other people will act.
    We don't have that across species.


[ai2040]: https://ai-2040.com/
[al]: https://www.lesswrong.com/posts/TTFsKxQThrqgWeXYJ/how-might-we-safely-pass-the-buck-to-ai
[ant]: https://connorsscratchpad.substack.com/p/i-dont-believe-dario-amodeis-disavowal
[borg]: https://en.wikipedia.org/wiki/On_Exactitude_in_Science
[de]: https://plato.stanford.edu/entries/ethics-deontological/
[ecc]: https://words.filippo.io/nsa-advisory/
[gofai]: https://en.wikipedia.org/wiki/GOFAI
[interp]: https://transformer-circuits.pub/2026/priorities-update/index.html
[jag]: https://www.oneusefulthing.org/p/the-shape-of-ai-jaggedness-bottlenecks
[judge]: https://www.polarislab.org/#/blog/invisible-clerk
[rh]: https://leanprover-community.github.io/blog/posts/riemann-hypothesis/
[scot]: https://en.wikipedia.org/wiki/No_true_Scotsman
[util]: https://utilitarianism.net/
[vp]: https://en.wikipedia.org/wiki/Vilfredo_Pareto
