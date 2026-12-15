+++
title = "On Handover"
+++

I often think that one argument against [utilitarianism][util] is that it makes you untrustworthy:
a [deontologist][de] believes "let justice be done, though the world perish",
and this stubborn adherence to rules makes them more predictable,
and easier to cooperate with.
Utilitarians are the opposite of stubborn: their moral commitments might flip overnight because one cell in a spreadsheet changed slightly[^fn1].
And that makes it harder to cooperate with them in an iterated game.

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

[util]: https://utilitarianism.net/
[de]: https://plato.stanford.edu/entries/ethics-deontological/
[judge]: https://www.polarislab.org/#/blog/invisible-clerk
[ant]: https://connorsscratchpad.substack.com/p/i-dont-believe-dario-amodeis-disavowal
[scot]: https://en.wikipedia.org/wiki/No_true_Scotsman
