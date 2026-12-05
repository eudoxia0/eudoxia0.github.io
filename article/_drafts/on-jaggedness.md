---
title: On Jaggedness
summary: We can't safely defer to AIs outside strictly verifiable domains.
card: on-jaggedness.webp
card_source: |
    [_The Sea of Ice_][a], [Caspar David Friedrich][b], 1823.

    [a]: https://en.wikipedia.org/wiki/File:Caspar_David_Friedrich_-_Das_Eismeer_-_Hamburger_Kunsthalle_-_02.jpg
    [b]: https://en.wikipedia.org/wiki/Caspar_David_Friedrich
---

By human standards, AIs have a very [jagged][jag] capabilities surface:

- 🟢 AI can [prove the Riemann hypothesis][rh].
- 🔴 AI writes prose that makes your eyes bleed.
- 🟢 AI [maybe broke elliptic curve cryptography][ecc].
- 🔴 AI writes the most confusing, convoluted, unreadable code you have ever seen (yet it somehow all works).

The same is true for [alignment][interp]:
observing good behaviour in one situation tells us very little about what AIs will do in novel situations.

This is not entirely true for humans.
First, because human nature is slow to change, so we have time to learn the correlates of different traits.
AIs change on a much faster timescale.
Second, because when all actors in society are human, introspection and empathy give us some intuition about how other people will act.
We don't have that across the human/AI barrier: our minds are too alien to each other.

This is a problem if you want to deploy AI where performance is not measurable,
because evidence of superhuman performance in one area tells us very little about other areas.

For example: a big idea in AI safety is that [most alignment work will have to be done by AIs very soon][al].
This is usually called "deferring to AI" or "handoff".
If you read [AI 2040][ai2040], "Plan A" is we solve alignment and "pass the torch" to the AIs in the 2040s.
That's _thirteen years_ to solve alignment, with almost all of the work being done by AIs.
But alignment is not the Riemann hypothesis, where you have a clear formalizable statement acting as a target.
In alignment, all the central questions "[pass through][rudolf]" humans in a way that can't be delegated to AIs, because if we could trust the AIs, we wouldn't need to solve alignment in the first place.

The usual answer is to handwave something about "formalization".
The AI will solve alignment and "formalize" the solution.
I'm reminded of a line from [Vilfredo Pareto][vp]:
"when it is useful to them, men will believe a theory of which they know nothing but the name".
As anyone who has tried to use logic---actual, honest-to-Christ [mathematical logic][log]---to formalize anything about the real world knows,
this is just trading one quagmire for another.
You start with a simple formal statement,
realize you have to formalize adjacent concepts,
pull on all these threads until the tapestry falls apart and you realize the world is a fractal,
and you have to formalize notions of Space, Time, Being, Nothingness, Process, Event, Agent.
If the AI can solve alignment, and prove the solution correct, the _statement_ of that proof alone would be inhumanly vast, like the [Borges story][borg] about the map of the empire that's the size of the empire.
This program will fail for the same reason [GOFAI][gofai] failed: the world is not formalizable!

You might say: "once we get to [ASI][asi], the AIs will _obviously_ be better than humans at doing alignment research, at which point we should defer to them".
The argument is very simple:

1. ASI means "an AI that is better than the best humans at all cognitive tasks".
1. Alignment research is a cognitive task.
1. Therefore, ASI will be better than humans at alignment research.

The problem here---and I think this is very underdiscussed---is that ASI is just a definition humans made up.
It's not a description of something we know exists or can exist.
The argument for why ASI is at all possible is very abstract:
"if you imagine the set of all possible minds, there's _probably_ a mind in that set that's better than humans at everything".
But this kind of abstract argumentation proves very little.

Rather, ASI is a hypothesis, a starting point for speculation about the future:
if a mind with these properties existed, what would the world look like as a result?
So we have two worlds:

- **Jagged World:** AIs are superhuman in some areas, and worse than human in many others.
  This is the world we live in today.
- **ASI World:** AIs are _vastly_ superhuman at _every_ cognitive task.
  They might still be jagged, but the jaggedness is so far above the human baseline that we don't notice it.

And this may be a lack of imagination on my part,
but it's not obvious how these two worlds connect.
The default idea is that companies will keep doing [RSI][rsi] and at some point their AIs will stumble on the secret sauce of intelligence,
the dam breaks,
and capabilities spill over from verifiable to less-verifiable domains.
And then we get ASI.
And this is conceivable,
but it's hard to think rigorously about the future when your reasoning literally includes "and then a miracle occurs".

If you compile a glossary of the AI discourse, "ASI" is one of the oldest terms we still use.
It's a survival of the pre-LLM era where we didn't have real existing AIs to study,
all we had was vague speculation about utility functions and decision theory.
Most of the ontology from that era died out: we don't talk about [tool AIs][tool] or [oracle AIs][oracle] anymore.
Yet, ASI is still here.
Maybe it's time to start unbundling this concept.

[ai2040]: https://ai-2040.com/
[al]: https://www.lesswrong.com/posts/TTFsKxQThrqgWeXYJ/how-might-we-safely-pass-the-buck-to-ai
[asi]: https://en.wikipedia.org/wiki/Superintelligence
[borg]: https://en.wikipedia.org/wiki/On_Exactitude_in_Science
[ecc]: https://words.filippo.io/nsa-advisory/
[gofai]: https://en.wikipedia.org/wiki/GOFAI
[interp]: https://transformer-circuits.pub/2026/priorities-update/index.html
[jag]: https://www.oneusefulthing.org/p/the-shape-of-ai-jaggedness-bottlenecks
[log]: https://forallx.openlogicproject.org/
[oracle]: https://www.lesswrong.com/w/oracle-ai
[rh]: https://leanprover-community.github.io/blog/posts/riemann-hypothesis/
[rsi]: https://www.dwarkesh.com/p/rsi
[rudolf]: https://www.nosetgauge.com/p/alignment-and-succession-morality
[tool]: https://www.lesswrong.com/w/tool-ai
[vp]: https://en.wikipedia.org/wiki/Vilfredo_Pareto
