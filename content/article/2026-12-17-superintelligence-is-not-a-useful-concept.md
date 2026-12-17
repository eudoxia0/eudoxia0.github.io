+++
title = "Superintelligence Is Not a Useful Concept"
description = "We need a better ontology for thinking about powerful AI."

[extra]
card = "superintelligence-is-not-a-useful-concept.webp"
card_source = """Detail from [_Aristotle with a Bust of Homer_][a], [Rembrandt][b], 1653.

[a]: https://en.wikipedia.org/wiki/Aristotle_with_a_Bust_of_Homer
[b]: https://en.wikipedia.org/wiki/Rembrandt"""
+++

I argue that the concept of "superintelligence" doesn't help us think usefully and rigorously about the future.
For three reasons: it's too broad, it's too strong, and it doesn't help us think about the transition to a future with advanced AI.

First: "superintelligence" is too broad.
At the far end, it means "a Dyson sphere that has spent thousands of years self-optimizing".
At the near end, it means "something Anthropic or OpenAI [might build in 2027][aifp]".
It's not always clear which end of the spectrum people are talking about.
And this expansiveness makes it possible for people to engage in [radial category juking][vgel], where they rhetorically shift from one end of the spectrum to another within the same discussion.

Second: "superintelligence" means "far better than the top humans at all cognitive tasks", which is too strong a definition to be useful.
Persuasion, strategy, coordination etc. are all cognitive tasks, so by definition a superintelligence is better than you at everything.
If it's far better than the most charismatic humans at persuasion, then it's basically [The Mule][mule]: it can charm the researchers, the lab CEO, and so on, until it takes over the world.
You can't really wargame this:
a superintelligence is a mind which by definition always wins, and this doesn't tell you much except "don't build it".
And that's fine as a warning.
But AI companies keep racing ahead, and to respond to change we need to think about the properties of concrete, near-term AI systems.

A big problem here is [we don't know the _absolute_ range][bb] of most cognitive abilities.
We know the human range, but we don't know how far beyond the human range it is possible to go.
We know, [empirically][lean], that it's possible for AI to be superhuman at math.
But is superpersuasion (which is very hard to concretely define) possible?
I don't know.
Superintelligence might turn out to be an unreachable theoretical ceiling.

Finally, there's the problem of the transition.
The concept of superintelligence lets you ask: "assuming a mind with these properties exists, what does the world look like?".
But it is silent on how we get from here to there.
Right now we have two worlds:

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
It's a survival of the pre-LLM era, when we didn't have real existing AIs to study,
and we had to rely on mathematical formalisms which, by their nature, are an unreachable ceiling.
Most of the ontology from that era died out: we don't talk about [tool AIs][tool] or [oracle AIs][oracle] anymore.
Yet, ASI is still here.
Maybe it's time to start unbundling this concept.

I don't know what a better ontology looks like yet, but [Helen Toner][ht] has written two very good posts in this vein: [_Taking Jaggedness Seriously_][jag] and [_Minimum Viable Superintelligence_][mvsi].

[aifp]: https://blog.aifutures.org/p/q35-timelines-update-looks-like-the
[bb]: {{ config.base_url }}/article/asi-as-a-black-box/
[ht]: https://en.wikipedia.org/wiki/Helen_Toner
[jag]: https://helentoner.substack.com/p/taking-jaggedness-seriously
[lean]: https://leanprover-community.github.io/blog/posts/riemann-hypothesis/
[mule]: https://en.wikipedia.org/wiki/The_Mule_(Foundation)
[mvsi]: https://helentoner.substack.com/p/minimum-viable-superintelligence
[oracle]: https://www.lesswrong.com/w/oracle-ai
[rsi]: https://www.dwarkesh.com/p/rsi
[tool]: https://www.lesswrong.com/w/tool-ai
[vgel]: https://vgel.me/notebook/why-does-it-matter-if-we-dont-know-what-a-persona-is/
