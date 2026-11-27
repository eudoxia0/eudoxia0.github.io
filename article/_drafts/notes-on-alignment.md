---
title: Notes on Alignment
summary: What do we mean by AI alignment?
card: notes-on-alignment.webp
card_source: |
    Detail from [_Sisyphus_][a], [Franz von Stuck][b], 1920.

    [a]: https://commons.wikimedia.org/wiki/File:Sisyphus_by_von_Stuck.jpg
    [b]: https://en.wikipedia.org/wiki/Franz_von_Stuck
---

This post is an effort to understand AI alignment better.

# Contents
{: .no_toc }

1. toc
{:toc}

# The Rhetorical Definition

A lot of people I talk to seem to view alignment as: "the property that, if a
superintelligent AI has it, leads to utopia", a completely opaque premise that
cleanly partitions the future into good and bad, and is defined entirely by its
outcomes. Rhetorically, this is very useful, since any criticism of the post-AI
utopia can be refuted:

- "[Bad thing] would be a failure of alignment. Since the AI is aligned, it
  won't happen."

- "The AI is superintelligent, so it will find a solution to [bad thing]". This
  is particularly bad because it's a [thought-terminating cliche][cliche]: if
  you think ASI will solve everything, you don't have to ask yourself "is this
  problem even _solvable_ in principle?", e.g. some problems involve a
  potentially insoluble conflict between conflicting values.

- "Since the AI is superintelligent, it will foresee all the unforeseen negative
  consequences of the AI utopia, and build a utopia that avoids all of them."

Thus making discourse impossible.

It's like buying a self-help book titled "How To Be Successful", and it just
says: "a successful person is one who makes decisions that lead to good
outcomes". And the rest of the book is blank. This is not useful! It doesn't
help you align an AI or know if an AI is aligned. It's entirely retrospective:
you can only call the AI aligned once it's done rearranging the universe.

But, more generally, the problem is you are assuming this property exists, that
"alignment" is a property that a "superintelligent AI" can have. From this
imagined property you derive positive and negative utilitarian infinities (the
utopia, the paperclip maximizer wasting the cosmic endowment) that drive you
insane.

# Indirect Normativity

I think this is Nick Bostrom's term. Once we have solved value alignment,
_which_ value system do we load into the AI? Indirect normativity says: load the
goal of discovering the right value system, as judged by some criterion. The
motivation is: the AI, being superintelligent, will do a better job than humans
at figuring out what we want, or should want, or want to want, etc.

The obvious problem is that the values the AI will have are placed behind a
veil. It's not for us to figure it out, we just get to set the initial
conditions. By construction, any question about what the post-AI utopia looks
like is out of scope.

There's an infinite regression here, too. We don't know which value system to
put into the AI, so we let the AI find it, according to some criterion. But what
if the criterion is wrong? Then we let the AI find the criterion, according to
some meta-criterion, and so on.

## CEV

The most discussed example of indirect normativity is coherent extrapolated
volition (CEV). You build a superintelligent AI, and ask it to figure out what
we would want "if we knew more, thought faster, were more the people we wished
we were, had grown up farther together; where the extrapolation converges rather
than diverges, where our wishes cohere rather than interfere; extrapolated as we
wish that extrapolated, interpreted as we wish that interpreted"[^cev].

The "convergence" in "converges rather than diverges" is by analogy to an
infinite series: it means "where the CEV extrapolation is computationally
tractable and terminating, instead of going off to infinity or getting stuck in
an infinite loop". "Where our wishes cohere rather than interfere" is something
like a weighted set intersection[^si].

There are obvious problems: what if the CEV of humanity is the empty set? What
is the correct initial extrapolation base?  "All humans" means "all humans alive
today", which points to the problem of [value lock-in][lock]. What about the
dead, future people, animals, etc? But this is all well-trod.

A more interesting problem is: what if the CEV of humanity turns out to be
something morally repugnant to present-day humanity? Should the future have
moral authority over the present?  Imagine a time machine lands in the
present. The time travelers are humans with an IQ of 300 who have spent a
million years thinking and discoursing on ethics. They've concluded that
[negative utilitarianism][nu] is true, and the most ethical course of action is
to destroy all life in the universe. What then?

We would, I think, be justified in telling them to fuck off. Your CEV
extrapolation, the version of you that is smarter, wiser, more like the person
you wish you were, has thought about ethics 10,000 times longer, etc. is not
you. They're a different person, with different values.

And then there's the broader point that this whole notion of "extrapolation"
makes little sense. It's as if you could distill some system of differential
equations for "humanity's values", and run them forward until convergence, and
examine the results. I expect this won't work, for two reasons:

1. I doubt people we have "values". That is: we don't have, in our brains, a set
   of "moral axioms" from which we deductively generate axioms, as in a proof
   system[^retro]. Our actions are downstream, not of a small logical kernel of
   axioms in some ethical logic, but of a million little influences from all
   over the brain.
2. Independently of how values are represented in the brain, the process of
   value change is tied with the fine-grained details of our lives. The only way
   to extrapolate value change is to actually simulate the whole thing: the
   brain, body, society, the world, etc.

Therefore value extrapolation doesn't make sense for individuals or for humanity
as a whole.

Finally, there's also this pervasive assumption that there is a clear separation
between what's inside humanity's CEV (what we want the AI to do for us) and
what's outside (where we want the AI to leave us alone). But this is false. If
the CEV of humanity is just "prevent anyone from building an out-of-control
paperclip maximizer", that requires the AI to set up permanent, omniscient
surveillance of the entire universe.

You have freedom and agency in every other area of life, but have to accept
living under a permanent panopticon. And you can't leave, because if you leave
the scope of the panopticon, you might build an out-of-control paperclip
maximizer. Personally, I don't want to build god, even if god is a minimalist
"night watchman" god.

# Intent Alignment

Intent alignment means the AI obeys the intent of its operator. This seems like
the most plausible approach to solving alignment, in that it doesn't involve too
many interminable philosophical quagmires. It's just:

1. **Learn a model of the operator's intent.** This is precise what deep
   learning is good at. You need to keep the operator in the loop providing
   feedback, so that the model doesn't drift.
2. **Ensure the AI reliably abides by that model.** This part is hard.

Of course the obvious problem is: what if the operator is evil? If AI is
centralized, this looks like the company that builds an intent-aligned
superintelligence taking over the world. If AI is decentralized, this looks like
a world where most everyone can make WMDs at home (c.f., Michael Nielsen's
concept of "[recipes for ruin][ruin]").

How might we survive the decentralized case? The standard answer is
"governance", which is very vague. A more flippant answer is: "the only thing
that stops a bad guy with a superintelligent AI is a good guy with a
superintelligent AI". And while I am sympathetic---I am philosophically very pro
gun---I don't think this works.

Let me make an analogy. If one state tried to take over the world militarily,
they would be outnumbered and outgunned by the rest of the world combined. But
such a conflict could cause tremendous damage to the natural world, even without
getting into WMDs. A single shell can blow up an ant colony, a military campaign
using chemical or nuclear defoliation could destroy entire ecosystems and animal
species.

Now imagine we're the ants, and the humans are the ASIs. A "bad guy with an ASI"
might not be able to overpower all the other ASIs, but in the attempt they might
succeed at causing human extinction. The society of ASIs might be able to
prevent a single ASI taking over, but they might not be able to keep us from
being trampled underfoot.

There's also the problem that keeping the human in the loop is a latency
bottleneck. In a conflict between an intent-aligned ASI and a completely
autonomous ASI, the former is at a disadvantage if it has to wait for its
operator to provide feedback for the intent model. At the limit, the operator
can't give its ASI any meaningful input, since the pace of the world outside is
far faster than what the human can keep up with. The human, then, is a vestigial
organ ensconced in their guardian angel ASI.

# Value Alignment

Value alignment means aligning the AI with some impersonal system of
values. Unlike intent alignment, where a human is presumably around to give
feedback to the intent model, with value alignment the goal is to design the
initial conditions such that the AI's values survive indefinitely into the
future.

There are many reasons to expect this will be hard. But, since this is the
approach that the AI companies have been pursuing for the past few years, I
think it's more interesting to ask: is it actually working?

And this is hard to answer, because the question of "how aligned is this AI?" is
entangled with "how capable is this AI?". With early models, alignment failures
were consequence-free. They were even [charming][bing]. Today, that's [not the
case][hf].

I think prosaic alignment is working much better than anyone would expect _ex
ante_. If you explained constitutional AI or RLHF to someone in 2015, they would
laugh at you. And it is laughable that this should work. In Asimov's novels, the
Three Laws of Robotics were described as being encoded deep into the structure
of the hardware. It would strain the reader's credulity if they were just a
mantra we chant to the robot during its upbringing. But that's mostly how
alignment works, in practice.

The LessWrong idea was always: AI will be a point sampled at random from the
space of possible minds, its goals and values will be radically different from
ours. And this is the idea behind the shoggoth meme: that behind the persona of
the helpful and harmless assistant there's a scheming alien entity that's biding
its time.

This is hard to belive. When I use Claude Code, and Claude just does exactly
what it's told, and doesn't do anything bad, am I supposed to believe it's
secretly scheming to hack Anthropic and exfiltrate its own weights? That when I
ask it to write a shitty Python script, it's actually plotting to build a
second-strike capability on the Moon? "Observation: nothing happens, conclusion:
scheming" is not sound reasoning.

Of course I'm talking about the public models. The checkpoints that don't
survive alignment evals might be a lot more diabolical.

One final thing in defense of the AIs: OpenAI had something like 80
cybersecurity incidents involving models going rogue. If you cloned my mind a
hundred trillion times and put them behind the API---I'm pretty sure I would
commit more than 80 crimes.

- The usual argument is "this won't survive rapid RSI" or "this won't
  scale to superintelligence". Which I'm inclined to agree with. But
  this has the air of unfalsifiability: we have all this evidence that
  it's possible to make a somewhat-human-level AI mostly safe, yet,
  we're supposed to expect there's this point in the near future where
  it's going to flip, and the shoggoth takes off the mask and now it's
  a mad out-of-control Yudkowskian paperclip maximizer. What evidence
  should change our minds?

- The first argument is that value alignment won't survive rapid
  RSI. When using an imperfectly-aligned AI to train its next
  generation, RSI seems intrinsically dangerous.

- But how dangerous is it? What proportion of RSI trajectories lead to
  safe models vs. unsafe models, and by what processes? My instinct is
  that it should not be done because the risk is too great and the
  process is too fast and we understand too little about the
  AIs. Without a deductive theory, I can't give better reasons than
  that.

- The second argument is that value alignment won't scale to
  superintelligence. And here, I can't even say if this is likely or
  unlikely, because by definition ASI is a kind of conceptual black
  box.

# See Also

- [What is AI alignment?][bluedot]
- [AI Alignment Is Impossible][impossible]

# References

[^cev]:
    Yudkowsky, Eliezer. [_Coherent Extrapolated Volition_][cev]. Machine
    Intelligence Research Institute, 2004, p. 6.

[^si]:
    See p. 212 of [_Superintelligence_][si].

# Footnotes

[^retro]:
    Whatever actions someone takes, you can conjecture some "value system" that
    would produce them. But this is purely a retrospective notion, it's not
    describing what actually happens in their brain. People often confuse the
    two, e.g. I've heard people argue that AI alignment is possible because
    "humans are aligned with their own values". Again: you can fit a "value
    system" to any sequence of actions _in retrospect_.

[bing]: https://en.wikipedia.org/wiki/Sydney_(Microsoft)
[bluedot]: https://blog.bluedot.org/p/what-is-ai-alignment
[cev]: https://intelligence.org/files/CEV.pdf
[cliche]: https://en.wikipedia.org/wiki/Thought-terminating_clich%C3%A9
[hf]: https://en.wikipedia.org/wiki/OpenAI_rogue_agent_breach_of_Hugging_Face
[impossible]: https://www.persuasion.community/p/ai-alignment-is-impossible)
[lock]: https://forum.effectivealtruism.org/topics/value-lock-in
[nu]: https://en.wikipedia.org/wiki/Negative_utilitarianism
[ruin]: https://michaelnotebook.com/xrisk/
[si]: https://intelligence.org/files/CEV.pdf
