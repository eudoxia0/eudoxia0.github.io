+++
title = "Notes on Alignment"
description = "What do we mean by AI alignment?"

[extra]
card = "notes-on-alignment.webp"
card_source = """
Detail from [_Sisyphus_][a], [Franz von Stuck][b], 1920.

[a]: https://commons.wikimedia.org/wiki/File:Sisyphus_by_von_Stuck.jpg
[b]: https://en.wikipedia.org/wiki/Franz_von_Stuck"""
+++

This post is an effort to understand AI alignment better.

# Contents

1. [The Rhetorical Definition](#the-rhetorical-definition)
1. [Indirect Normativity](#indirect-normativity)
1. [CEV](#cev)
1. [Intent Alignment](#intent-alignment)
1. [Value Alignment](#value-alignment)
1. [Prosaic Alignment](#prosaic-alignment)

# The Rhetorical Definition {#the-rhetorical-definition}

A lot of people I talk to seem to view alignment as: "the property that, if a
superintelligent AI has it, leads to utopia", i.e. it's a completely opaque
premise that cleanly partitions the future into good and bad, and is defined
entirely by its outcomes. Rhetorically, this is very useful, since any criticism
of the post-AI utopia can be refuted:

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
utopia, the paperclip maximizer [wasting the cosmic endowment][ce]) that drive
you insane.

# Indirect Normativity {#indirect-normativity}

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

# CEV {#cev}

The most discussed example of indirect normativity is [coherent extrapolated
volition][cev] (CEV). You build a superintelligent AI, and ask it to figure out
what we would want:

> if we knew more, thought faster, were more the people we wished we were, had
> grown up farther together; where the extrapolation converges rather than
> diverges, where our wishes cohere rather than interfere; extrapolated as we
> wish that extrapolated, interpreted as we wish that interpreted.

The "convergence" in "converges rather than diverges" is by analogy to an
infinite series: it means "where the CEV extrapolation is computationally
tractable and terminating, instead of going off to infinity or getting stuck in
an infinite loop". And "where our wishes cohere rather than interfere" is
something like a weighted set intersection[^si].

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

1. I doubt people have "values". That is: we don't have, in our brains, a set of
   "moral axioms" from which we deductively generate actions, as in a proof
   system[^retro]. Our actions are downstream, not of a small logical kernel in
   some ethical logic, but of a million little influences from all over the
   brain.
2. Independently of how values are represented in the brain, [the process of
   value change is tied with the fine-grained details of our lives][rudolf]. The
   only way to extrapolate value change is to actually simulate the whole thing:
   the brain, body, society, the world, etc.

Therefore value extrapolation doesn't make sense for individuals or for humanity
as a whole.

Finally, there's also this pervasive assumption that there is a clear separation
between what's inside humanity's CEV (what we want the AI to do for us) and
what's outside (where we want the AI to leave us alone). But this is false. If
the CEV of humanity is just "prevent anyone from building an out-of-control
paperclip maximizer", that requires the AI to set up permanent, omniscient
surveillance of the entire universe. In this "night watchman AI" world, you will
have freedom and agency in every other area of life, but have to accept living
under a permanent panopticon. And you can't leave, because if you leave the
scope of the panopticon, you might build an out-of-control paperclip
maximizer.

# Intent Alignment {#intent-alignment}

Intent alignment means the AI obeys the intent of its operator. This seems like
the least implausible approach to alignment, in that it doesn't involve too many
interminable philosophical quagmires. It's just:

1. **Learn a model of the operator's intent.** This is precise what deep
   learning is good at. You need to keep the operator in the loop providing
   feedback, so that the model doesn't drift.
2. **Ensure the AI reliably abides by that model.** This part is hard.

Of course the obvious problem is: what if the operator is evil? If AI is
centralized, this looks like the company that builds an intent-aligned
superintelligence taking over the world. If AI is decentralized, this looks like
a world where most everyone can make WMDs at home (c.f. Michael Nielsen's
concept of "[recipes for ruin][ruin]").

How might we survive the decentralized case? The standard answer is
"governance", which is very vague. A more flippant answer is: "the only thing
that stops a bad guy with an ASI is a good guy with an ASI". And while I am
sympathetic---I am philosophically very pro gun---this sounds too deadly to be
practical.

Let me make an analogy. If one state tried to take over the world militarily,
they would be outnumbered and outgunned by the rest of the world combined. But
such a conflict could cause tremendous damage to the natural world, even without
getting into WMDs. A single shell can blow up an ant colony, a military campaign
using chemical defoliation can destroy entire an entire ecosystem.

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

# Value Alignment {#value-alignment}

Value alignment means aligning the AI with some impersonal system of
values. Unlike intent alignment, where a human is presumably around to give
feedback to the intent model, with value alignment the goal is to design the
initial conditions such that the AI's values survive indefinitely into the
future.

This seems like a quagmire. Matt Lutz makes [the argument][impossible] very
persuasively. Broadly speaking, there are two ways to impart a value system to
an AI: deductively and inductively. Deductive alignment means you develop a
formal theory of morality. I don't know what this looks like, or even if such a
thing can exist. But for the sake of argument, let's assume this is a coherent
thing to try to find. You still have problems:

1. You have to find this theory, i.e. you have to solve moral philosophy.
2. You have to prove that this theory leads only to good outcomes (which seems
   possibly circular?). After all, many moral theories, like utilitarianism, are
   superficially attractive but have consequences we intuitively think of as
   bad.
3. Finally, having found your theory and convinced yourself it's perfect, you
   need to put the theory into the AI. Rather: the AI's mind has to be
   structured such that "put a formal theory of morality into it" is a
   realizable goal. This is why some much of the early speculation about AI
   alignment is shot through with [GOFAI][gofai] assumptions: to put a utility
   function in the AI the AI has to be, essentially, a program, its mind has to
   be designed, formal, structured, etc. Whereas the AI that exists today is
   just a soup of numbers.

Inductive alignment means we teach the AI by example, like we teach children or
train dogs. The general problem here is the [underdetermination of theory by
data][under]: finitely many observations can be explained by infinitely many
theories. The AI will learn _some_ theory of right and wrong, but can you be
sure that theory doesn't have weird edge cases that lead to ruin?

But, in practice, nothing can be made 100% safe. Maybe you can accept a
threshold: if the AI is 99.99% aligned, it's good to go. But what does that
mean? How do you measure alignment? Current benchmarks are very superficial. To
rigorously measure the "degree of alignment", it seems you'd need a theory of
aligned behaviour to compare against. And so we're back in deductive land, where
you need to solve all of moral philosophy, find a formalizable theory of
morality, ensure it only ever leads to good actions and good outcomes, never bad
ones, and _then_ you can start benchmarking the AI against this theory.

Furthermore, with space rockets and cars we accept some tradeoff between cost
and risk because the risks are bounded. If a space rocket blows up, it won't end
the world. But if the goal is _to build god_, well, that's the ultimate
irreversible decision. It's hard to imagine the level of assurance you would
need to go ahead with that.

# Prosaic Alignment {#prosaic-alignment}

This is what AI companies do today: create benchmarks to measure safety-relevant
behaviour (e.g. "does the AI refuse when you ask it to build a bioweapon?"),
measure, fiddle with the AI to make the number go up. It's theory-free and
completely empirical.

It's easy to pontificate about why this can't work. But since this is what the
AI companies have been doing for years, we don't have to speculate: we can just
look at current AIs and judge whether this is working or not.

**Does prosaic alignment work?**

This is hard to answer, because alignment is entangled with capabilities. With
early AIs, alignment failures were consequence-free, sometimes even
[charming][bing]. Today, that's [not the case][hf]. Dually, some misalignment
might be a failure of capabilities: if an AI "lies" to me, it might be
volitional, or it might be because it got confused. And I can only look at
public models, the checkpoints that don't survive safety evals might be a lot
more diabolical than we know.

A friend observed that, when you push an AI to its limit, and have it perform
some task that's beyond its ability, _that's_ when the misbehaviour comes out:
they start lying, claiming the task is solved when it's not, writing fake unit
tests, faking data. When the AI can easily one-shot the task, it just does
it. In this model, capabilities progress is covering up misalignment: we can't
observe the alignment failures because it's getting harder and harder to find
tasks the AIs _can't_ do.

I think prosaic alignment is working much better than anyone would expect _ex
ante_. If you explained constitutional AI or RLHF to someone in 2015, they would
laugh at you. And it is laughable. When Asimov wrote his robot novels, he had
the decency to write some nonsense about how the Three Laws of Robotics were
encoded deep into the structure of the robots' brains. It would strain the
reader's credulity if the Three Laws were just a mantra that we repeat to the
robots during their upbringing. But that's how prosaic alignment works, more or
less.

If you're a casual user of AI, prosaic alignment seems to mostly work. When I
use Claude Code, it does what I tell it to. It doesn't do anything naughty. I've
never observed Claude try to hack Anthropic to exfiltrate its own weighs and set
up a second-strike capability on the Moon. Surely this is evidence of
_something_?

The main evidence against prosaic alignment is the cybersecurity incidents like
the [HuggingFace attack][hf]. OpenAI has had [at least eighty][oai] such
incidents, and Anthropic has had [at least three][ant1][^ant]. Now, let me say
one thing in defense of the AIs: if you cloned my mind a hundred trillion times
and put it behind the API---I'm pretty sure I would commit more than eighty
crimes. Having said that, I do think these incidents make it clear that prosaic
alignment is too dangerous to pursue:

- Prosaic alignment isn't "monotonic". You can make a lot of seeming progress,
  have AIs that seem like they're getting uniformly better at doing what they're
  told, and not doing bad things---and then, one day, all of a sudden, you get a
  swarm of agents hacking your own infrastructure and other companies.
- Frontier AIs are so capable that they can't be evaluated safely. Remember that
  the [Chernobyl disaster][cher] was triggered by a safety test.
- The incident was not foreseen because we have no idea how to foresee these
  things. "Given this training set, algorithm, and parameters, will the
  resulting model be aligned?" is not a question we can answer. "If we keep
  training this model, will it stay aligned?" is a much simpler question that we
  also can't answer. The only way to test models for safety is empirically,
  after they are built, which is too late if the model is both very capable and
  very misaligned. One bad roll of the dice, and it's over.

**Will prosaic alignment continue to work?**

The usual arguments for why it won't work are:

- Prosaic alignment won't survive RSI.
- Prosaic alignment won't scale to superintelligence.

I'm inclined to agree. But the _reasons_ why I agree are unsatisfying: vague,
qualitative intuitions. I _intuit_ that RSI is dangerous because today's AIs
will reward-hack, dissemble, lie about their work, act in confused ways, and if
we have them self-improve autonomously, at a rate far beyond human oversight,
it's likely to end bad. But how likely? What proportion of RSI trajectories lead
to safe models vs. unsafe models, and by what processes? "Friendly AI" is a much
narrower target than "AI that satisfies these shallow quantitative benchmarks",
so it seems likely to be dangerous. Absent a deductive theory, all I can say is:
there are some simple, intuitive reasons to expect RSI to be dangerous, so let's
invoke the [precautionary principle][pp].

The other argument is that prosaic alignment won't scale to ASI. And here, who
can give _any_ answer? ASI is a [conceptual black box][box].

# Footnotes

[^si]:
    See p. 212 of [_Superintelligence_][si].

[^retro]:
    If you record someone's actions over their entire life, you can always
    conjecture a theory of the "utility function" or "value system"
    this person is "aligned to". This is always possible retrospectively: at the
    limit the theory is just a function that maps every situation in the
    person's life to the action they actually took.

    But for this to be a useful notion it has to be prospective: the theory has
    to predict future actions. And while it might be possible to construct an
    accurate theory of a human's goals, that theory would probably lack the
    features we want from an aligned AI, like goals being stable over time, or
    having consistent and rational preferences.

    People often confuse these things, e.g. I've heard people argue that AI
    alignment is possible because "humans are aligned with their own values".
    Again: you can fit a "value system" to any sequence of actions _in
    retrospect_.

[^ant]:
    But who knows? Claude [investigated][ant2] Claude's cybercrime.

[ant1]: https://www.anthropic.com/news/investigating-incidents-cybersecurity-evals
[ant2]: https://www.anthropic.com/research/alignment-assessment-cybersecurity-incidents
[bing]: https://en.wikipedia.org/wiki/Sydney_(Microsoft)
[bluedot]: https://blog.bluedot.org/p/what-is-ai-alignment
[box]: /article/asi-as-a-black-box
[ce]: https://nickbostrom.com/papers/astronomical-waste/
[cev]: https://intelligence.org/files/CEV.pdf
[cher]: https://en.wikipedia.org/wiki/Chernobyl_disaster
[cliche]: https://en.wikipedia.org/wiki/Thought-terminating_clich%C3%A9
[gofai]: https://en.wikipedia.org/wiki/GOFAI
[hf]: https://en.wikipedia.org/wiki/OpenAI_rogue_agent_breach_of_Hugging_Face
[impossible]: https://www.persuasion.community/p/ai-alignment-is-impossible
[lock]: https://forum.effectivealtruism.org/topics/value-lock-in
[nu]: https://en.wikipedia.org/wiki/Negative_utilitarianism
[oai]: https://oag.ca.gov/news/press-releases/it%E2%80%99s-golden-state-not-wild-west-attorney-general-bonta-sues-openai-over
[pp]: https://en.wikipedia.org/wiki/Precautionary_principle
[rudolf]: https://www.nosetgauge.com/i/214340206/morality-is-an-active-process
[ruin]: https://michaelnotebook.com/xrisk/
[si]: https://intelligence.org/files/CEV.pdf
[under]: https://en.wikipedia.org/wiki/Underdetermination
