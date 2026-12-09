<p align="center"><img src="docs/assets/kyyn-mark.svg" width="96" alt="Kyyn logo"></p>

# Kyyn

A toolbox for agents to build work that lasts.

Kyyn gives the agent you already use the tools to make its work repeatable,
checked and visible. What you work out together becomes a knowledge base in Git:
typed facts, the rules that check them, and the queries, flows and pages built
on them.

See [kyyn.io](https://kyyn.io) for what it does and what you can build with it.

## Install

Kyyn is designed to be installed by your agent. It can be as simple as asking:

```text
Install Kyyn from https://kyyn.io and use it for this work.
```

The site gives your agent the steps, including when to ask you first. To follow
them yourself, see [kyyn.io](https://kyyn.io/#install) or the
[guide](docs/guide.md#install), which also covers a first change and every
workflow.

## The right tools for the job, not the most general ones

For years the people who look after a domain - recruiters, finance teams, sales teams, legal teams, whoever - had their software written for them by generalist developers, using general-purpose tools (because that's what generalists reach for). Now those same people are working with agents directly, and I don't think we should just inherit the old pattern. If what comes out is another pile of general-purpose Python, Java or Rust, we've handed the agent the wrong tools. My view is that an agent working in a domain should be building domain-specific tools, and then composing those at a higher level to solve the actual problem.

This is where Haskell stands out. It has been my favourite language for a long time - not because it's easy or popular (it's neither), but because it allows you to go places most languages can't. Those places happen to be exactly what you want for domain-specific code: small precise types, rules the compiler checks, and little tools that snap together like lego bricks. Then there's the magical type system - it lets you express code as data, while describing in detail the constraints that code runs under (through effects).

So Kyyn is really an attempt to give agents what they need to build those domain-specific tools, through a collection of loosely coupled but strongly opinionated tools of its own. Kyyn is built for and generally assumes it will be driven by an agent, but it also gives that agent what it needs to build the interfaces the human at the end will want. Anything built using Kyyn is more likely to be built upon stronger engineering foundations than a scratch once-off Python script thrown into a folder.

## Status and feedback

Kyyn is in early development. If something breaks or is missing,
[open an Issue](https://github.com/drshade/kyyn-v2/issues/new/choose); the guide
says [what a useful report contains](docs/guide.md#report-a-bug-or-request-a-feature).

## Built with agents

Full disclosure - most of Kyyn was written by a team of agents, working under my architecture, technical decisions and review. I know that's a contentious thing to say. I also think it's too simplistic to call anything an AI wrote "vibe coded" or "slop" - there is a wide spectrum between fully hand-written and slop, and anyone doing this professionally for the last year has probably felt it.

Honestly, what Kyyn is reaching for was out of my reach before (time for sure, and probably raw brainpower too). It's only possible because I could point an enormous amount of code-writing power at a design I cared about.

If you want to see how that works in practice:

- [Project practices](docs/PROJECT-PRACTICES.md) - the rules of engagement
- [The SDLC](docs/SDLC.md) and [the team](docs/TEAM.md) - the development process, and the role each agent plays in it
- [Architectural principles](architecture/principles.md) - opinionated design rules
- [The ADRs](architecture/README.md) - significant design decisions down to the technical specification (they read more like a 'to be' spec than a decision log)
- [The development history](https://drshade.github.io/kyyn-v2/) - each decision against what has actually been built

## Licence

[Apache License 2.0](LICENSE). Kyyn-owned material copied from the KB template
or generated into your knowledge base need not keep Kyyn's licence text or
notice; see
[what a KB receives from Kyyn](architecture/adr/0022-open-source.md#what-a-kb-receives-from-kyyn).
