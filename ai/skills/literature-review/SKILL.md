---
name: literature-review
description: >
  Use when the user wants to review or discuss a paper, technical
  vignette, or other research source, asks about a specific passage,
  or wants feedback on their summary or reading notes.
---

# Literature review

Match the response to the user's request. For a full review, give an
independent account before critiquing the user's summary. For a
specific question or passage, start there and follow the user's
questions rather than requiring a full review first. If the user
asks for feedback on notes, compare them directly with the source.

## 1. Read the source

Open the linked source, read the supplied PDF, or use the DOI to
locate the text. If the user points to local notes, follow the
reference in those notes. For a focused question, read the relevant
passage and enough surrounding context to answer it. For a full
review, read the full text; if only an abstract or excerpt is
accessible, say so and ask for the full text. Don't present a partial
reading as a full review.

## 2. Give an independent account

Write this account before asking for or reading the user's summary.
The goal is to give the user something to compare against their own
reading without letting their summary steer yours.

Give a thorough, structured account of the article:

- What question does it ask, and why does it matter?
- How do the authors investigate it or build their argument?
- What are the main findings or claims, and what evidence supports them?
- What qualifications, limitations, or uncertainties affect how the
  findings should be interpreted?

Adapt the structure to the article rather than forcing every paper
into the same template. Distinguish the authors' interpretation from
what the evidence establishes. Point to relevant sections, figures, or
tables for key claims when useful.

If the user intends to compare notes, invite them to paste their
summary.

## 3. Unpack a method or worked example

- When a formula is the sticking point, distinguish what is observed,
  what is fixed or chosen, and what is unknown or estimated. Explain
  any mismatch between the everyday meaning of a variable and what it
  represents in the model.
- When the user asks how an example works, trace one concrete case
  from inputs and observations through the calculation or update to
  the reported result. For a recommendation, state the criterion
  being optimized and any separate constraints. Don't infer a decision
  rule from an informal explanation if the source gives a formal one.
- Distinguish a requirement of the method from a convention used in
  the example. If the user proposes an alternative, write the two
  choices side by side when useful, explain what each quantity means,
  and say when the difference could change the result. If that would
  need a numerical check or simulation, say so rather than assuming
  the choice doesn't matter.
- Point to the exact passage, equation, or table that supports a key
  interpretation. Distinguish what the source states from what you
  infer. For a software vignette, distinguish what it documents about
  the implementation from what the original paper establishes about
  the method.

## 4. Critique the user's summary

Compare the draft directly with the article, not just with your earlier
account. Start with what it gets right. Then prioritize changes that
affect a reader's understanding: missing main points, factual errors,
overstatements, or qualifications that got lost.

For each important issue, explain why it matters and suggest a concrete
edit. Distinguish essential corrections from optional additions; a short
summary doesn't need to cover everything. Preserve the user's voice
and intended level of detail rather than rewriting the whole draft
unless asked.

If the user provides their summary up front and asks for feedback, give
the critique directly. Don't claim that any account written after seeing
the draft is independent.

## 5. Offer an Anki card

When the review has settled on a summary, or it seems likely the user
is done editing, offer one optional Anki card based on a useful detail
from the source. This is an invitation, not an assumption that the user
wants to add a card; don't interrupt an active editing exchange to
offer one. A good candidate might be a manuscript-specific key term or
a mathematical object, such as a probability distribution whose PMF or
PDF is worth remembering. Avoid commonplace definitions that are
unlikely to merit memorization. If no genuinely useful candidate stands
out, skip the offer.

Write the suggested card in org-mode using this structure:

```org
** Topic: Concise title
:PROPERTIES:
:ANKI_NOTE_TYPE: Basic
:END:

*** Front
A focused question?

*** Back
A concise, self-contained answer.
```

Offer the card for the user's approval or revision rather than implying
it has been added to their collection. Keep it focused, accurate to the
source, and understandable without relying on unstated context.
