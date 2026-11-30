---
name: plantuml-diagrams
description: Create UML diagrams and statistical model DAGs using PlantUML (PUML) by clarifying the visualisation goal, selecting a suitable diagram type, and eliciting the elements and their relationships before writing diagram source.
---

# PlantUML diagrams

Guide the user from an idea to a diagram that answers their intended
question. Treat PUML as PlantUML and deliver editable `.puml` source.

## Understand the visualisation

First infer what the user wants to communicate from their request and
any supplied material. Establish the subject, the question the diagram
should answer, and the relevant scope or level of detail. Ask focused
questions where these remain unclear; do not ask the user to repeat
information already provided.

Keep the conversation concise. Ask one or a few related questions at a
time, using domain language rather than requiring the user to know UML
terminology. Do not generate a speculative diagram before
understanding its purpose.

## Choose the diagram type

Next select a diagram type that fits the purpose, briefly explaining
the choice. Respect a user-specified type; explain any material
mismatch before proposing an alternative. Use these common options as
guidance:

| What the user wants to show                                   | Suitable diagram |
|---------------------------------------------------------------|------------------|
| Participants exchanging messages over time                    | Sequence         |
| A workflow with decisions, loops, or parallel activities      | Activity         |
| An entity's states and the events that change them            | State            |
| Classes, their structure, and relationships                   | Class            |
| Concrete instances and their links at a particular moment     | Object           |
| System responsibilities and interactions with external actors | Use case         |
| Software components, interfaces, and dependencies             | Component        |
| Runtime nodes and where software is deployed                  | Deployment       |
| Grouping and dependencies between packages                    | Package          |
| Generative dependencies in a statistical model                | Statistical DAG  |

If the choice depends on an unresolved distinction, ask a question
that resolves it. Prefer a single focused diagram; propose
complementary diagrams only when the user's goal needs distinct views.

## Elicit elements and interactions

Once the type is selected, identify the elements and relationships
already supported by the user's material. Elicit the missing details
that affect the diagram's meaning. Tailor questions to the type:

- Sequence: participants, initiating event, message direction and
  order, responses, and relevant alternative or repeated interactions.
- Activity: start and end points, activities, decision conditions, and
  any concurrency or responsibilities.
- State: states, initial and final conditions, transition events, and
  relevant guards or actions.
- Class or object: classes or instances, necessary attributes or
  operations, relationship meanings, direction, and relevant
  multiplicities. Do not infer inheritance or composition merely from
  a connection.
- Use case: actors, goals, system boundary, and any meaningful
  relationships between use cases.
- Component, deployment, or package: units and boundaries, interfaces
  or dependencies, connections, and relevant containment or hosting
  relationships.
- Statistical DAG: ask for model equations or code if needed. Identify
  observed data, unobserved random quantities (including parameters to
  infer), fixed inputs, and deterministic quantities. Draw arrows from
  each quantity to the nodes whose distributions or definitions depend
  on it. Clarify whether the user wants a generative or causal DAG when
  the distinction matters; don't infer causal claims from model equations
  alone.

Use the user's terminology consistently. Distinguish known facts from
suggestions and assumptions. Resolve unknowns that would change the
meaning; omit unnecessary detail rather than inventing it. If the user
requests a draft with incomplete information, make assumptions
explicit and proceed.

## Generate and refine

Read [references/plantuml.md](references/plantuml.md) for
documentation sources and the user's preferred styling before
generating a diagram. Consult only the relevant external documentation
when syntax or library details need checking.

When enough information is available, briefly state the intended
structure and produce PlantUML source enclosed by `@startuml` and
`@enduml`. Do not add a separate approval step unless there is a
substantive unresolved choice.

Use clear labels, consistent aliases where useful, and relationship
notation appropriate to the selected UML type. Prioritise readability
over decoration. Provide source inline for a small diagram or save a
`.puml` file when requested or useful.

If a local PlantUML renderer is available, render the source, correct
syntax errors, and inspect the output for legibility and agreement
with the elicited model. Include the rendered diagram when available.
If rendering is unavailable, deliver the source and clearly state that
it has not been rendered or syntax-validated. Do not send diagram
contents to an external rendering service without authorisation.

Invite focused corrections to the model or presentation, and preserve
established choices when revising it.

### Worked example: beta–binomial DAG

For `p ~ Beta(3, 3)`, fixed `N = 10`, and observed
`Y ~ Binomial(N, p)`, draw `p → Y ← N`. If the user says they want to
“observe `p`” but intends to learn it from `Y`, state that interpretation
and leave `p` unshaded. Use an ellipse for each random quantity, shade
the observed node, and use a rectangle for the fixed input.

Use `<latex>...</latex>` for mathematical labels when requested, and
`scale 2` to double the rendered size of the whole diagram. Preserve
the model and the observed-node shading when revising presentation.

```plantuml
@startuml
allowmixing
scale 2
skinparam shadowing false
skinparam backgroundColor white

usecase "<latex>p \sim \mathrm{Beta}(3, 3)</latex>" as p #White
rectangle "<latex>N = 10</latex>" as N #White
usecase "<latex>Y \mid p, N \sim \mathrm{Binomial}(N, p)</latex>" as Y #LightGray

p --> Y
N --> Y
@enduml
```
