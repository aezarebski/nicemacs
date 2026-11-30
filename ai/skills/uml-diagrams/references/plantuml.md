# PlantUML references

## Language and libraries

- [Official language reference landing page](https://plantuml.com/guide).
- [English language reference PDF](https://pdf.plantuml.net/PlantUML_Language_Reference_Guide_en.pdf): consult the sections for the selected diagram type and required features. The edition inspected when creating this reference was 1.2025.0; check compatibility with the renderer in use.
- [Official standard library](https://github.com/plantuml/plantuml-stdlib): consult when reusable macros, symbols, or icons would help. Check the relevant library's documentation and availability in the installed release before using imports. Ordinary UML diagrams need not use a library.

## Preferred styling

Use the user's [PlantUML gallery](https://aezarebski.github.io/misc/plantuml/gallery.html) as a visual and source-code reference. Treat these as adaptable defaults, subordinate to task-specific requests:

- White backgrounds, dark text and lines (`#0b0c0c`), and minimal decoration.
- DejaVu Sans, typically 12–13 pt where explicitly styled.
- Restrained blue (`#1d70b8`) and green (`#0f7a52`) accents; yellow (`#ffdd00`) explanatory notes.
- Modestly rounded boxes and thin outlines in the architectural example.
- No shadows and orthogonal connectors in the class and entity examples; select direction for readability.
- Group related elements in frames and use consistent accents to connect overview elements with detailed views.
- Preserve semantic distinctions: the probabilistic example uses dashed outlines and grey observed nodes.

Inspect the closest relevant example when adapting syntax. Some declared palette colours are unused; declarations alone do not establish the rendered appearance. Avoid copying all styling into every diagram or treating non-UML examples as a request to change diagram type. Check that styling preserves UML relationship meanings and readable labels.
