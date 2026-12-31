# Principles for drawing diagrams

*Draft of 2026-12-25, for the maintainer to revise. Not yet used to decide anything.*

What makes a diagram good, as ggdiagram sees it. ggdiagram is meant to improve on standard practice, so these principles come from what a reader needs, not from how diagrams are usually drawn.

This file is about the diagrams. [`CONVENTIONS.md`](CONVENTIONS.md) is about the code, and [`ARCHITECTURE.md`](ARCHITECTURE.md) is about how it works.

## How to use them

- **Judging an idea** (`figure-ideas.md`, `priorities.md`): say which principle a new feature serves. That it is common in journals is not enough.
- **Choosing a default:** the default should follow the principles. A user can still ask for something else.
- **Adding a check:** a mistake that breaks a principle and can be measured belongs in `check_diagram()`.
- **Writing examples:** every published example should follow them, because people copy examples.

An ID stays with its principle, so that references to it hold. A new principle takes the next number and is listed beside those it is most like, so the IDs are not in order.

The principles are aims, not laws, and they can conflict. When they do, choose what lets the reader answer the figure's question sooner and with fewer errors.

### When to depart from a convention

A familiar convention saves the reader work, so changing one has a cost.

- **Keep it** if it is only a symbol that readers know (circles for latent variables).
- **Depart from it** if it hides something the reader needs, or suggests something false (dashes that sort paths at .05).
- **Offer both** if a standard requires it (the PRISMA boxes).
- When a drawing is new to readers, show how to read it in the figure or its note.

## All diagrams

### Meaning

| ID | Principle | In practice |
|---|---|---|
| **DRAW-1** | **Start from a question.** | Say in one sentence what the reader should learn. If a table, a plot, or a sentence answers it better, use that. |
| **DRAW-2** | **Every visual difference means something.** | Color, line type, shape, size, and position differ only for a reason that the reader can find. Things of the same kind look the same. |
| **DRAW-4** | **Quantities are drawn to scale, or not drawn as quantities.** | If size suggests an amount, it is proportional to it. No three-dimensional effects. |
| **DRAW-5** | **Uncertainty is shown, not a verdict.** | Show a range where there is one. Do not sort results into two kinds at a cutoff. |
| **DRAW-8** | **What matters most is seen first.** | Emphasize one thing. Quiet the rest without making it hard to read. |
| **DRAW-7** | **What does not help is left out.** | Cut nodes, arrows, and words that do not serve the question, and say what was cut. Split a crowded figure before shrinking its text. |
| **DRAW-22** | **The figure says what its numbers are.** | Say in the note whether estimates are standardized, and what brackets, stars, and widths mean. `.42` alone could be several things. |
| **DRAW-10** | **Everyone can read it, at the size it will be printed.** | Text is large enough and has enough contrast. Color is never the only sign of a difference. There is alt text. |

### Arrangement

| ID | Principle | In practice |
|---|---|---|
| **DRAW-3** | **Position means something first.** | It is the most accurate way to show an amount (Cleveland & McGill, 1984) and the first thing seen. Use it for time, order, level, or group before using color. |
| **DRAW-11** | **Things of the same kind are aligned and evenly spaced.** | Steps, waves, groups, and indicators each form a straight row or column. A gap or a step out of line means something (DRAW-2). |
| **DRAW-24** | **Space shows what belongs together.** Gaps within a set are smaller than gaps between sets. | Nearness is seen before lines or boxes are. Leave more room between the indicators of two latent variables, or between two stages, than within each. Within a set, spacing stays even (DRAW-11). |
| **DRAW-20** | **Figures meant to be compared share one layout.** The same variable is in the same place in every group, wave, or model. | The reader can then see what changed, not search for it. Leave an empty place, or a faded node, for what one of them lacks. Use the same size, scale, and limits in each. |
| **DRAW-12** | **Nodes are arranged so that as few arrows cross as possible.** Order that carries meaning, such as time, level, or causal direction, comes first. | Many crossings hurt understanding more than bends or a lack of symmetry do (Purchase, 1997), and the crossings that slow a reader are those on the path being traced (Ware et al., 2002). So clear the paths that matter most first. Where crossings cannot be avoided, as in a cross-lagged model, arrows cross at wide angles where they can (Huang, 2008; Huang et al., 2008; but Ware et al. found no reliable effect of the angle), and labels stay clear of the crossings. If many remain, show less (DRAW-7). Do not trade a crossing for a long detour, a zigzag, or an arrow through a node: a chain of arrows is easier to follow when it runs nearly straight, and one crossing cost about as much time as 38° of bending (Ware et al., 2002). These studies used abstract networks, most of them larger than a path diagram, so expect smaller effects in small diagrams. |

### Arrows

| ID | Principle | In practice |
|---|---|---|
| **DRAW-9** | **Arrows can be followed.** | Each has a clear start and end. Few bend, and none passes through a node. Shared trunks only from one source or to one target. |
| **DRAW-13** | **Arrows stop the same short distance from the nodes they join.** The gap is the same at both ends and for every kind of arrow. | Set it in printed units (e.g., `resect = 2`, for 2 mm), so that it stays the same when the figure is resized. No gap at all is also consistent, but a small one keeps arrowheads from blending into borders. An arrow that ends on another arrow, as in moderation, touches it or nearly so, because nothing else marks where it points. A very short arrow can have a smaller gap, if too little of it would be left to see. |
| **DRAW-14** | **Arrowheads never touch each other.** Arrows that end at the same node are spread along its edge. The ends of lines that have no head can share a point. | Arrows arrive in the same order as the nodes they come from, so that they do not cross just before they land (DRAW-12). If there is no room, make the node larger, then the heads smaller. Failing that, let the lines join and end in one shared head, if they need not be told apart. Arrows that point at the same spot on another arrow, as with two moderators of one path, are set slightly apart along it. |
| **DRAW-15** | **Arrows point at the center of a node.** If they can't, they point at the middle of the nearest side. If several would collide there, they are spaced evenly around that middle. | Space them by angle on circles and ellipses (e.g., at 85, 90, and 95 degrees), and by distance along the side on rectangles, where equal angles spread out toward the corners. Keep them just far enough apart that their heads do not touch (DRAW-14), so that they still seem to point at the middle. For loadings, the middle of the side comes first (PATH-11). |
| **DRAW-25** | **An arrow has the colors of what it joins.** If both ends have the same color, so does the arrow. If they differ, it runs as a gradient from the first to the second. | *Whether:* only if the user gives no `color` or `gradient`, directly or in a style, which always win. A gradient shows a link between two sets (PATH-16); if the colors mean nothing here, make the arrow one neutral color (DRAW-2). *Which colors:* each end gives the color of its outline as drawn, or its fill if it has no outline, or black if it has neither (PATH-17). A fill too pale for a line is made darker until its contrast with the page is 4.5 to 1, as for labels (DRAW-18), so that an arrow and its label match. A label gives the line around its box, or black, not the color of its text. A group gives the color of its frame, or black. *How:* the gradient runs from the start of the arrow to its head. Arrowheads and fins stay solid, in the color of their own end. Colors are blended in a perceptual space (OKLab), so that the middle is not dull. A label on the arrow has the color at its place (DRAW-18). Covariances follow the same rules. A variance joins a node to itself, so it has one color. |

### Labels

| ID | Principle | In practice |
|---|---|---|
| **DRAW-6** | **Things are labeled where they are.** | An arrow's label sits on the arrow, clear of other arrows. A key only when a label would have to be repeated many times. |
| **DRAW-21** | **Nodes have names a reader knows.** | "Visual perception," not `VISPERC1`. Codes send the reader to the text or a key (DRAW-6). Wrap a long name before abbreviating it, and define any abbreviation in the note. |
| **DRAW-23** | **Text is upright.** | Tilted text is slower to read. If a label does not fit upright, make more room or shorten it before turning it. |
| **DRAW-16** | **An arrow's label looks centered on its arrow.** It sits at the middle of the line that can be seen, not counting the arrowhead. | Move the label toward the start by half the length of the arrowhead: a position of about .475 on a long arrow (86 mm, with a head of 4 mm), and about .42 on a short one (25 mm). With heads at both ends, it stays at the exact middle. Labels of loadings follow their shared line instead (PATH-10), and any label moves to avoid covering something (DRAW-6). |
| **DRAW-17** | **Labels keep away from crossings.** The label of a crossed path sits at the middle of its longest uncrossed section. | A path crossed once, at its middle, has its label about .25 or .75 of the way along. Do not count the arrowhead (DRAW-16): the section at the start is then slightly longer, so the labels of two paths that cross at their middles both sit near .25 and line up. If sections still tie, choose the one that keeps the label farther from other labels. If the longest section is too short for the label, make more room between the layers or shorten the label. Labels of loadings keep their shared line where they can (PATH-10). First see whether another arrangement removes the crossing (DRAW-12). |
| **DRAW-19** | **A label on a path interrupts it cleanly.** Its fill matches what is behind it, and its edge cuts the path at a right angle. | The fill looks like a gap, never like a patch. What is behind the label may be a filled box, not the page (DRAW-18). The fill is a rectangle turned to the angle of the path, even when the text is upright. Make it only as large as needed for the path to clear the text. |
| **DRAW-18** | **A label takes the color of its line, made darker or lighter if it is hard to read.** It keeps the same hue, so it still clearly belongs to that line. | If the line has a gradient, the label takes the color at the place where it sits, after any move to center it (DRAW-16) or to avoid a crossing (DRAW-17). On a light background, darken it; on a dark one, lighten it. In between, choose whichever needs the smaller change. Go only until its contrast with what is behind it (e.g., a filled box, not always the page) is 4.5 to 1, so that the label of a faded path still looks faded (DRAW-8). On a gradient, check the contrast at the label's place, because one part can be too light when the rest is not. A color chosen for the label itself stays. Adjusted colors can look alike (e.g., gold and orange), so color cannot be the only thing that tells them apart (DRAW-10). |

## Path diagrams, in addition

A path diagram is both a statement of a model and a display of its results. The two have different questions (DRAW-1), and may need different figures.

| ID | Principle | In practice |
|---|---|---|
| **PATH-1** | **Known symbols keep their meaning.** | Circles or ellipses for latent variables, boxes for observed ones, hexagons for composites (which their indicators make, so the arrows run toward them, and whose indicators' variances and covariances are left out, as the model does not estimate them), triangles for constants, one arrowhead for a direct effect, and two for a covariance. |
| **PATH-2** | **Layout follows the model.** | Causes come before effects in one direction. Waves are columns, each variable keeps its row, and levels are bands. |
| **PATH-9** | **Indicators of the same latent variable form one straight row or column.** | They are evenly spaced, on one side of their latent variable, and centered on it, so that they are seen as a set and their loadings are easy to compare. An indicator of two latent variables stays in the row, between their other indicators. If a row is too wide, turn the diagram so that it is a column, rather than wrap it. |
| **PATH-16** | **Indicators have the fill and line color of their latent variable.** So do the loadings between them, so that each set reads as one. | Only if there is more than one latent variable; with one, the color shows nothing new (DRAW-2). An indicator of two latent variables stays neutral, and each of its loadings has the color of its own latent variable. Paths and covariances between latent variables are neutral, or run as a gradient from one color to the other. Light fills with darker lines keep names readable. Color is not the only sign: shape shows what is latent (PATH-1), and position shows the sets (PATH-9). With many latent variables, colors are hard to tell apart, so emphasize the one or two that matter (DRAW-8). A color theme does this by default (`color_by = "construct"`, up to six). In a path analysis, a color for each variable shows no sets, so the default colors show roles instead (decided 2026-12-30). |
| **PATH-10** | **Loadings sit on their paths, in a line parallel to their indicators.** Each label interrupts its own path, so there is no doubt which path it belongs to. | Labels are upright, with the same number of decimals. Where space is tight, the line is closer to the indicators than to the latent variable, because the paths are farther apart there. If labels still crowd, make more room between the layers or shorten the labels before staggering them. The label of a cross-loading can leave the line to stay clear of a crossing (DRAW-12). |
| **PATH-11** | **Loadings meet their indicators on the same side, at its middle.** Arrows from above all land on the top; arrows from the left all land on the left side. | Arrows aimed at the centers of a wide row land in a different place on each indicator, and the outer ones reach a corner or the wrong side. Arrows of cross-loadings share the indicator's side, evenly spaced around its middle, in the same order as their latent variables. |
| **PATH-19** | **Growth factors stand in order of time's power, centered above the waves:** intercept, slope, acceleration, from left to right. They are as far apart as the waves are, and have about the same area as the indicators. | With that spacing, all the loadings fit in one evenly spaced line (PATH-10), a third of the way up with two factors and a quarter with three. Each wave then has its loadings above it in the same order as the factors, below every crossing (DRAW-17). Leaving out the loadings of 0 shows which wave is time zero; if so, say it in the note (PATH-7). |
| **PATH-12** | **Covariances are shallow curves.** A covariance never rises farther from its variables than the distance between its ends. | The limit is a maximum, not a target: a half circle rises half the distance between its ends, and flatter is usually better. A tall, narrow curve looks like a variance. If a curve is too tall, flatten it if it still clears what is between its ends; otherwise, move its ends farther apart. Long covariances can rise more to clear the variables between them. Put variables that covary next to each other where the model allows it (DRAW-12). |
| **PATH-13** | **Variances are round, and all the same size and shape.** A variance is no taller than it is wide, and its arrowheads point inward, toward the middle of its node. If variances can't be the same size, they keep the same shape. | Round means like the top of a circle: wider in the middle than at the ends, which turns the heads in. Heads that point outward look like two arrows that leave in different directions. If a variance must be smaller to fit, flatten it before narrowing it. A user can still set another shape. A larger curve can seem to mean a larger variance (DRAW-2). Choose a size that suits the smallest node, and use it for all of them, residual variances included. If sizes must differ, let them differ by kind of variable (latent or observed), so that the difference does not look like a result. The same shape means the same height for its width, with ends that meet the node in a similar way. Size can vary if it shows the variance itself, to scale, and the figure says so (DRAW-4). |
| **PATH-17** | **Variances and their labels have the color of their node.** They take its line color, or its fill if it has no outline. | The color shows whose variance it is, which helps most in a crowded row. If it is hard to read, adjust the line and the label alike, so that they still match (DRAW-18). Residual variances follow the indicator, not the latent variable. If color shows the sets (PATH-16), color the outlines too, because a variance matches a black outline, not the fill inside it. Error nodes drawn in place of variances follow the same rule. |
| **PATH-14** | **Effects are straight, and covariances are curved.** | The shape tells the two apart before the arrowheads do. An effect can bend gently if a straight one would pass through a node (DRAW-9), or if its head would touch another (DRAW-14). |
| **PATH-15** | **Variances and residual covariances go on the outside,** away from the paths between variables. | The middle stays clear for the effects. In a middle layer, where no side is outside, put them on the side with the fewest paths. |
| **PATH-3** | **Size and precision come before significance.** | Show the estimate and its interval, as numbers, as width, or both. Two paths on different sides of .05 may not differ from each other (Gelman & Stern, 2006). |
| **PATH-4** | **Widths are compared only on a common scale.** | Standardized estimates, or predictors in the same units. Show sign in a way other than width. |
| **PATH-5** | **Moderation shows what changes.** | To state a model, an arrow that points at an arrow is enough. To show results, draw or state the effect at chosen values of the moderator, because the arrow says only that something changes. |
| **PATH-6** | **What is fixed, estimated, or equal can be told apart.** | A loading set to 1 should not look like a finding. |
| **PATH-18** | **Standardized estimates omit the leading zero, and exact values are written 0 and 1.** An estimate that only rounds to 0 or 1 keeps its decimals: `.00` or `1.00`. | Short labels crowd less, and a value that was set does not look like an estimate (PATH-6). All estimates have the same number of decimals (PATH-10); exact values are the exception. Unstandardized estimates keep the leading zero (`0.42`), and the note still says which kind they are (DRAW-22). A standardized value above 1 is written in full (`1.01`), because it can be a sign of a problem. This departs from a strict reading of APA style, which omits the zero only for statistics that cannot exceed 1, such as correlations. Standardized coefficients can, but rarely do, and shorter labels are worth more here (decided 2026-12-25). |
| **PATH-7** | **The figure says what it leaves out.** | Omitted covariates, covariances, residuals, and intercepts are named in the note. |
| **PATH-8** | **A model is not shown as proof.** | Arrows are assumptions of the model. Captions say "model" and not "effect of" unless the design supports it. |

## Where ggdiagram stands

**Follows them now**

- `ob_path_diagram()` puts the indicators of a latent variable in a row or a column (PATH-9), and lines up the labels of their loadings, closer to the indicators when they would crowd (PATH-10).
- `ob_path_diagram()` puts growth factors in order, as far apart as the waves (up to six), with their loadings on one line (PATH-19).
- `ob_path_diagram()` shows standardized estimates, and has no significance stars unless they are asked for with `signif = TRUE` (PATH-3, PATH-4).
- Fixed unstandardized values are written as they were set (`1`, not `1.00`) (PATH-6).
- `ob_graph()` puts nodes in an order in which few arrows cross (DRAW-12).
- `ob_path_diagram()`, `ob_graph()`, `ob_variance()`, and `ob_covariance()` leave the same gap of 2 mm (DRAW-13).
- `ob_path_diagram()` and `ob_graph()` keep the heads of paths to one node apart, by curving the outer arrows where needed. In a figure of 5 by 5 inches, none touched with nine predictors in a path diagram, or with six in a graph (DRAW-14). The ends of covariances are spread between the variance and the corner; with three on one side, at 6 by 4 inches, their heads were close but separate. Heads at neighboring nodes can still touch (see the table below).
- `ob_path_diagram()` puts small structural models in two columns, causes and
  what they affect, with straight effects and covariances that curve on the
  other side (PATH-2, PATH-14, DRAW-2).
- `ob_path_diagram(waves = TRUE)` makes waves columns and keeps each variable in its row, with one or two variables in each wave (PATH-2).
- `ob_path_diagram()` puts the general factor of a bifactor model across from the group factors, so that their loadings do not cross (DRAW-12).
- `ob_path_diagram()` keeps its labels upright (DRAW-23).
- `ob_path_diagram()` wraps names that are too wide for their nodes (DRAW-21).
- In three models with the same latent variables and indicators but different regressions, `ob_path_diagram()` put every variable in the same place (DRAW-20). Models with different variables were not tested.
- `ob_path_diagram()` put variances and residual covariances on the outside in the diagrams drawn while writing this file (PATH-15).
- The label of a line with a gradient has the gradient's color at the place where it sits (DRAW-18).
- Diagrams have no colors unless they are asked for, and `restyle()` and `restyle_each()`, with selectors such as `indicators_of()` and `loadings_of()`, color each latent variable with its indicators and loadings (PATH-16).
- `ob_variance()`, `ob_covariance()`, `connect()`, and their labels take the color of a shape's outline as it is drawn, or its fill if it has no outline (PATH-17).
- `ob_path_diagram()` writes standardized estimates without the leading zero, and exact values as `0` and `1` (PATH-18).
- `connect()` and `ob_covariance()` choose solid colors and gradients by the rules in DRAW-25. `ob_path_diagram()` keeps its arrows black unless they are restyled.
- `check_diagram()` reports arrows through shapes, overlaps, text that does not fit, and text that is hard to read on what is behind it, with a contrast under 3 to 1 (DRAW-9, DRAW-10, DRAW-18).

**Does not yet**

| Gap | Principle | Possible work |
|---|---|---|
| Paths do not show their intervals unless `show_intervals()` is used | DRAW-5, PATH-3 | A separate step (idea 17 in `figure-ideas.md`): the bands need more room, and a note that says what they mean |
| There is no diagram of a model at chosen values of a moderator | PATH-5 | Idea 16, on the roadmap as an alternative. The arrow to an arrow stays the default (decided 2026-12-25) |
| `ob_path_diagram()` leaves out some variances and covariances (e.g., of moderators) without a message | PATH-7 | A function that writes a sentence for the figure's note |
| `ob_path_diagram(waves = TRUE)` leaves out variances and covariances fixed at 0 without a message, though its help page says so | PATH-7 | Part of the same function |
| With `waves = TRUE`, a covariance within a wave is a straight arrow with two heads, because a curve would run into the crossed paths beside it | PATH-14 | None planned: the two heads tell it apart, and only covariances are vertical |
| `restyle()` and `omit()` can choose paths by significance (`"nonsignificant"`) | DRAW-5, PATH-3 | A convenience, off unless asked for, and its help page says why. `show_intervals()` shows size and precision instead |
| `check_diagram()` does not warn about text that is too small, or color as the only difference | DRAW-7, DRAW-10 | New checks. Small text is the easier to measure |
| `check_diagram()` does not count the arrows that cross | DRAW-12 | Report the number as information, not as a problem, because some models cannot avoid crossings |
| `connect()` leaves no gap by default, so a diagram made by hand with `connect()` and `ob_covariance()` has two different gaps | DRAW-13 | Set `resect` in the examples that combine them, or change the default, which would alter existing plots |
| `check_diagram()` does not report arrowheads that touch, which can happen in diagrams made by hand | DRAW-14 | A new check |
| `ob_path_diagram()` aims loadings at the centers of indicators, unless several latent variables share them. A wide row is further from its latent variable, so that the arrows clear the corners up to about nine indicators at 6 by 4 inches. With more, the distance stops at 10 units, and the outer heads are close to the neighboring indicators | PATH-11, DRAW-14 | A larger figure, smaller text, or two rows. Aiming at the middle of the side did not help |
| `ob_path_diagram()` slides the label of a regression off a crossing, but only to the nearest place that covers the least, which can be close to the crossing | DRAW-17 | Try the middle of the longest uncrossed section first (on the roadmap) |
| The fill of labels is white by default, so it shows as a patch on a colored background or in a filled box | DRAW-19 | Match what is behind the label (on the roadmap). For now, set `fill` by hand |
| `ob_path_diagram()` puts upright labels in rectangles, which cut slanted paths at a slant | DRAW-19 | Turn the rectangle, but not the text, to the angle of the path (on the roadmap) |
| `ob_path_diagram()` spaces all indicators in a row evenly, with no extra room between those of different latent variables | DRAW-24 | A wider gap between sets |
| Nodes are labeled with the names of variables in the model, which are often codes | DRAW-21 | Give readable names in every example |
| Nothing in a diagram says that its estimates are standardized | DRAW-22 | Part of the function that writes sentences for the figure's note (PATH-7) |
| Labels in `connect()` turn with the line | DRAW-23 | For the maintainer to decide |
| `ob_path_diagram()` keeps variances and their labels black when nodes have colors | PATH-17 | Pass the color of the node (on the roadmap). For now, `restyle()` with `variances_of()` |
| A variance made with `ob_variance()` on a flat side (e.g., of an observed variable) is as tall as it is wide (0.99), and its heads seem to point slightly outward. On a circle, it is 0.82 as tall as wide, and they point inward. (Those of `ob_path_diagram()` are all alike since 2026-12-25.) | PATH-13 | Give `ob_variance()` a `width`, which has the round shape on every object |
| No bands for levels, stages, or waves | DRAW-3, PATH-2 | Idea 18, on the roadmap |
| With three or more latent variables that affect others, or that others affect, `ob_path_diagram()` puts them in one row, so one effect can be a long arc and another a straight arrow | PATH-2, PATH-14, DRAW-2 | `columns = TRUE`, in a tall figure. By default, the text would be too small at ordinary widths |

## For the maintainer to decide

1. Should `signif = TRUE` stay as it is, or should its help page point to intervals first?
2. Is PATH-8 the business of a drawing package, or only of its examples?
3. Should `connect()` leave a gap of 2 mm by default (DRAW-13)?
4. Should labels in `connect()` be upright by default (DRAW-23)?
5. Which principles should be public, as an article for users?

## References

These support the principles that cite them. The other principles are judgments, some of them common advice, and are open to evidence.

- Cleveland, W. S., & McGill, R. (1984). Graphical perception: Theory, experimentation, and application to the development of graphical methods. *Journal of the American Statistical Association, 79*(387), 531–554. <https://doi.org/10.1080/01621459.1984.10478080>
- Gelman, A., & Stern, H. (2006). The difference between "significant" and "not significant" is not itself statistically significant. *The American Statistician, 60*(4), 328–331. <https://doi.org/10.1198/000313006X152649>
- Huang, W. (2008). *An eye tracking study into the effects of graph layout*. arXiv. <https://doi.org/10.48550/arXiv.0810.4431>
- Huang, W., Hong, S.-H., & Eades, P. (2008). Effects of crossing angles. In *2008 IEEE Pacific Visualization Symposium* (pp. 41–46). IEEE. <https://doi.org/10.1109/PACIFICVIS.2008.4475457>
- Purchase, H. (1997). Which aesthetic has the greatest effect on human understanding? In G. Di Battista (Ed.), *Graph drawing* (pp. 248–261). Springer. <https://doi.org/10.1007/3-540-63938-1_67>
- Ware, C., Purchase, H., Colpoys, L., & McGill, M. (2002). Cognitive measurements of graph aesthetics. *Information Visualization, 1*(2), 103–110. <https://doi.org/10.1057/palgrave.ivs.9500013>

---

Drafted with AI assistance (Claude Opus 5.6, Anthropic). Reviewed and edited by [name and title, after review], CEHD, Temple University.
