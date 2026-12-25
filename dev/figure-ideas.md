# Figure ideas from APA journals

Log of diagrams in published articles that could improve ggdiagram. Figures are described and linked, not copied, because most are copyrighted. An idea moves to `dev/priorities.md` when it recurs across articles and the maintainer agrees with it.

**Published figures show what authors need to say, not how to draw it.** Many are weaker than they could be, and ggdiagram is meant to improve on standard practice. So a count of articles is evidence that a purpose is common, never that its usual drawing is good. For each figure, ask what it has to show, where the usual drawing falls short, and whether something else would do the job better. Rounds 1 to 3 were written before this rule was set (2026-12-25). Their ideas are judged by it in the next section.

## Earlier ideas, judged by purpose (2026-12-25, draft)

These are judgments, not findings. Ideas that are not listed (7, 8, 9, 11, 12) seem sound as they are.

| Idea | What it is for | Weakness of the usual drawing | What to do instead |
|---|---|---|---|
| **2. Paths styled by significance** (on the roadmap) | Which effects matter, and how sure we are | Splits paths in two at .05. It hides size and precision, and two paths styled differently may not differ from each other | Show size and uncertainty first (round 4). Keep the keywords, if at all, as a convenience, not as a recommended style |
| **3. Labels where many paths cross** (on the roadmap) | Reading each estimate | The labels are a symptom. Too many paths are drawn at once | Still worth fixing, but first make it easy to show fewer paths, or one outcome per panel |
| **1. Panel models by wave** (on the roadmap) | Change over time | None in the layout itself: time runs in one direction, and each variable keeps its row | Keep. When the lagged paths are held equal, one typical interval says as much as all the waves |
| **4. Square-cornered arrows around nodes** | A path that skips over others | Long detours with corners are hard to follow | Try another order of nodes or a curve first. Keep for flowcharts |
| **5. A shared trunk** | One cause with many effects | With several sources, it is unclear which node leads to which | Only for one source or one target |
| **6. A key** | What a style means | Readers go back and forth | Label the thing itself. A key only when a label would have to be repeated |
| **10. Trial sequences as a cascade** (on the roadmap) | What participants saw, and for how long | The overlap hides part of each screen, and a screen of 500 ms looks as long as one of 3 s | In the example, also show a strip without overlap, with a time axis to scale |
| **13. Study selection charts** (on the roadmap) | Where records were lost, and why | Every box is about the same size, so 7,000 records look like 60 | Keep the boxes that PRISMA asks for, and offer a version drawn to scale (round 4) |
| **14. Lists in boxes** (on the roadmap) | Several items in one node | Long lists make a figure into a page of text | Lists should still draw correctly. Examples should keep them short |
| **15. Part of a model emphasized** | What to look at first | None, if the rest stays legible | Keep. This serves the reader better than most of the others |

## Trial: *Journal of Personality and Social Psychology* and *Developmental Psychology* (2026-12-25, draft)

### Sample and its limits

18 diagrams from 16 articles (7 *JPSP*, 9 *Developmental Psychology*) published from January 2023 to November 2026.

- **Chosen for variety, not at random.** The numbers of articles below show that an idea recurs, not how common it is.
- **Only articles with full text in PubMed Central.** For this period, Europe PMC has full text for 31 of 460 *JPSP* articles and 230 of 798 *Developmental Psychology* articles. Most are author manuscripts, which favors funded, longitudinal research, and so panel and growth models. The published figure can differ from the manuscript's.
- **The search misses diagrams.** Three of the seven *JPSP* articles (Ma, Yoneda, Dugan) have diagrams whose captions have none of the terms searched for.
- Diagrams were viewed at the size of the web page. Only part of Hill's figure was seen, and one corner of Price's was covered by an icon.
- "Tried" means built with invented variables and values in the development version (commits 7d55ae0 to a728953). The rest is from the help pages.

### Ideas, by how often they appeared

| Idea | Articles | ggdiagram now | Suggestion |
|---|---|---|---|
| **1. Panel models laid out by wave** (waves in columns, variables in rows) | 5: Bracegirdle, Hill, Price (random intercepts), Wang, Park | Tried: without latent variables, `ob_path_diagram()` lays the waves out well. With random intercepts and within-person factors, it puts all the latent variables in one row, with the random intercepts among them and the lagged paths as crossing arcs (syntax below). Building it by hand took about 15 lines and looked right | A layout for these models: waves in columns, each within-person factor beside its indicator, and the random intercepts outside |
| **2. Paths styled by significance** (faded or dashed when not significant, or left out; the path of interest thick) | 3: Davies, Price, Park | Tried: works, but the ids have to be put together from `pvalue` in `@data` | Keywords for `restyle()` and `omit()`, such as `"nonsignificant"`, beside `"free"` and `"equal"` |
| **3. Labels that stay readable where many paths cross** | 3: Davies, Price, Park | Tried: in a model of three variables at three waves, `check_diagram()` found 13 labels on other labels at the defaults, and 3 with `layer_sep = 5` and `position = .2` for the regression labels | Slide the labels of regressions apart, as `ob_graph()` does with `graph_label_positions()` |
| **4. An arrow over the top of other nodes, with square corners** | 2: Leer, Davies | Tried: `connect(a@north, c@north, route = "vhv")` is a flat line when the two are at the same height, so it runs along or through the nodes between, and so does `restyle()` with that route. `ob_path()` works by hand, but takes no `vertex_radius` | A route that leaves and enters by the same side, at a distance that can be set, with rounded corners |
| **5. One trunk that branches to many nodes** | 2: Bracegirdle, Warfel | Tried: works by hand, from a line, a stem, and an arrow for each node | An option of `connect()` that makes connectors share a trunk |
| **6. A key** for the meaning of colors, line types, or shapes | 2: Rodriguez, Ringwald | Tried: works by hand; ggdiagram's colors make no ggplot2 legend | A function that makes a key from named styles |
| **7. Headings over columns** (Wave 1, Wave 2), with or without braces | 2: Davies, Wang | Tried (without braces): works by hand, from the `x` values in `@layout` | Headings for the layers of a path diagram. Design it with idea 1 |
| **8. Two growth processes, mirrored**, with one set of indicators above and the other below | 2: Warfel, Hill | Tried: `ob_path_diagram()` puts both in one row. This is clear with four waves each, but wide with more | An option for a mirrored layout. Moving the nodes with `place()` was not tried |
| **9. Icons or pictures in nodes** | 2: Rodriguez, Cohen | Tried: `<img src='file.png' width='30'/>` works in a label (a local PNG file, with the ragg device) | No new code: an example in an article, because none shows it |

Ideas 1 to 3 were added to `dev/priorities.md` (section 5) on 2026-12-25.

### To reproduce ideas 1 and 4

``` r
# Idea 1: a random-intercept cross-lagged panel model
model <- "
RA =~ 1*a1 + 1*a2 + 1*a3 + 1*a4
RB =~ 1*b1 + 1*b2 + 1*b3 + 1*b4
wa1 =~ 1*a1
wa2 =~ 1*a2
wa3 =~ 1*a3
wa4 =~ 1*a4
wb1 =~ 1*b1
wb2 =~ 1*b2
wb3 =~ 1*b3
wb4 =~ 1*b4
wa2 + wb2 ~ wa1 + wb1
wa3 + wb3 ~ wa2 + wb2
wa4 + wb4 ~ wa3 + wb3
RA ~~ RB
wa1 ~~ wb1
"
ggdiagram(font_size = 12) +
  ob_path_diagram(model, estimates = "none", residuals = "none")

# Idea 4: the arrow runs along the top of M, not over it
x <- ob_rectangle(x = 0, y = 0, width = 2, height = 1, label = "X")
m <- ob_rectangle(x = 4, y = 0, width = 2, height = 1, label = "M")
y <- ob_rectangle(x = 8, y = 0, width = 2, height = 1, label = "Y")
ggdiagram() + x + m + y + connect(x@north, y@north, route = "vhv")
```

### Already covered

Tried:

- **Boxes with text on the left and counts on the right**, as in participant flow diagrams (Hart): `ob_parts()`, though with a line between the columns by default
- **One moderator of two paths** (Leer): `ob_path_diagram()`
- **Covariances among all the residuals, and a color for each predictor's paths** (Dugan): `residuals = "error"` and `restyle_each()`
- **Arrows both ways between states, with counts** (Yoneda): `ob_graph()`, though two of the arrows ran close together
- **A growth model of latent variables, with eight waves** (Ringwald): `ob_path_diagram()`
- **Boxes with bulleted lists** (Rodriguez): `&bull;` and `<br>` in a label

Not tried: small diagrams repeated in panels, with a timeline (Ma, Leer); a tree of ellipses (Dugan); and a triangle that points to a variable (Burt).

### Articles

| First author | Published online | DOI | Diagram |
|---|---|---|---|
| Rodriguez | 2026-11-30 | [10.1037/dev0002301](https://doi.org/10.1037/dev0002301) | Fig. 1: conceptual model with lists in boxes, icons, four kinds of arrows, and a key |
| Ma | 2026-09-03 | [10.1037/pspp0000614](https://doi.org/10.1037/pspp0000614) | Fig. 1: timeline above a panel for each research question |
| Yoneda | 2026-06-15 | [10.1037/pspp0000606](https://doi.org/10.1037/pspp0000606) | Fig. 1: transitions among four states, with counts along the arrows |
| Cohen | 2025-11-03 | [10.1037/dev0002092](https://doi.org/10.1037/dev0002092) | Fig. 1: task procedure, as stacks of cards with pictures |
| Dugan | 2025-10-27 | [10.1037/pspi0000502](https://doi.org/10.1037/pspi0000502) | Fig. 1: hierarchy. Fig. 2: growth model with outcomes. Fig. 3: predictors of five outcomes, with paths colored by predictor |
| Ringwald | 2025-09-18 | [10.1037/pspp0000576](https://doi.org/10.1037/pspp0000576) | Fig. 1: growth model of eight latent variables, with a key for two kinds of indicators |
| Hill | 2025-08-14 | [10.1037/pspp0000574](https://doi.org/10.1037/pspp0000574) | Fig. 1: two growth processes, mirrored, and a random-intercept panel model |
| Price | 2025-06-09 | [10.1037/dev0002000](https://doi.org/10.1037/dev0002000) | Fig. 1: random-intercept panel model of three variables, with nonsignificant paths in gray |
| Warfel | 2025-05-15 | [10.1037/pspp0000561](https://doi.org/10.1037/pspp0000561) | Fig. 1: two growth processes, mirrored, with solid and dashed trunks to the waves |
| Davies | 2025-05-12 | [10.1037/dev0001990](https://doi.org/10.1037/dev0001990) | Fig. 1: path model with braces over the waves, and nonsignificant paths thin and dotted |
| Wang | 2024-10-31 | [10.1037/dev0001887](https://doi.org/10.1037/dev0001887) | Fig. 2: panel model of six variables, with only the paths of interest |
| Leer | 2024-08-22 | [10.1037/dev0001812](https://doi.org/10.1037/dev0001812) | Fig. 1: mediation with an arrow over the top, repeated for three groups with a moderator |
| Hart | 2024-08-22 | [10.1037/dev0001824](https://doi.org/10.1037/dev0001824) | Fig. 1: participant flow for two groups, in bands by wave |
| Burt | 2024-03-21 | [10.1037/dev0001738](https://doi.org/10.1037/dev0001738) | Fig. 1: twin model with a moderator |
| Bracegirdle | 2023-06-19 | [10.1037/pspi0000426](https://doi.org/10.1037/pspi0000426) | Fig. 1: random-intercept panel model of three variables, with trunks and shaded regions |
| Park | 2023-05-11 | [10.1037/dev0001522](https://doi.org/10.1037/dev0001522) | Fig. 1: panel model of two waves, with only significant paths and one thick |

### How to repeat it

1. Search figure captions with the `FIG:` field of Europe PMC's search service, e.g., `JOURNAL:"Developmental psychology" AND IN_EPMC:y AND FIG:"cross-lagged"`. It answers in seconds. (NCBI's text-mining service, used for the apa7 trial, refused most requests.)
2. View each figure on its PubMed Central page. Captions with "model" or "actor-partner" also bring in plots of data.
3. Build the main features with invented values, and run `check_diagram()`.

## Round 2: *Journal of Experimental Psychology: General* and *Psychological Methods* (2026-12-25, draft)

### Sample and its limits

16 figures from 16 articles (8 from each journal) published from January 2023 to July 2026, chosen for variety as in the trial.

- Europe PMC has full text for 85 of 697 *JEP: General* articles and only 22 of 344 *Psychological Methods* articles. Eight of those 22 are here, so another round with that journal would add little.
- Many *JEP: General* figures combine a diagram of the task with plots of the results. Only the diagrams are described.
- "Tried" means built with invented content in the development version (2127ec0).

### Ideas, by how often they appeared

Numbers continue from the trial.

| Idea | Articles | ggdiagram now | Suggestion |
|---|---|---|---|
| **9 (again). Pictures in nodes** | 5: Phaneuf-Hadd, Karagoz, Wan, Sayalı, Baribault (7 with the trial) | Tried: `<img>` in a label works, but its size is fixed on the page, not in plot units. In a figure half as large, the picture takes up twice as much of its box | More than an example after all: a picture sized in plot units, so that it can be placed, moved, and rescaled with its shape |
| **10. Trial sequences**: overlapping screens in a diagonal cascade, with durations and an arrow for time | 5: Phaneuf-Hadd, Thornton, Karagoz, Wan, Sayalı. Bustos has one in a flat strip | Tried: works by hand in about 10 lines (below). `ob_array()` with a negative `sep` also places overlapping screens | An example in an article first. A function only if that proves clumsy |
| **11. Math symbols in nodes and on arrows** | 3: Galanter, Brindle, Wilcox | Tried: Markdown is enough for Greek letters and subscripts. A shape's `label` cannot be an `ob_latex()`, so other equations have to be placed over the shape | Let `label` take an equation. Decide with the ggtypst item in the backlog |
| **2 (again). Paths styled by significance** | 1: Freis (4 with the trial) | As in the trial | As in the trial |
| **5 (again). A shared trunk** | 1: Baribault, where two arrows merge into one (3 with the trial) | As in the trial | Include merging as well as branching |
| **12. A detail enlarged in a larger box**, joined by lines or a wedge | 2: Phaneuf-Hadd, Karagoz | Tried: works by hand, with an `ob_polygon()` between the corners of two rectangles | A version of the "Magnified insets" item in section 6 of `dev/priorities.md`, with new content in the box instead of a magnified copy |

Seen in one article only, so not proposed yet:

- Fixed paths dashed and estimated paths solid (Georgeson). Tried: `restyle(dg, "fixed")` stops for a model with one group, because the keyword is only for several groups. It could be decided with idea 2.
- The arrows of an indirect effect in one color (Pesigan). A selector for the paths between two variables would do it.
- Standard errors in brackets after the estimates (Freis). Tried: works with `restyle()` and `se` in `@data`, but four loadings of one factor then crowd.
- Small plots inside boxes (Brindle)
- Short arrows that go nowhere, for a covariate that affects everything (S. Park)

Idea 9 (section 6), idea 10 (section 7, as an example), and the problem below (backlog) were added to `dev/priorities.md` on 2026-12-25.

### Problem in ggdiagram found while testing

- [ ] Labels that Markdown reads as a list or a heading stop the plot with an error from gridtext ("a tag that isn't supported yet: `<ul>`"): `"+"`, `"-"`, `"- 2"`, `"1."`, `"1. Consent"`, `"#"`, and `"# trials"`. `"+"` is the fixation cross of most trial sequences, and numbered steps are common in flowcharts. `"&plus;"`, `"\\+"`, and `"&minus;"` work. To reproduce: `ggdiagram() + ob_circle(label = "+")`.

### To reproduce idea 10

``` r
i <- 0:3
screens <- ob_rectangle(
  x = 2.2 * i,
  y = -1.3 * i,
  width = 3,
  height = 2,
  fill = "white",
  color = "black",
  label = c("&plus;", "house", "?", "Correct!")
)
durations <- ob_label(
  c("500 ms", "1000 ms", "until response", "750 ms"),
  center = ob_point(2.2 * i - 1.5, -1.3 * i - 1.05),
  hjust = 0,
  vjust = 1,
  fill = NA,
  size = 10
)
ggdiagram(font_size = 12) +
  screens +
  durations +
  connect(ob_point(-1.6, -2.2), ob_point(3.4, -5.2))
```

`check_diagram()` lists the overlaps, which are intended (`ignore = "overlap"`).

### Already covered

Tried:

- **Causal graphs with words for nodes, without outlines** (S. Park): `ob_graph()` with `color = NA` for the nodes
- **Plate notation** (Wilcox): nested `ob_rectangle(fit = )`, with a label in the corner of each
- **Residual variances as short arrows** (Freis): `residuals = "arrow"`

Not tried: nodes colored by their role (Galanter); arrows and labels on a plot of data (Darby), which the data plots article covers; boxes with headings (Baribault), which `ob_parts()` makes; and an arrow to the path from a triangle (Whitaker).

### Articles

| First author | Published online | DOI | Figure |
|---|---|---|---|
| Galanter | 2026-07-23 | [10.1037/met0000812](https://doi.org/10.1037/met0000812) | Fig. 1: causal graph, with nodes colored by role |
| Wan | 2025-11-03 | [10.1037/xge0001848](https://doi.org/10.1037/xge0001848) | Fig. 1: trial sequence with pictures, and two conditions |
| S. Park | 2025-10-27 | [10.1037/met0000803](https://doi.org/10.1037/met0000803) | Fig. 1: causal graph with words for nodes, and a box around a variable that is conditioned on |
| Pesigan | 2025-10-02 | [10.1037/met0000779](https://doi.org/10.1037/met0000779) | Fig. 1: four mediation models, with the indirect effect in red |
| Brindle | 2025-08-11 | [10.1037/met0000785](https://doi.org/10.1037/met0000785) | Fig. 1: algorithm as a cycle, with equations and small plots |
| Phaneuf-Hadd | 2025-03-27 | [10.1037/xge0001745](https://doi.org/10.1037/xge0001745) | Fig. 1: trial sequence, with one screen enlarged |
| Darby | 2024-12-12 | [10.1037/xge0001680](https://doi.org/10.1037/xge0001680) | Fig. 4: simulated data, with arrows for the parameters of the model |
| Whitaker | 2024-09-12 | [10.1037/met0000690](https://doi.org/10.1037/met0000690) | Fig. 5: path diagram with variances, a triangle, and shadows |
| Bustos | 2024-05-02 | [10.1037/xge0001598](https://doi.org/10.1037/xge0001598) | Fig. 1: trial sequence in a strip, and angles between arrows |
| Georgeson | 2023-12-21 | [10.1037/met0000628](https://doi.org/10.1037/met0000628) | Fig. 3: two-wave mediation model, with fixed paths dashed |
| Karagoz | 2023-12-07 | [10.1037/xge0001491](https://doi.org/10.1037/xge0001491) | Fig. 1: states of a task, two trial sequences, and a matrix |
| Freis | 2023-09-04 | [10.1037/xge0001471](https://doi.org/10.1037/xge0001471) | Fig. 2: factor model, with standard errors in brackets |
| Sayalı | 2023-08-24 | [10.1037/xge0001449](https://doi.org/10.1037/xge0001449) | Fig. 1: rules of a task as trees, and stacks of screens |
| Thornton | 2023-04-27 | [10.1037/xge0001405](https://doi.org/10.1037/xge0001405) | Fig. 1: two trial sequences with words and rating scales |
| Baribault | 2023-03-27 | [10.1037/met0000554](https://doi.org/10.1037/met0000554) | Fig. 1: workflow, with headings on the boxes, pictures, and arrows that merge |
| Wilcox | 2023-01-05 | [10.1037/met0000541](https://doi.org/10.1037/met0000541) | Fig. 1: graphical model in plate notation |

Search terms that worked best: "schematic", "procedure", "illustration", "trial sequence", and "paradigm" for tasks, and "acyclic" for causal graphs. S. Park's caption says "DAG", which was not searched for.

## Round 3: *Psychological Bulletin* and *Journal of Educational Psychology* (2026-12-25, draft)

### Sample and its limits

23 figures from 18 articles (9 from each journal) published from June 2023 to December 2026, chosen for variety as before.

- Europe PMC has full text for 23 of 146 *Psychological Bulletin* articles. It lists only 20 *Journal of Educational Psychology* articles for this period, all with full text, which is only a part of what the journal published. Another round with either journal would add little.
- Only parts of the study selection charts of Breit, Hien, and Leachman were seen.
- "Tried" means built with invented content in the development version (41b363d, with the uncommitted changes of 2026-12-25).

### Ideas, by how often they appeared

Numbers continue from round 2.

| Idea | Articles | ggdiagram now | Suggestion |
|---|---|---|---|
| **13. Study selection charts** (PRISMA): boxes with counts, side boxes with reasons for exclusion, and often vertical bands for the phases | 8: Borriello, Tyra, Leachman, Farris, Hart, Breit, Tung, Hien. All but Hart and Hien have the bands | Tried: works by hand in about 15 lines, bands included, but the height of each box is a guess. Labels with a border, used as boxes, take their height from their text and still take connectors (below). *Automation* has a participant flow diagram, with heights set by hand | An example that uses labels as boxes and computes the counts from data |
| **14. Indented or bulleted lists in a box** | 6: Borriello, Tyra, Leachman, Farris (indents); Hart, Hien (bullets) | Tried: Markdown lists stop the plot (the bug found in round 2). `&nbsp;`, `&emsp;`, and em spaces at the start of a line are dropped. Lines that start with `&bull;` work, but a long item wraps back to the margin | Draw Markdown lists with hanging indents instead of only avoiding the error |
| **15. Part of a model emphasized**, the rest gray or dashed | 3: Kim, McCauley, Greene | Tried: `restyle()` fades a node of a path diagram, but not the paths that touch it, which need their own ids | A way to choose a variable with all of its paths |
| **4 (again). Arrows that go around other nodes, with square corners** | 2: Kim, Greene (4 over the three rounds) | As in the trial | As in the trial |
| **5 (again). A shared trunk** | 1: Greene (4) | As in the trial | As in the trial |
| **7 (again). Headings over columns** | 2: Borriello, Hecht (4) | As in the trial | As in the trial |
| **2 (again). Paths styled by significance** | 1: Kim (5) | As in the trial | As in the trial |
| **9 (again). Pictures in nodes** | 1: Hecht (8) | As in round 2 | As in round 2 |
| **12 (again). A detail enlarged** | 1: Han (3) | As in round 2 | As in round 2 |

Idea 13 (section 7, as an example), idea 14 (section 6), and the problem below (backlog) were added to `dev/priorities.md` on 2026-12-25.

### To reproduce ideas 13 and 14

``` r
box <- redefault(
  ob_label,
  halign = 0,
  fill = "white",
  label.color = "black",
  label.padding = ggplot2::margin(5, 6, 5, 6)
)
main <- box(
  c("Reports assessed (*n* = 120)", "Studies included (*n* = 58)"),
  center = ob_point(0, c(0, -4)),
  text_width = 3.6
)
excluded <- box(
  paste0(
    "Reports excluded (*n* = 62):<br>",
    "&bull; No outcome (*n* = 30)<br>",
    "&bull; Not in English (*n* = 20)<br>",
    "&bull; Fewer than 10 participants per condition at the last follow-up (*n* = 12)"
  ),
  center = ob_point(5.5, 0),
  text_width = 4
)
ggdiagram(font_size = 11) +
  main +
  excluded +
  connect(main[1], main[2]) +
  connect(main[1], excluded)
```

The last reason wraps to the margin, not under its first word (idea 14). In a smaller figure, a line can also break inside "*n* = 62". `&nbsp;` does not prevent it.

### Problem in ggdiagram found while testing

- [ ] Nonbreaking spaces are lost in labels with a `text_width`. `"(*n*&nbsp;=&nbsp;62)"` is drawn without the space after *n*, and the line still breaks before 62. To reproduce: `ggdiagram(font_size = 14) + ob_label("Reports excluded (*n*&nbsp;=&nbsp;62)", center = ob_point(0, 0), text_width = 2.2) + ob_rectangle(width = 3, height = 2, fill = NA)`, saved at 2 by 1.6 inches.

### Already covered

Tried:

- **An arrow that leaves from the middle of another arrow** (Hart): `connect(a@midpoint(.5), b)`. The same makes **moderation of moderation** (McCauley).
- **Network of treatment comparisons** (Hien), with circles sized by participants and lines by comparisons: about 8 lines with `ob_circle()` and `connect()`
- **Overlapping regions** (Asher): rectangles with `alpha`

Not tried: block arrows (Yu, Gresham), which `ob_block_arrow()` makes; lists under headings (Yu, Rose, Gresham), which `ob_parts()` makes; clouds and braces (Hecht); and the estimates of several groups on one path (Cole), which `ob_path_diagram(groups = "combined")` shows.

### Articles

| First author | Published online | DOI | Figures |
|---|---|---|---|
| Hecht | 2026-12-03 | [10.1037/edu0001105](https://doi.org/10.1037/edu0001105) | Fig. 1: conceptual model on two axes, with clouds and braces; Fig. 2: timeline with icons; Fig. 4: mediation model |
| Han | 2026-09-14 | [10.1037/bul0000533](https://doi.org/10.1037/bul0000533) | Fig. 1: cycle, wedge with circles, and one part enlarged |
| Borriello | 2026-09-01 | [10.1037/bul0000534](https://doi.org/10.1037/bul0000534) | Fig. 1: study selection in two streams; Fig. 2: two path models with headings for time |
| Tyra | 2026-05-01 | [10.1037/bul0000529](https://doi.org/10.1037/bul0000529) | Fig. 1: study selection, with 14 reasons for exclusion |
| Gresham | 2025-08-01 | [10.1037/bul0000488](https://doi.org/10.1037/bul0000488) | Fig. 1: boxes with headings in three levels, with block arrows |
| Yu | 2025-07-10 | [10.1037/edu0000967](https://doi.org/10.1037/edu0000967) | Fig. 1: conceptual model with lettered block arrows |
| McCauley | 2025-03-03 | [10.1037/edu0000945](https://doi.org/10.1037/edu0000945) | Fig. 1: moderators of moderation |
| Leachman | 2025-03-03 | [10.1037/edu0000932](https://doi.org/10.1037/edu0000932) | Fig. 1: study selection |
| Farris | 2025-02-01 | [10.1037/bul0000464](https://doi.org/10.1037/bul0000464) | Fig. 1: study selection |
| Asher | 2024-11-11 | [10.1037/edu0000921](https://doi.org/10.1037/edu0000921) | Fig. 1: conceptual model with two overlapping gray regions |
| Hart | 2024-10-01 | [10.1037/bul0000450](https://doi.org/10.1037/bul0000450) | Fig. 1: study selection, with bullets |
| Rose | 2024-07-18 | [10.1037/edu0000876](https://doi.org/10.1037/edu0000876) | Fig. 1: conceptual model with lists under headings |
| Kim | 2024-05-01 | [10.1037/edu0000841](https://doi.org/10.1037/edu0000841) | Fig. 2: structural equation model, with control variables grayed out |
| Breit | 2024-02-08 | [10.1037/bul0000425](https://doi.org/10.1037/bul0000425) | Fig. 1: general factor and 11 abilities; Fig. 3: study selection |
| Tung | 2023-11-16 | [10.1037/bul0000407](https://doi.org/10.1037/bul0000407) | Fig. 1: study selection |
| Hien | 2023-11-16 | [10.1037/bul0000409](https://doi.org/10.1037/bul0000409) | Fig. 1: study selection, with bullets; Fig. 2: network of treatment comparisons |
| Greene | 2023-11-01 | [10.1037/edu0000842](https://doi.org/10.1037/edu0000842) | Fig. 1: conceptual model, with the parts studied shaded |
| Cole | 2023-06-01 | [10.1037/edu0000806](https://doi.org/10.1037/edu0000806) | Fig. 1: structural equation model, with estimates for three groups on each path |

## Round 4: *Journal of Applied Psychology* (2026-12-25, draft)

### Sample and its limits

21 articles chosen by the maintainer, first published online from July 2025 to December 2026. By their captions, 14 have diagrams (18 were viewed) and 7 have only plots of data or maps: Holtz, Lawrence-Thomas, Peschmann, Sharma, Alameer, Hoseingholizade, and Mai. These are the publisher's PDFs, not author manuscripts as in the other rounds.

This is the first round judged by purpose. The weaknesses are judgments. "Tried" means built with invented values in the development version (3109cd2, with uncommitted changes to `R/`).

### What the figures are for, and how to do it better

| Purpose | Articles | Weakness of the usual drawing | Better, and what ggdiagram needs |
|---|---|---|---|
| **16. An effect that depends on something else** (moderation) | 7: Lievens, Chu, Li, Xu, Casper, Spoelma, Bernerth | An arrow that points at another arrow says only that the effect changes. It does not say in which direction, by how much, or whether the effect vanishes or reverses. A minus sign on it is ambiguous: Chu's note has to explain the signs | Draw the same small model at a low and a high value of the moderator, with the width of the arrow showing the effect. Tried: about 10 lines by hand. Wanted: a way for `ob_path_diagram()` to draw a fitted model at chosen values of a moderator |
| **17. Which paths matter, and how sure we are** | 3: Li, Stajkovic, Rai | Stars and dashes sort paths at .05. A reader cannot see size without reading every number, and precision is a number in parentheses or missing. Stajkovic's colors have no stated meaning | Draw each path as wide as the far end of its confidence interval in a pale color, and as wide as the near end in a dark color. An interval that holds zero has no dark part, and one that barely excludes zero looks almost the same, as it should. Tried: works (below). Wanted: an option of `ob_path_diagram()` |
| **18. The level that a variable belongs to** (e.g., people and days) | 4: Li, Yoon, Spoelma, Bernerth | A dashed line across the figure looks like a path, and its labels sit far from the variables | A shaded band for each level, named in its corner. Tried: works by hand, with two rectangles. Wanted: bands around the levels, stages, or waves of a diagram, sized from the nodes. This also does the job of headings over columns (idea 7) |
| **13 (again). Where records were lost** | 1: Xi (9 with round 3) | 1,224 articles and 37 get boxes of about the same size | Bars to scale, joined by pale wedges, with the losses beside them. Tried: about 15 lines, and it shows at once that nearly all are lost at one step. An example, beside the boxes that PRISMA asks for |
| **19. A process with many ideas** | 3: Kreiner, Casper, Dwivedi | The text of the article is moved into the figure, in type too small to read. Dwivedi's needs a turned page | Fewer words, or one overview and a figure for each part. This is advice, not a feature. `check_diagram()` could warn about text that will be too small in print, or about too many words |

Two figures have purposes that a diagram does not serve well. Stajkovic's Fig. 11 puts 12 ordered values on a drawing of a block, where a small table or dot plot would show them without distortion. Lievens's Figs. 1 and 2 repeat a whole model to show a few changed words, which one figure with the changes marked would show.

Ideas 16 and 17 were added to `dev/priorities.md` (section 5) on 2026-12-25.

### Cautions about idea 17

- Width shows size, not sign. Negative paths need another mark, such as a second color and the sign on the label.
- Widths can be compared only when the estimates are on a common scale (e.g., standardized).
- People judge width less exactly than position, so the numbers should stay on the paths or in a table.
- Large widths crowd small figures. The widest path should set the scale.

### To reproduce idea 17

``` r
paths <- data.frame(
  from = c(1, 1, 2, 3),
  to = c(2, 3, 4, 4),
  low = c(.35, -.05, .20, .02),
  high = c(.55, .25, .60, .16)
)
# ends of each interval nearest to zero and farthest from it
near <- ifelse(
  paths$low * paths$high <= 0,
  0,
  pmin(abs(paths$low), abs(paths$high))
)
far <- pmax(abs(paths$low), abs(paths$high))
nodes <- ob_rectangle(
  x = c(0, 5, 5, 10),
  y = c(0, 2, -2, 0),
  width = 2.4,
  height = 1.1,
  label = c("Stress", "Sleep", "Support", "Mood")
)
band <- function(i, size, color, ...) {
  connect(
    nodes[paths$from[i]],
    nodes[paths$to[i]],
    linewidth = 16 * size[i],
    color = color,
    arrow_head = list(),
    resect = 3,
    ...
  )
}
ggdiagram(font_size = 12) +
  band(1:4, far, "#E8C7CD") +
  band(which(near > 0), near, "#A41E35") +
  connect(nodes[paths$from], nodes[paths$to], color = "black", linewidth = .3) +
  nodes
```

### Problem in ggdiagram found while testing

- [ ] `check_diagram()` does not report a label that is partly covered by the head of a thick arrow. To reproduce: join two rectangles that are 1 high and 6 apart with `connect(n[1], n[2], linewidth = 6, label = ob_label("0.60", vjust = 0, fill = NA, label.margin = ggplot2::margin(0, 0, 8, 0)))`. This matters for ideas 16 and 17, which use thick lines.

### Articles

| First author | Published online | DOI | Figures |
|---|---|---|---|
| Zhang | 2026-12-14 | [10.1037/apl0001454](https://doi.org/10.1037/apl0001454) | Fig. 1: examples of questionnaire items in boxes |
| Xu | 2026-12-14 | [10.1037/apl0001451](https://doi.org/10.1037/apl0001451) | Fig. 1: hypotheses, with their numbers and signs on the paths |
| Li | 2026-12-14 | [10.1037/apl0001431](https://doi.org/10.1037/apl0001431) | Figs. 1 and 3: estimates for two levels, with nonsignificant paths dashed |
| Chu | 2026-12-14 | [10.1037/apl0001460](https://doi.org/10.1037/apl0001460) | Fig. 1: one moderator of two paths, with plus and minus signs |
| Xi | 2026-11-30 | [10.1037/apl0001446](https://doi.org/10.1037/apl0001446) | Fig. 1: study selection |
| Spoelma | 2026-11-12 | [10.1037/apl0001440](https://doi.org/10.1037/apl0001440) | Fig. 1: moderated mediation at two levels |
| Casper | 2026-11-12 | [10.1037/apl0001445](https://doi.org/10.1037/apl0001445) | Fig. 1: process model, with secondary paths in gray |
| Yoon | 2026-10-26 | [10.1037/apl0001430](https://doi.org/10.1037/apl0001430) | Fig. 1: effects carried over between tasks; Fig. 2: theory at two levels |
| Lievens | 2026-09-28 | [10.1037/apl0001420](https://doi.org/10.1037/apl0001420) | Figs. 1 and 2: the same model twice, for old and new kinds of tests |
| Stajkovic | 2026-08-03 | [10.1037/apl0001381](https://doi.org/10.1037/apl0001381) | Fig. 4: mediation; Fig. 11: summary of results on a three-dimensional block |
| Kreiner | 2026-07-09 | [10.1037/apl0001400](https://doi.org/10.1037/apl0001400) | Fig. 1: process model in two stages |
| Rai | 2026-04-23 | [10.1037/apl0001373](https://doi.org/10.1037/apl0001373) | Fig. 3: mediation |
| Dwivedi | 2026-04-06 | [10.1037/apl0001375](https://doi.org/10.1037/apl0001375) | Fig. 3: process model with five themes, on a turned page |
| Bernerth | 2026-02-02 | [10.1037/apl0001345](https://doi.org/10.1037/apl0001345) | Fig. 1: theory at two levels |

---

Drafted with AI assistance (Claude Opus 5.6, Anthropic). Reviewed and edited by [name and title, after review], CEHD, Temple University.
