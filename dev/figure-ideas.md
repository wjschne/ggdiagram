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

Ideas 16, 17, and 18 were added to `dev/priorities.md` (section 5) on 2026-12-25.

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

## Round 5: *Structural Equation Modeling* (2026-12-25, draft)

### Sample and its limits

36 articles chosen by the maintainer, published online from April 2025 to October 2026. All but one (Sen) have diagrams. 79 pages with diagrams were viewed, most of them small, on sheets of six. Plots of simulation results were skipped.

This is a journal of methods, so most of its figures explain a model, and few show results. That is a different job from the figures of the other rounds, and closer to teaching. The counts say what methodologists draw, not what applied researchers need.

"Tried" means built with invented values in the development version (dee3b5b, with uncommitted changes to `R/connect.R`). The weaknesses are judgments.

### What the figures are for, and how to do it better

| Purpose | Articles | Weakness of the usual drawing | Better, and what ggdiagram needs |
|---|---|---|---|
| **20. How scores split into two levels** (between and within) | 9: Li and Jia, Keintzel, Lohmann (2026a), Chen, McNeish (2026a, 2026b), Ketzer, Konold, J. Kim | Often three separate diagrams (decomposition, within, between), so the reader has to match symbols across them. Lines divide the levels | One diagram: observed scores in the middle, their between parts above, and their within parts below, as Konold draws it, with a band for each level (idea 18). Tried by hand: works (below). **`ob_path_diagram()` stops at lavaan's `level:` syntax** ("not supported yet"); it reads multilevel models from lme4 only |
| **21. How models differ** (nested, competing, or built up in steps) | 10: Leonhardt, Silva Díaz, Piras, Park, Rafiee, Lai, Sukpan, Konold, Whittaker, Perez Alonso | Whole models are repeated, and the reader has to find what changed. Whittaker's six models differ by a few paths, and only the first marks them (dashes). Piras (red arrows), Silva Díaz (dashes), and Perez Alonso (bold zeros) mark them throughout | One layout for all (DRAW-20), made from every path of every model. The paths that differ stand out, and a missing path stays as a faint dashed one. Tried: works (below), but the user has to list the paths. Wanted: give `ob_path_diagram()` a list of models, as with groups |
| **22. Correlations among many random effects** | 4: Chen, Keintzel, McNeish (2026a, 2026b) | Arcs tangle: Chen's eight random effects have a net of them under the row. McNeish leaves them out "to improve legibility" | A triangle of cells under the row of nodes, where the cell for two nodes is where their diagonals meet. It has room for the numbers, and color shows size and sign. Tried with six nodes: every correlation can be read, where the 15 arcs could not even take labels |
| **23. A long row, shortened** (`y1`, `y2`, …, `y20`) | 9: Wang, Piras, Amorim, McNeish (2026a), Foldnes, Ketzer, Lee, Lim, J. Kim | None. It says that the pattern goes on | Tried: `omit()` and `restyle()` do it for a variable that stands for the gap (below). An example for `lavaan-diagrams.qmd`, or an argument that names the indicators to show |
| **24. Composites** (made from their indicators, not the cause of them) | 3: Hwang, Cheah, Konold | SmartPLS draws them as circles, like latent variables (Cheah). Hwang uses hexagons and says so, as do Schuberth et al. (2018) | Hexagons, with arrows from the indicators. **`ob_path_diagram()` stops at `<~`** ("not supported yet"). For now, `latent = redefault(ob_ngon, n = 6, radius = 1, fill = "white")` draws hexagons |
| **25. Which method to use, or how an algorithm runs** (decision trees and flowcharts) | 7: Zhang, Depaoli (2026b), Lim, Sukpan, Marcoulides, Browne, Perez Alonso | Long conditions on the arrows (Sukpan), and boxes with a page of text (Perez Alonso) | Depaoli's tree does it well: short questions in the nodes, yes and no on the arrows. The roadmap has tree layouts (section 6, general graph layouts). This is a reason to do them earlier |
| **26. The same thing in a diagram and in a plot** | 1: Keintzel | | Keintzel gives three paths a color each, and uses the same colors for their estimates in the bar chart below. The diagram becomes the key of the plot. A pattern worth an example in `data-plots.qmd` |

Ideas from other rounds that came back: **12, a detail enlarged** (Lim joins an indicator to the plot of its distribution; tried with `ob_function()`, and it works), **10, trial sequences** (Keintzel, the best so far: braces name the trials), and **plates** (Ketzer, Wang), which work already.

Seen in one or two articles: wavy arrows from a latent response to the categories observed (McNeish, 2026a, 2026b; `connect(distort = "sinewave")` works), windows of time that overlap (Chen; rectangles work), labels that point at parts of a model to say which step estimates them (Mingchi; `ob_callout()` was not tried), and *R*² inside latent variables (Cheah).

**Worth reading for its content:** Ketzer et al. compare four notations for the same multilevel model (Mplus, extended RAM, Curran and Bauer, and generalized latent variable) with causal graphs. ggdiagram draws only Curran and Bauer's. If two-level models are added, this is a guide to the choices.

### Order suggested

1. **Two-level models (20).** The commonest diagram here that `ob_path_diagram()` cannot draw. It needs bands (idea 18), which other figures need as well.
2. **Models that differ (21).** New, useful to anyone who compares models, and close to what several groups do now.
3. **A triangle of correlations (22).** New, as far as these five rounds show, and it solves a problem that authors now solve by leaving things out. It would also suit correlated predictors and factors.

Composites (24) are a smaller gap for this package's users. Ideas 23 and 26 need examples, not code.

Ideas 20, 21, 22, and 24 (section 5) and the problem below (backlog) were added to `dev/priorities.md` on 2026-12-25.

### Cautions

- **Idea 21:** a faint path can be taken for a weak effect, so the note has to say that it is absent from the model. Models with different variables have no shared layout.
- **Idea 22:** the triangle departs from the double-headed arrow of path diagrams (PATH-1), so it should be asked for, not a default. It holds correlations. Covariances on different scales cannot share one color scale. In a row, nodes have to be evenly spaced.

### To reproduce ideas 20 to 23

``` r
# Idea 20: both stop with an error
ob_path_diagram("level: 1\n fw =~ y1 + y2 + y3\nlevel: 2\n fb =~ y1 + y2 + y3")
ob_path_diagram("A <~ a1 + a2 + a3\nB =~ b1 + b2 + b3\nB ~ A")

# Idea 20 by hand
x <- c(0, 2.2, 4.4)
parts <- redefault(ob_circle, radius = .6, fill = "white")
band <- ob_rectangle(
  ob_point(1, c(3.75, -3.75)),
  width = 10,
  height = 4.6,
  fill = c("#FFF2E8", "#DEEFEC"),
  color = NA
)
observed <- ob_rectangle(ob_point(x, 0), width = 1.5, height = 1, label = paste0("y", 1:3))
between <- parts(ob_point(x, 2.4), label = paste0("y", 1:3, "B"))
within <- parts(ob_point(x, -2.4), label = paste0("y", 1:3, "W"))
factors <- ob_circle(ob_point(2.2, c(5, -5)), radius = .8, label = c("FB", "FW"), fill = "white")
ggdiagram(font_size = 9) +
  band +
  connect(factors[1], between, resect = 1.5) +
  connect(factors[2], within, resect = 1.5) +
  connect(between, observed, resect = 1.5) +
  connect(within, observed, resect = 1.5) +
  observed + between + within + factors +
  ob_label(c("Between", "Within"), center = ob_point(-3, c(3.75, -3.75)), fill = NA)

# Idea 21: one layout, with the paths that differ marked
every_path <- "
F1 =~ y1 + y2 + y3 + y4 + y5
F2 =~ y5 + y6 + y7 + y8
F1 ~~ F2
"
differs <- c("F1 =~ y5", "F1 ~~ F2")
model <- function(missing) {
  dg <- ob_path_diagram(every_path, residuals = "none")
  for (id in differs) {
    dg <- if (id %in% missing) {
      restyle(dg, id, color = "#D8A5AE", linetype = "22", linewidth = .4)
    } else {
      restyle(dg, id, color = "#A41E35", linewidth = 1)
    }
  }
  dg
}
ggdiagram(font_size = 9) +
  model(character(0)) +
  nudge(model("F1 =~ y5"), y = -10) +
  nudge(model(differs), y = -20)

# Idea 22: a triangle of correlations
r <- matrix(c(1, .4, -.3, .1, .4, 1, .6, .2, -.3, .6, 1, -.5, .1, .2, -.5, 1), 4)
pair <- which(upper.tri(r), arr.ind = TRUE)
value <- r[pair]
space <- 1.7
cells <- ob_rectangle(
  ob_point(rowMeans(pair) * space, -1 - (pair[, 2] - pair[, 1]) * space / 2),
  width = space / sqrt(2),
  height = space / sqrt(2),
  angle = degree(45),
  fill = scales::col_numeric(c("#2B6C8A", "white", "#A41E35"), c(-1, 1))(value),
  color = "white"
)
ggdiagram(font_size = 10) +
  cells +
  ob_circle(ob_point(1:4 * space, 0), radius = .72, label = LETTERS[1:4], fill = "white") +
  ob_label(signs_centered(value), center = cells@center, color = "black", fill = NA)

# Idea 23: a row with a gap
dg <- ob_path_diagram(
  "F =~ y1 + y2 + gap + y20",
  labels = c(gap = "\u2026"),
  residuals = "none"
)
ggdiagram(font_size = 14) +
  restyle(omit(dg, "F =~ gap"), "gap", color = NA, fill = NA)
```

### Possible problem in ggdiagram found while testing

- [ ] The label of a shape with `color = NA` is not drawn, because it takes the shape's color: `ggdiagram() + ob_rectangle(fill = "#CFE1E9", color = NA, label = "Group 1")`. `check_diagram()` reports it as hidden. Connectors of such shapes take the fill or black (ARG-2c), so black may be expected here as well.

### Articles

| First author | Published online | DOI | Diagrams |
|---|---|---|---|
| Hwang | 2026-10-20 | [10.1080/10705511.2026.2695671](https://doi.org/10.1080/10705511.2026.2695671) | Figs. 1 and 2: models of composites, as hexagons |
| Foldnes | 2026-09-15 | [10.1080/10705511.2026.2714956](https://doi.org/10.1080/10705511.2026.2714956) | Fig. 1: two-occasion factor model, shortened |
| Leonhardt | 2026-08-26 | [10.1080/10705511.2026.2702099](https://doi.org/10.1080/10705511.2026.2702099) | Fig. 1: three latent state-trait models |
| Sen | 2026-08-06 | [10.1080/10705511.2026.2699919](https://doi.org/10.1080/10705511.2026.2699919) | None |
| Amorim | 2026-08-06 | [10.1080/10705511.2026.2691171](https://doi.org/10.1080/10705511.2026.2691171) | Figs. 1, 2, and 8: causal mediation with latent variables |
| Chen | 2026-07-20 | [10.1080/10705511.2026.2687124](https://doi.org/10.1080/10705511.2026.2687124) | Fig. 1: dynamic model in three parts; Fig. 2: windows of a time series |
| Whittaker | 2026-07-17 | [10.1080/10705511.2026.2686107](https://doi.org/10.1080/10705511.2026.2686107) | Figs. 1 to 6: six factor models that differ by a few paths |
| McNeish (2026a) | 2026-07-17 | [10.1080/10705511.2026.2677598](https://doi.org/10.1080/10705511.2026.2677598) | Figs. 1 to 4: dynamic models in three parts |
| Li and Jia | 2026-07-17 | [10.1080/10705511.2026.2679039](https://doi.org/10.1080/10705511.2026.2679039) | Fig. 1: two-level mediation |
| Lai | 2026-06-17 | [10.1080/10705511.2026.2654057](https://doi.org/10.1080/10705511.2026.2654057) | Figs. 2 to 5: competing path models; Fig. 1: a function from one set to another |
| Zhang | 2026-05-27 | [10.1080/10705511.2026.2662919](https://doi.org/10.1080/10705511.2026.2662919) | Fig. 1: factor model with regularized loadings; Fig. 2: hierarchy of choices |
| Marcoulides | 2026-05-15 | [10.1080/10705511.2026.2655840](https://doi.org/10.1080/10705511.2026.2655840) | Fig. 1: flowchart; Fig. 2: nested zones; Fig. 3: model with a phantom variable |
| Perez Alonso | 2026-05-13 | [10.1080/10705511.2026.2617170](https://doi.org/10.1080/10705511.2026.2617170) | Figs. 1 and 2: model, and its paths in four clusters; Fig. 3: steps of an analysis |
| Lohmann (2026a) | 2026-04-30 | [10.1080/10705511.2026.2642783](https://doi.org/10.1080/10705511.2026.2642783) | Figs. 1 and 2: two-level factor models in nested boxes |
| Wang | 2026-04-03 | [10.1080/10705511.2026.2640014](https://doi.org/10.1080/10705511.2026.2640014) | Figs. 1 and 5: mediation with states and timelines |
| Konold | 2026-04-03 | [10.1080/10705511.2026.2640590](https://doi.org/10.1080/10705511.2026.2640590) | Figs. 1 to 3: manifest and latent models, single-level and two-level |
| Lohmann (2026b) | 2026-03-25 | [10.1080/10705511.2026.2634257](https://doi.org/10.1080/10705511.2026.2634257) | Figs. 1 and 3: factor model and random-intercept model |
| E. Kim | 2026-03-19 | [10.1080/10705511.2026.2629849](https://doi.org/10.1080/10705511.2026.2629849) | Fig. 1: growth model |
| Cheah | 2026-03-19 | [10.1080/10705511.2026.2633754](https://doi.org/10.1080/10705511.2026.2633754) | Fig. 3: SmartPLS model with estimates |
| Mingchi | 2026-03-05 | [10.1080/10705511.2025.2610828](https://doi.org/10.1080/10705511.2025.2610828) | Figs. 1 and 2: latent class models, with labels for the steps |
| Keintzel | 2026-01-29 | [10.1080/10705511.2025.2598602](https://doi.org/10.1080/10705511.2025.2598602) | Fig. 1: trial sequence; Fig. 2: model built up in four steps; Fig. 4: part of the model as the key to a bar chart |
| Sukpan | 2026-01-26 | [10.1080/10705511.2025.2592831](https://doi.org/10.1080/10705511.2025.2592831) | Fig. 1: panel models; Figs. 2 and 3: decision flowcharts |
| Piras | 2026-01-26 | [10.1080/10705511.2025.2600630](https://doi.org/10.1080/10705511.2025.2600630) | Figs. 1 and 2: cross-classified latent class models, with added paths in red |
| Park | 2026-01-26 | [10.1080/10705511.2025.2604033](https://doi.org/10.1080/10705511.2025.2604033) | Figs. 1 to 3: recursive and reciprocal mediation models with their effects |
| Ketzer | 2026-01-26 | [10.1080/10705511.2025.2592071](https://doi.org/10.1080/10705511.2025.2592071) | Figs. 1 to 6: one multilevel model in several notations |
| Rafiee | 2026-01-05 | [10.1080/10705511.2025.2597293](https://doi.org/10.1080/10705511.2025.2597293) | Figs. 1 and 2: two growth processes, mirrored |
| Lim | 2026-01-05 | [10.1080/10705511.2025.2594605](https://doi.org/10.1080/10705511.2025.2594605) | Fig. 3: factor models joined to distributions; Figs. 2, 4, and 6: processes |
| McNeish (2026b) | 2025-11-25 | [10.1080/10705511.2025.2584216](https://doi.org/10.1080/10705511.2025.2584216) | Fig. 1: dynamic model in three parts |
| Browne | 2025-11-25 | [10.1080/10705511.2025.2569468](https://doi.org/10.1080/10705511.2025.2569468) | Fig. 1: decision tree |
| Sim | 2025-11-13 | [10.1080/10705511.2025.2576699](https://doi.org/10.1080/10705511.2025.2576699) | Figs. 1 to 3: conceptual and statistical diagrams of moderation |
| Raykov | 2025-10-21 | [10.1080/10705511.2025.2571741](https://doi.org/10.1080/10705511.2025.2571741) | Figs. 1 and 2: factor models with outcomes |
| Depaoli (2026b) | 2025-10-21 | [10.1080/10705511.2025.2563187](https://doi.org/10.1080/10705511.2025.2563187) | Fig. 1: growth mixture model; Fig. 5: decision tree |
| Depaoli (2026a) | 2025-10-21 | [10.1080/10705511.2025.2566135](https://doi.org/10.1080/10705511.2025.2566135) | Fig. 1: growth mixture model |
| J. Kim | 2025-08-04 | [10.1080/10705511.2025.2526035](https://doi.org/10.1080/10705511.2025.2526035) | Figs. 1 to 4: two-level mediation models |
| Silva Díaz | 2025-07-21 | [10.1080/10705511.2025.2526028](https://doi.org/10.1080/10705511.2025.2526028) | Figs. 1, 4, and 5: models with covariate effects fixed and freed |
| Lee | 2025-04-11 | [10.1080/10705511.2025.2478587](https://doi.org/10.1080/10705511.2025.2478587) | Fig. 1: event-history mediation, shortened |

## Round 6: *Journal of Personality and Social Psychology*, Attitudes and Social Cognition (2026-12-28, draft)

### Sample and its limits

38 articles chosen by the maintainer, all from one section of the journal (DOIs that begin with 10.1037/pspa), in issues from January to December 2026. 25 have a diagram worth noting. The rest have plots of data or pictures of stimuli. Pages with a figure caption were found by a text search and viewed small, and the main diagrams were viewed larger. Counts were made once, by eye.

This is experimental social psychology, with several studies in each article, so the diagrams differ from those of other rounds: small mediation models, drawn again for each study, and pictures of procedures. Latent variables are rare (one article, Axt).

"Tried" means built with invented values in the development version (a155ed2, with another session's uncommitted changes to arrowheads). The weaknesses are judgments.

### What the figures are for, and how to do it better

| Purpose | Articles | Weakness of the usual drawing | Better, and what ggdiagram needs |
|---|---|---|---|
| **27. Indirect effects** | 14 with estimates: Choi, Mayiwar, Reich, Olivett, Speer, Wang, Lisnek, Raveendhran, Kim, Teas, Kundro, Catapano, Yin, Onyeador | The indirect effect is the point of the figure, but it is not an arrow, so it has no place. Seven leave it out of the figure. Six put it in text or a table near the diagram, where the reader has to match it to a chain of arrows (Lisnek's tables have up to four rows for each diagram). One puts it on the direct arrow (Speer) | Beside its mediator, in the color of its chain. In parallel mediation each indirect effect goes through one mediator, so the place is clear. Mayiwar does this with one mediator. Tried by hand: works (below). **`ob_path_diagram()` leaves out effects defined with `:=`** (documented), so the user has to take them from lavaan and place them. In serial mediation, an effect goes through several mediators, so it needs another place (not tried) |
| **28. The same model in several studies, or for several outcomes** | 7: Choi, Olivett, Wang, Lisnek, Raveendhran, Kundro, Yin | The same boxes are drawn up to six times in a figure (Raveendhran), or in one figure for each study (Kundro, four), and only the numbers change. To compare studies, the reader has to remember numbers from page to page | One diagram with a number for each study on each path. **`ob_path_diagram()` does this now** for one lavaan model with `group = "study"`: `groups = "combined"`. Tried: works. Not covered: separate fits, and a different outcome in each. The list of models on the roadmap ("How models differ") could take both. Choi also gives a forest plot of the indirect effects over all studies, which is better than any diagram for that comparison |
| **29. What participants did** (procedures) | 5: Mayiwar, Speer, Atir, Tracy, Schöne | Atir's timelines slope down the page, so the text of a condition is far from its name, and it is hard to see which steps are shared. Icons repeat what the words say. Mayiwar's flowcharts split and join again at random assignment, and are clear | Time from left to right, a row for each condition, steps for everyone as tall as all of the rows, and braces for sessions. Tried by hand: works (below). `ob_graph()` draws Mayiwar's with no positions given. An example, not a function |
| **30. An experiment with three conditions** (two indicator variables) | 2: Lisnek, Yin | Two causes, two mediators, and all of the direct paths: eight paths, many crossing, with sloped labels on them. Lisnek draws it twice for each outcome, to change the reference group | One panel for each comparison, in the same places. The paths from the mediators to the outcome are the same in both, and the note should say so. Close to "One panel for each outcome" on the roadmap. Tried: two calls of `ob_path_diagram()` and `nudge()`. The usual drawing showed a problem (below) |
| **31. Means on one scale, with what they are** | 2: Kardas (nine figures), Rodriguez-Mincey | Little. Kardas puts the means of self and partner on one number line, with names beside the points and braces over each person. Rodriguez-Mincey uses numbers and a key for 18 targets | Kardas's figures do in one line what bars would do in six. Tried: works by hand, and `ob_brace()` can be added to a ggplot2 plot. An example for `data-plots.qmd` |

What came back from other rounds:

- **An effect that depends on something else (16):** Kim, Catapano, Goksel, Yin, Waldfogel, and Contractor. Kim and Catapano give the effect at each value of the moderator, as text beside the arrow. This supports "A model at chosen values of a moderator" on the roadmap.
- **Dashes (2 and 17):** Kundro dashes paths that have three stars, and neither the note nor the text says what dashes mean. Yin dashes paths that are not significant. The same mark has two meanings in two articles of one journal, which supports labels over codes.
- **Strength shown by fading (17):** Axt fades the weak paths and their numbers, so the smallest estimates are the hardest to read. In ggdiagram, labels of light lines were made readable on 2026-12-26.
- **Total and direct effects on one arrow (c and c′):** Mayiwar, Olivett, Lisnek, Teas, Choi, Wang, and Yin. The total effect belongs to a model without the mediators, so its number on this arrow has to be explained. It could go with the indirect effects (27).
- **A direct path under the row, with square corners (4):** Reich and Teas, for serial mediation. `ob_path_diagram()` raises the mediators instead.
- **Lists in boxes (14):** Tracy (measures at each wave) and Wang.

Seen once: paths of two speakers through a plane, with an area for novelty (Speer); a map of ideas on two axes (Lim).

### Order suggested

1. **Indirect effects (27).** New, and the most common diagram of this round. It may be small work, since lavaan has the numbers.
2. **An example of a procedure (29).** No code in the package. It goes with the trial sequence and study selection examples that are planned.
3. **Separate studies and outcomes (28), and one panel for each comparison (30).** Add to the two items on the roadmap, rather than making new ones.

These, an example for idea 31, and the problem below (backlog) were added to `dev/priorities.md` on 2026-12-28.

### Cautions

- **Idea 27:** products are easy to match to a mediator only when each goes through one. A defined parameter can be anything (a total, a difference, a ratio), so ggdiagram cannot always tell where it belongs. Color alone should not carry the match.
- **Idea 28:** several numbers on each path crowd it after two or three studies.
- **Mediation:** a clear drawing can make a weak causal claim look stronger than it is. That is about the design of the study, not the diagram, but examples in the documentation should use a design that supports the arrows.

### To reproduce ideas 27, 29, and 30

``` r
# Ideas 27 and 28: indirect effects beside their mediators, two studies
box <- redefault(ob_rectangle, width = 3.6, height = 1.1, fill = "white")
hue <- c("#A41E35", "#2B6C8A")
two <- function(first, second, color = "black") {
  ob_label(paste0(first, "<br>", second), color = color)
}
cause <- box(ob_point(0, 0), label = "Mindset")
effect <- box(ob_point(11, 0), label = "Behavior")
via <- box(
  ob_point(5.5, c(2.6, -2.6)),
  label = c("Time as limited", "Time as expandable"),
  color = hue
)
ggdiagram(font_size = 11) +
  cause + effect + via +
  connect(cause, via, color = hue, resect = 2, label_sloped = FALSE,
    label = two(c(".40", "−.20"), c(".30", "−.25"), hue)) +
  connect(via, effect, color = hue, resect = 2, label_sloped = FALSE,
    label = two(c("−.30", ".15"), c("−.20", ".20"), hue)) +
  connect(cause, effect, resect = 2, label = two("−.35", "−.20")) +
  ob_label(
    c(
      "Indirect effect<br>Study 1: −.12 [−.18, −.06]<br>Study 2: −.06 [−.11, −.01]",
      "Indirect effect<br>Study 1: −.03 [−.07, .01]<br>Study 2: −.05 [−.09, −.01]"
    ),
    center = ob_point(5.5, c(4.3, -4.3)),
    color = hue,
    size = 10
  )

# Idea 29: a procedure. Steps for everyone are as tall as all of the rows
everyone <- redefault(ob_rectangle, width = 2.5, height = 3.4, fill = "#DEEFEC")
some <- redefault(ob_rectangle, width = 2.5, height = 1.2, fill = "white")
at <- c(0, 3.2, 6.4, 9.6, 14.4, 17.6)
row <- c(1.1, -1.1)
all <- everyone(
  ob_point(at[c(1, 4, 5, 6)], 0),
  label = c("Consent and<br>random<br>assignment", "Expectations", "Second<br>conversation", "Report")
)
first <- some(ob_point(at[2], row), label = c("Conversation", "Break"))
then <- some(ob_point(at[3], row), label = "Report")
ggdiagram(font_size = 10) +
  all + first + then +
  connect(all[1]@east + ob_point(0, row), first@west, resect = 1) +
  connect(first, then, resect = 1) +
  connect(then@east, all[2]@west + ob_point(0, row), resect = 1) +
  connect(all[2], all[3], label = "2 weeks", resect = 1) +
  connect(all[3], all[4], resect = 1) +
  ob_brace(
    ob_point(c(10.85, 18.85), -2.1),
    ob_point(c(-1.25, 13.15), -2.1),
    label = c("Session 1", "Session 2")
  )

# Idea 30: two conditions, with arrows through the mediators
ggdiagram(font_size = 11) +
  ob_path_diagram(
    "M1 ~ A + B
     M2 ~ A + B
     Y ~ M1 + M2 + A + B",
    residuals = "none"
  )
```

For idea 28, with a lavaan fit made with `group = "study"`: `ob_path_diagram(fit, groups = "combined", residuals = "none")`.

### Possible problem in ggdiagram found while testing

- [ ] With two predictors, two mediators, and all of the direct paths (the last code above), the direct paths pass through the corners of the mediators. `check_diagram()` reports it (`arrow_through_shape`, 2). `node_sep = 1` avoids it, so the default could move the mediators apart.

### Articles

The date is the issue, from Crossref.

| First author | Issue | DOI | Diagrams |
|---|---|---|---|
| Onyeador | 2026-12 | [10.1037/pspa0000498](https://doi.org/10.1037/pspa0000498) | Fig. 3: mediation with three mediators and two outcomes |
| Vrantsidis | 2026-11 | [10.1037/pspa0000495](https://doi.org/10.1037/pspa0000495) | Fig. 3: overview of the method |
| Raveendhran | 2026-11 | [10.1037/pspa0000494](https://doi.org/10.1037/pspa0000494) | Figs. 2 and 4 to 9: mediation, repeated for outcomes and samples |
| Waldfogel | 2026-11 | [10.1037/pspa0000492](https://doi.org/10.1037/pspa0000492) | Fig. 1: conceptual model with a moderator |
| Yin | 2026-10 | [10.1037/pspa0000493](https://doi.org/10.1037/pspa0000493) | Figs. 1, 3 to 6, and 8: serial, parallel, and moderated mediation |
| Rodriguez-Mincey | 2026-09 | [10.1037/pspa0000488](https://doi.org/10.1037/pspa0000488) | Figs. 1 and 5: people placed on a scale of moral concern |
| Atir | 2026-09 | [10.1037/pspa0000483](https://doi.org/10.1037/pspa0000483) | Figs. 1, 4, and 7: procedures as sloped timelines |
| Kim | 2026-08 | [10.1037/pspa0000490](https://doi.org/10.1037/pspa0000490) | Fig. 1: serial and moderated mediation |
| Teas | 2026-08 | [10.1037/pspa0000489](https://doi.org/10.1037/pspa0000489) | Figs. 2, 5, 7, and 12: mediation |
| Choi | 2026-08 | [10.1037/pspa0000487](https://doi.org/10.1037/pspa0000487) | Figs. 1 to 3: parallel mediation in several studies; Fig. 5: forest plot of indirect effects |
| Tracy | 2026-07 | [10.1037/pspa0000486](https://doi.org/10.1037/pspa0000486) | Fig. 5: measures at each wave |
| Speer | 2026-07 | [10.1037/pspa0000484](https://doi.org/10.1037/pspa0000484) | Fig. 1: paths in a plane; Figs. 2 and 3: procedure; Fig. 9: mediation |
| Lim | 2026-06 | [10.1037/pspa0000485](https://doi.org/10.1037/pspa0000485) | Fig. 7: ideas placed on two axes |
| Axt | 2026-06 | [10.1037/pspa0000480](https://doi.org/10.1037/pspa0000480) | Fig. 3: structural equation model with intervals |
| Goksel | 2026-06 | [10.1037/pspa0000477](https://doi.org/10.1037/pspa0000477) | Fig. 8: conceptual moderated mediation |
| Contractor | 2026-05 | [10.1037/pspa0000476](https://doi.org/10.1037/pspa0000476) | Fig. 1: conceptual model with moderators; Fig. 2: decisions in the studies |
| Olivett | 2026-05 | [10.1037/pspa0000461](https://doi.org/10.1037/pspa0000461) | Figs. 1 and 2: mediation in two studies |
| Catapano | 2026-04 | [10.1037/pspa0000473](https://doi.org/10.1037/pspa0000473) | Fig. 5: moderated mediation with conditional effects |
| Kundro | 2026-04 | [10.1037/pspa0000457](https://doi.org/10.1037/pspa0000457) | Figs. 2 to 5: one mediation model in four studies |
| Wang | 2026-04 | [10.1037/pspa0000452](https://doi.org/10.1037/pspa0000452) | Fig. 1: framework; Fig. 3: mediation for two outcomes; Fig. 9: panel model |
| Schöne | 2026-03 | [10.1037/pspa0000458](https://doi.org/10.1037/pspa0000458) | Figs. 1, 3, and 6: procedures with icons |
| Reich | 2026-03 | [10.1037/pspa0000450](https://doi.org/10.1037/pspa0000450) | Fig. 1: serial mediation |
| Kardas | 2026-02 | [10.1037/pspa0000469](https://doi.org/10.1037/pspa0000469) | Figs. 1 to 3 and 5 to 10: means on a number line |
| Mayiwar | 2026-01 | [10.1037/pspa0000444](https://doi.org/10.1037/pspa0000444) | Figs. 1 and 3: procedures as flowcharts; Fig. 6: mediation |
| Lisnek | 2026-01 | [10.1037/pspa0000440](https://doi.org/10.1037/pspa0000440) | Figs. 1, 3, 5, 7, 9, 12, and 13: parallel mediation with tables of indirect effects |

---

Drafted with AI assistance (Claude Opus 5.6, Anthropic). Reviewed and edited by [name and title, after review], CEHD, Temple University.
