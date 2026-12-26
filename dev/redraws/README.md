# Six published figures, redrawn

A test set for ggdiagram (2026-12-25, draft). Each figure is redrawn by the principles in `dev/PRINCIPLES.md`, to see what ggdiagram does well and what it lacks. Use the same six to judge later changes to the package.

- **All estimates and counts are invented.** Only the structure of each model comes from the article. For the originals, follow the links.
- **These are one judgment of what is better,** not tested with readers.
- To draw them all, run `Rscript dev/redraws/render.R` from the package folder. Add numbers to draw only some (e.g., `render.R 2 4`).
- `helpers.R` holds what the figures share. Most of it is the function `interval_path()`, which ggdiagram lacks.

## Notes that all of these need (DRAW-22, PATH-7)

In figures 2 to 5, estimates are standardized. **The pale band is as wide as the end of the 95% confidence interval farthest from zero, and the dark band is as wide as the end nearest zero.** A path without a dark band has an interval that holds zero. Red is positive, and blue is negative. Widths can be compared within a figure.

## 1. A general factor and 11 abilities

After Breit et al. (2024, Fig. 1), [10.1037/bul0000425](https://doi.org/10.1037/bul0000425)

![](1-factor.png)

- **Original:** codes for the abilities (`Gwm`), defined in a table, and thin gray arrows that meet the outer circles at a slant.
- **Changed:** full names, made possible by a column instead of a row. Each arrow ends at the middle of the near side.
- **ggdiagram:** easy (6 lines). One detail had to be asked for: `broad@point_at(180)`.

## 2. Two skills that predict reading, in two groups

After Cole et al. (2023, Fig. 1), [10.1037/edu0000806](https://doi.org/10.1037/edu0000806)

![](2-groups.png)

- **Original:** three numbers on each path (all, ADHD, and no ADHD), so a comparison of groups means picking the second and third number from each label.
- **Changed:** one diagram for each group, in the same layout (DRAW-20), and intervals on the two paths that the question is about.
- **Note needed:** the covariates (age, sex, and socioeconomic status) and the residuals are left out. Standardized estimates also differ between groups when their variances do, so a claim that two paths differ needs a test.
- **ggdiagram:** hard (about 50 lines for the drawing). `ob_path_diagram()` has every estimate, but it puts all the latent variables in one row:

![](2-groups-automatic.png)

There, one of the two effects is an arc above the covariance, and the other is a straight arrow. The two effects should look alike, because they are compared (DRAW-2, PATH-14). `direction = "right"` gives the same diagram, turned.

## 3. A panel model of three variables

After Price et al. (2025, Fig. 1), [10.1037/dev0002000](https://doi.org/10.1037/dev0002000)

![](3-panel.png)

- **Original:** 3 waves of 3 variables with random intercepts: about 40 paths, most of them gray, with labels among the crossings.
- **Changed:** one small diagram for each outcome, so that no paths cross. It works because the paths are held equal over time.
- **Note needed:** the random intercepts and all covariances are left out, and the paths are held equal. When they are not equal, this needs a row for each interval, which was not tried. A figure of the whole model may still be wanted in a supplement.
- **ggdiagram:** some work by hand. Arrows to a point are given their own places on the side of the outcome. When they all pointed at its middle, the bands overlapped at the arrowheads.

## 4. Two levels, with moderators

After Li et al. (2026, Fig. 3), [10.1037/apl0001431](https://doi.org/10.1037/apl0001431)

![](4-levels.png)

- **Original:** a dashed line divides the levels, dashed arrows mark nonsignificant paths, and the labels of the moderators are crowded.
- **Changed:** a band for each level. Moderators are above the paths, their labels are in a row, and their arrows pass under the paths that they cross.
- **Still not good:** there are eight intervals, and the bands of moderators compete with those of the main paths. Moderators also have a different meaning (the change in a path), so their widths should perhaps not be compared with the others. The design of figure 5 shows moderation better.
- **ggdiagram:** hard. The bands, the ends of the moderators' arrows, and the row of labels are all placed by hand.

## 5. A moderator of two paths

After Chu et al. (2026, Fig. 1), [10.1037/apl0001460](https://doi.org/10.1037/apl0001460)

![](5-moderation.png)

- **Original:** arrows that point at arrows, with plus and minus signs. The note has to explain what each combination of signs means.
- **Changed:** the same model at a low and a high value of the moderator (PATH-5). It shows what changes, in which direction, and by how much.
- **Note needed:** which values are "weak" and "strong" (e.g., 1 *SD* below and above the mean). The original states hypotheses, so it had no estimates to show.
- **ggdiagram:** some work by hand. It is one function, called twice.

## 6. Where records were lost

After Xi et al. (2026, Fig. 1), [10.1037/apl0001446](https://doi.org/10.1037/apl0001446)

![](6-selection.png)

- **Original:** boxes whose sizes say nothing about their counts (1,224 records and 37), and the reasons for exclusion in a list.
- **Changed:** bars to scale, with the losses between them. It adds to the PRISMA chart that journals ask for, and does not replace it.
- **ggdiagram:** easy (about 15 lines).

## What this says about priorities

Ordered by how much each would have helped here. These are judgments from six figures that were chosen for variety.

| Gap | Figures | On the roadmap? |
|---|---|---|
| **1. Intervals as the width of paths** | 2, 3, 4, 5 | Yes (idea 17), with the lessons below |
| **2. A layout for latent variables that predict others:** predictors in one column, outcomes in the next, and indicators on the outside | 2 | Added 2026-12-25. It is a common kind of model, and the automatic diagram did not suit it |
| **3. Arrows spread evenly along the side of a node,** when several point at it (DRAW-14, DRAW-15) | 3, 4 | For loadings, and as part of the intervals. `ob_path_diagram()` keeps the heads of other paths apart already |
| **4. A model at chosen values of a moderator** | 5, and better for 4 | Yes (idea 16) |
| **5. Bands for levels, stages, or waves** | 4 | Added 2026-12-25 (idea 18) |
| **6. One panel for each outcome** of a model with many paths | 3 | Added 2026-12-25. It may be a better answer to crowded panel models than a layout by wave |
| **7. The same places for arrows that point at arrows:** ends at the edge of the path, and labels in a row | 4 | No, because figure 5 is the better design |

### Lessons for the intervals (idea 17)

- **The label in the middle works,** with a white box that has rounded corners. It hides part of the band, but enough shows at both ends.
- **Two colors for sign work,** beside the minus sign on the label. In gray print they look the same, so there the minus sign carries it alone.
- **The bands should start at the edge of the first node and stop before the arrowhead.** With a gap at the start, they seem to float. Without one at the end, the head is lost in the dark band. This is an exception to the gap at both ends (DRAW-13).
- **Bands at one node need more room than arrows do.** They overlap where heads alone would not, so gap 3 comes first or at the same time.
- **Some paths matter more than others.** In figure 2, bands on the loadings would have hidden the answer. It should be easy to choose which paths have them.
- **`check_diagram()` reports each label on its own band** (`text_on_arrow`; 8 to 15 times in each of figures 2 to 5), which hides the real problems. It has to know that these belong together.

### Problem in ggdiagram found while testing

Added to `dev/priorities.md` (backlog) on 2026-12-25.

- [ ] `check_diagram()` misses a label whose white box covers part of the next label. It measures the text without its padding (`read_labels()` in `R/check_diagram.R`). Below, the last digit of `.89` is cut off, and no problem is reported. The same happens to the loadings of the model in figure 2 with `ob_path_diagram(fit, residuals = "none", groups = "combined")` at 6.5 by 4 inches, where the boxes also hide the arrowheads.

``` r
p <- ggdiagram(font_size = 10) +
  ob_label(c(".95 / .89", ".78 / .84"), center = ob_point(c(0, 1), 0), fill = "white") +
  ob_circle(ob_point(c(0, 8), 3), radius = 2)
check_diagram(p, width = 6.5, height = 4)
```

---

Drafted with AI assistance (Claude Opus 5.6, Anthropic). Reviewed and edited by [name and title, after review], CEHD, Temple University.
