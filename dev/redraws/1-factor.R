# After Breit et al. (2024, Fig. 1): a general factor and 11 broad abilities.
# Question: which abilities make up general intelligence?
abilities <- c("Auditory Processing", "Comprehension\u2013Knowledge", "Fluid Reasoning",
  "Learning Efficiency", "Processing Speed", "Quantitative Knowledge",
  "Reaction Speed", "Reading and Writing", "Retrieval Fluency",
  "Visual Processing", "Working Memory")
g <- ob_circle(ob_point(0, 0), radius = 1.5, label = "General<br>Intelligence", fill = "white")
broad <- ob_ellipse(ob_point(8, seq(5, -5)), a = 2.3, b = 0.42, label = abilities, fill = "white")
figure <- ggdiagram(font_size = 11) + g + broad +
  connect(g, broad@point_at(180), resect = 1.5)
size <- c(6.5, 5.5)
