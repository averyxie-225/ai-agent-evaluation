# Second Opinion

**Avery Xie · UC Berkeley STAT 133 · Project 6 · Fall 2026**

[Read the full report](https://averyxie-225.github.io/ai-agent-evaluation/project.html) · [View the Quarto source](project.qmd)

How much of an AI agent’s data analysis can you trust? I compared a coding agent’s answers with my own R analysis of California zero-emission vehicle sales, traced a reported figure back to the tool calls, and tested the code. I also compared two approaches to cleaning California election data.

## What changed with one extra instruction?

Both runs returned the correct vehicle counts. When asked to check what each row represented first, the agent made 35 tool calls instead of 25. It also reported a market share of 17.4% using an additional source. That estimate needs a separate check because the original workbook lacked the total sales denominator. With one run per prompt, the comparison cannot establish that the instruction caused the change.

## Reading the project

Open [project.html](project.html) in a browser to explore all seven sections and expand the R code. The HTML is self-contained. Re-rendering the Quarto source requires the original input files referenced in the code. Raw conversation logs, working directories and datasets are excluded from this public copy.
