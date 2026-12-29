# Second Opinion

**Avery Xie · UC Berkeley STAT 133 · Project 6 · Fall 2026**

[Read the full report](https://averyxie-225.github.io/ai-agent-evaluation/project.html) · [View the Quarto source](project.qmd)

How much of an AI agent’s data analysis can you trust? I compared a coding agent’s answers with my own R analysis of California zero-emission vehicle sales, traced a reported figure back to the tool calls, and tested the code. I also compared two approaches to cleaning California election data.

## What changed with one extra instruction?

Both runs returned the correct vehicle counts. When asked to check what each row represented first, the agent made 35 tool calls instead of 25. It also reported a market share of 17.4% using an additional source. That estimate needs a separate check because the original workbook lacked the total sales denominator. With one run per prompt, the comparison cannot establish that the instruction caused the change.

## Explore the project

GitHub’s file viewer shows HTML source. **[Open the formatted report](https://averyxie-225.github.io/ai-agent-evaluation/project.html)** to read all seven sections and expand the code.

| Folder | Contents |
| --- | --- |
| [project-4](project-4/) | Setup script for the election comparison in Part 6 |
| [run-1](run-1/) | Original prompt, agent code, token usage and ZEV workbook |
| [run-2](run-2/) | Revised prompt, agent code, token usage and the same workbook |
| [run-3](run-3/) | Election data cleaning script and transcript. No token CSV was present in this run. |

Each conversation.json is a public extract in export order. It keeps user prompts, assistant replies and tool names. It omits session details, environment messages, tool arguments and raw outputs. Run 2 uses relative paths in place of machine-specific paths. The first two scripts record exploratory steps, including errors. They are not required to render the report.

## Rebuild the report

Download the repository and work from its root. Install Quarto and R with tidyverse, readxl and testthat. The first command needs internet access. It downloads two election files, rebuilds the two cleaned CSVs and leaves existing inputs in place.

```sh
Rscript project-4/prepare-data.R
quarto render project.qmd --output rebuilt.html
```

The setup script restores the two files in project-4, the precinct CSV in run-3/data and the agent’s output in run-3/data/clean. The original HTML can also be read offline without running any code.

## Sources

- California Energy Commission (2026), [California Energy Commission Zero Emission Vehicle and Infrastructure Statistics](https://www.energy.ca.gov/data-reports/energy-almanac/zero-emission-vehicle-and-infrastructure-statistics-collection/new-zev). New ZEV Sales, July 17, 2026 release, covering records through June 30. Included with [source credit](https://www.energy.ca.gov/conditions-of-use).
- [Statewide Database](https://statewidedatabase.org/d20/g24.html), 2024 California general election, statewide Statement of Vote by SR precinct.
- [California Secretary of State](https://www.sos.ca.gov/elections/prior-elections/statewide-election-results/general-election-nov-5-2024/statement-vote), United States Representative in Congress by district.
