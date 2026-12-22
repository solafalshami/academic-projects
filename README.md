# Academic projects · Solaf Al-Shami

I study Computer Science with a focus on Artificial Intelligence at Asia Pacific University. This collection covers six university projects, including team assignments. My main interests are data quality, interactive systems and the decisions software makes from user input.

| Project | Stack | What to look for |
| --- | --- | --- |
| [Employee attrition](employee-attrition/) | R | Comparing classifiers when one outcome is rare |
| [LinguaHub](linguahub/) | C#, ASP.NET Core MVC, SQLite | Course enrolment, assessments and learner progress |
| [Mark’s Galactic Kitchen](galactic-kitchen/) | Python, Arcade | Order handling, service feedback and scoring |
| [Automotive Service Centre](automotive-service/) | Java, Swing | Scheduling, payments and role-specific workflows |
| [SmartMart](smartmart/) | x86 assembly, NASM | Inventory and checkout with integer arithmetic |
| [History Calculation](history-calculation/) | Python, Arcade | Predicting movement from recent keyboard input |

## Employee attrition

The project summary records 308 departures among 1,971 employees. A classifier that always predicts someone will stay would be right 84.37% of the time, yet miss every departure. That makes recall a useful measure here.

| Model | Accuracy | Recall for departures | Balanced accuracy |
| --- | ---: | ---: | ---: |
| Decision tree | 82.17% | 15.73% | 55.12% |
| Weighted logistic regression | 77.75% | 51.41% | 67.02% |

My part of this team project examined workplace experience, including job satisfaction and work-life balance. The figures above come from the team’s cross-validation summary. The original employee dataset is excluded, so rerunning the analysis requires a separate dataset.

## Mark’s Galactic Kitchen

In this team game, players prepare and serve orders across three planets. My focus was serving and scoring. Keeping service feedback separate from kitchen results helps the player identify which part of the order went wrong.

## Exploring the projects

Each folder has its own setup notes. The applications are independent local demonstrations. Use synthetic data for testing. The SmartMart source documents the AI-assisted port from the Windows project to Linux i386.
