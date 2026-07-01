# R Code Testing Tool – Step-by-Step Functional Overview

This project aims to develop an R-based tool that automatically evaluates student-submitted R code by checking its correctness, performance, and quality. The tool is designed to be used through an interactive Shiny dashboard and can be packaged as an R package for reusability.

Authors: Kacper Geisshirt, Shagufta Shaheen
## 1. Task Creation by the Instructor

The process begins with the instructor creating coding problems for students. For each task, the instructor defines:

- A clear problem description
- The expected function name students should implement
- A set of test cases, including input and expected output
- Optional constraints, such as avoiding certain functions or requiring specific techniques

These details are stored in a structured format (e.g., JSON or CSV), which the tool reads to validate the students' solutions.

## 2. Code Submission by the Student

Students interact with the tool via a Shiny dashboard where they can either paste their R code into a text box or upload a script file. The tool then extracts the submitted code and links it to the appropriate problem based on the function name and problem ID.

## 3. Test Case Evaluation

Once the code is submitted, the tool runs the student’s function against all the predefined test cases. For each case, it compares the actual output with the expected result. This determines:

- Which test cases passed or failed
- The correctness score (e.g., 3 out of 5 test cases passed equals 60%)
- Specific inputs that caused errors or failed tests

This forms the foundation of the scoring system.

## 4. Static Code Analysis and Feedback

Beyond correctness, the tool analyzes the structure and quality of the submitted code. It performs static code analysis to identify:

- Syntax or style issues
- Inefficient use of loops or poor practices
- Missing error handling or edge case coverage
- Use of discouraged functions or incorrect patterns

Based on this analysis, the tool provides human-readable hints or warnings, such as: “Consider using vectorized functions instead of loops” or “Your code doesn’t handle negative inputs.”

## 5. Performance Profiling

The tool also evaluates how efficient the student’s code is in terms of time and memory usage. It runs performance tests to check:

- Execution time
- Memory consumption
- Repeated execution behavior (for scalable tasks)

Students can then receive feedback such as: “Your code works correctly but takes longer than expected” or “Try optimizing your function to reduce memory use.”

## 6. Dashboard Output and Student Feedback

The Shiny dashboard provides a clean and interactive summary of the results for each student. The feedback includes:

- A list of passed and failed test cases
- A total score
- Specific suggestions for improvement
- Code quality insights
- Optional performance metrics

The interface is designed to be student-friendly and informative, helping students learn from their mistakes.

