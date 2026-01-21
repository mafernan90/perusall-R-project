# Perusall Writing Analysis Dashboard

A Shiny web application for analyzing student writing complexity and progression over time using Perusall annotation data. This tool automatically anonymizes student information while providing comprehensive readability metrics, statistical analysis, and interactive visualizations.

## Overview

This application analyzes student writing from Perusall CSV exports to track writing complexity progression over time. It calculates Flesch-Kincaid grade level, reading ease scores, and other readability metrics while maintaining student privacy through automatic anonymization.

## Key Features

### Privacy Protection
- **Automatic Anonymization**: All student names and IDs are automatically anonymized upon upload
- **Anonymous IDs**: Students are assigned pseudonymous identifiers (e.g., Student_001, Student_002)
- **User Exclusion**: Ability to exclude specific users (e.g., instructors, TAs) from analysis
- **Privacy-Safe Exports**: All downloads maintain anonymization

### Analysis Capabilities
- **Readability Metrics**:
  - Flesch-Kincaid Grade Level
  - Flesch Reading Ease Score
  - Average Word Length
  - Average Sentence Length

- **Statistical Tests**:
  - Linear regression analysis of writing complexity over time
  - Paired t-tests comparing early vs. late assignments
  - Correlation analysis between metrics
  - Cohen's d effect size calculations

- **Visualizations**:
  - Writing complexity trends over time
  - Grade level and reading ease distributions
  - Individual student progress trajectories
  - Student comparison charts
  - Assignment-level breakdowns

### Interactive Features
- Filter by course/document, assignment, and student
- Real-time exclusion of specific users
- Multiple CSV file support with combination option
- Downloadable anonymized datasets
- HTML report generation

## Installation

### Prerequisites

Ensure you have R (version 4.0.0 or higher) and the following packages installed:

```r
install.packages(c(
  "shiny",
  "shinydashboard",
  "tidyverse",
  "DT",
  "plotly",
  "lubridate",
  "digest"
))
```

### Setup

1. Clone the repository:
```bash
git clone https://github.com/yourusername/perusall-R-project.git
cd perusall-R-project
```

2. Open R or RStudio and set the working directory to the project folder.

3. Run the application:
```r
shiny::runApp("app.R")
```

## Usage

### 1. Upload Data

1. Navigate to the **Upload Data** tab
2. Click **Choose CSV File(s)** and select one or more Perusall CSV exports
3. Check **Combine multiple files** if you want to analyze multiple exports together
4. Data is automatically anonymized upon upload

### 2. Exclude Non-Student Users

If your dataset includes instructors or TAs:

1. Go to the **Student Analysis** tab
2. Expand the **User Activity Summary** table
3. Sort by `total_annotations` to identify users with unusually high post counts
4. Note the Anonymous IDs of users to exclude
5. In the sidebar, enter these IDs in the **Exclude Users** text area (one per line)
6. Click **Clear Exclusions** to reset if needed

### 3. Explore Analysis

#### Course Overview Tab
- View aggregate statistics (total annotations, average grade level, student count)
- Analyze writing complexity trends over time
- Examine grade level and reading ease distributions
- Review annotation counts by assignment

#### Student Analysis Tab
- View user activity summary table
- Track individual student progress over time
- Compare students by grade level and word count
- Browse detailed annotation data

#### Statistical Tests Tab
- Review linear regression results for grade level trends
- Compare early vs. late assignment performance with paired t-tests
- Analyze correlations between word count, grade level, and reading ease

### 4. Export Results

- **Download Anonymized Data**: Export filtered dataset as CSV
- **Download Analysis Report**: Generate HTML summary report

## Data Format

### Required CSV Columns

The application expects Perusall CSV exports with the following columns:

- `Student.ID`: Student identifier
- `First.name`: Student first name (will be removed)
- `Last.name`: Student last name (will be removed)
- `Document`: Course or document name
- `Comment.text`: Annotation text content
- `Word.count`: Number of words in annotation
- `Created`: Timestamp of annotation creation
- `Score`: Annotation score (if applicable)

### Optional Columns
- `Last.edited`: Timestamp of last edit

## Readability Metrics

### Flesch-Kincaid Grade Level
Indicates the U.S. school grade level required to understand the text. Higher values indicate more complex writing.

**Formula**: 0.39 × (words/sentences) + 11.8 × (syllables/words) - 15.59

### Flesch Reading Ease
Scores range from 0-100, with higher scores indicating easier readability:
- 90-100: Very easy (5th grade)
- 60-70: Standard (8th-9th grade)
- 0-30: Very difficult (college graduate)

**Formula**: 206.835 - 1.015 × (words/sentences) - 84.6 × (syllables/words)

## Technical Details

### Architecture
- **Framework**: Shiny (R web application framework)
- **UI**: shinydashboard for responsive layout
- **Visualization**: plotly and ggplot2 for interactive charts
- **Data Processing**: tidyverse for data manipulation

### Performance Considerations
- Readability calculations are performed with progress indicators
- Large datasets (>1000 annotations) may take 30-60 seconds to process
- Interactive plots use plotly for better performance with large datasets

### Anonymization Process
1. Upon CSV upload, unique Student IDs are mapped to anonymous identifiers
2. First names, last names, and original IDs are removed
3. Anonymous IDs are used throughout the application
4. The mapping is session-specific and not persisted

## Privacy and Ethics

### Data Protection
- **No Data Persistence**: Uploaded data exists only in the R session memory
- **Session Isolation**: Each user session is independent
- **Local Processing**: All analysis occurs locally; no data is transmitted externally
- **Anonymization**: Automatic removal of all personally identifiable information

### Recommended Practices
1. Use this tool in compliance with your institution's IRB and data privacy policies
2. Obtain appropriate consent for analyzing student writing
3. Store any exported anonymized data securely
4. Do not attempt to re-identify students from anonymized data
5. Use findings to improve pedagogy, not for punitive purposes

## Statistical Interpretation

### Linear Regression
Tests whether writing complexity significantly changes over time. Look for:
- **p-value < 0.05**: Statistically significant trend
- **Positive coefficient**: Increasing complexity over time
- **R-squared**: Proportion of variance explained by time

### T-Test
Compares early vs. late writing samples. Consider:
- **p-value < 0.05**: Significant difference between periods
- **Cohen's d**: Effect size (0.2=small, 0.5=medium, 0.8=large)
- **Mean difference**: Practical significance

### Correlation Analysis
Examines relationships between metrics:
- **r > 0.5**: Strong positive correlation
- **r < -0.5**: Strong negative correlation
- **p-value < 0.05**: Statistically significant relationship

## Troubleshooting

### Common Issues

**"Error: object not found"**
- Ensure all required packages are installed
- Check that CSV columns match expected format

**"Readability metrics showing as NA"**
- Occurs when annotations are too short (<10 characters)
- Short annotations are excluded from readability calculations

**"Dashboard loads slowly"**
- Large datasets require processing time
- Consider filtering to specific assignments or date ranges

**"Cannot push to repository"**
- Ensure you have write permissions to the repository
- Check that git remote is properly configured

## Contributing

Contributions are welcome! Please follow these guidelines:

1. Fork the repository
2. Create a feature branch (`git checkout -b feature/improvement`)
3. Make your changes and test thoroughly
4. Commit with descriptive messages
5. Push to your fork and submit a pull request

## License

This project is licensed under the MIT License - see the [LICENSE](LICENSE) file for details.

## Acknowledgments

- Built with [Shiny](https://shiny.rstudio.com/) by RStudio
- Readability calculations based on Flesch-Kincaid formulas
- Designed for analyzing [Perusall](https://www.perusall.com/) collaborative annotation data

## Citation

If you use this tool in your research, please cite:

```
Perusall Writing Analysis Dashboard
URL: https://github.com/yourusername/perusall-R-project
```

## Contact

For questions, suggestions, or bug reports, please open an issue on GitHub.

## Version History

- **v1.0.0** (2024): Initial release
  - Automatic anonymization
  - Readability metrics calculation
  - Statistical analysis suite
  - Interactive visualizations
  - User exclusion functionality

---

**Note**: This tool is designed for educational research and pedagogical improvement. Always use in accordance with your institution's data privacy policies and ethical guidelines.
