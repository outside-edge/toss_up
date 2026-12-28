### Toss-up: The Impact of Winning the Toss on The Probability of Winning

We analyze data from 44,224 cricket matches. In the 41,060 matches we analyze, the team that wins the toss wins the match 2.75 percentage points more often than the team that loses the toss (95% confidence interval 1.87 to 3.63 points).

#### Data

* **Match Level Data**: We got our data from [espncricinfo.com](http://espncricinfo.com). We went about downloading and parsing the data a couple of different ways. Gaurav just [scraped and parsed](https://github.com/outside-edge/get_cricket_data) the HTML pages. Derek, clearly the sharper of the two, realized that espncricinfo also provides a nice json API and developed [a python module](https://github.com/outside-edge/python-espncricinfo).  
Aware of the duplication of work, in this repository, we only provide scripts and data that aren't available elsewhere (except for the final dataset we use). These include, a script to [download match ids](scripts/01a_download_match_data.py), [match ids by match type (json)](data/json/), a script for [making the requests and parsing the requests](scripts/02_parse_cric.py) using the json data, and the [match data](data/final_output.csv). However, the final dataset we use is the same as posted on Gaurav's [repository](https://github.com/outside-edge/get_cricket_data).

* **Rankings Data**: [parse_rankings](scripts/03_parse_rankings.py) gets monthly rankings for ODIs from 1981-2013 and for tests from 1952-2013. ICC changed its site in 2014 so that it only shows the most recent rankings. The script outputs [odi rankings](data/rankings_odi.csv) and [test rankings](data/rankings_test.csv).

#### Analysis, Write-up, And Figures

We began by [merging the ranking and the match data](scripts/04_merge_ranking_grounds_data.R). We next [analyzed the data](scripts/05_cricket.R). The script produces [these figures](figs/). The tex and pdf files for the final write-up can be found [here](write_up/).

Run the analysis from the repository root with base R. It uses the archived CSV files. The historical Python collection scripts are unnecessary for replication.

~~~sh
Rscript --vanilla scripts/05_cricket.R
Rscript --vanilla tests/matches.R
(cd write_up && latexmk -pdf -halt-on-error cricket.tex)
~~~

[Results](results/gaps.csv) include the group estimates, differences, standard errors, two-sided normal tests and bootstrap intervals. Each bootstrap draw resamples whole matches within each group. Difference subtracts the second group from the first in each panel. In the sample rows, `Unmarked` excludes matches flagged as women's or youth matches. `Both` also requires a documented result. The `unmarked_revision` rows use this latter sample. D/L means that the result names the Duckworth–Lewis method. A revised target alone does not establish which method was used.

The [home toss counts](results/home.csv) use the country of the ground. The [umpiring periods](results/umpires.csv) use the designated home team in Tests. [Margins of victory](results/margins.csv) condition on winning and on how the margin was reported.

#### Authors

Gaurav Sood and Derek Willis

#### License

Scripts, figures, and writing are released under [CC BY 2.0](https://creativecommons.org/licenses/by/2.0/).
