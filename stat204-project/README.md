# STAT 204 Final Project

## Project Overview

This project extends the analysis of Card and Krueger (1994), Minimum Wages and Employment: A Case Study of the Fast-Food Industry in New Jersey and Pennsylvania. The original study examined the effects of New Jersey's minimum-wage increase on fast-food employment by comparing restaurants in New Jersey with restaurants in Pennsylvania before and after the policy change.

Our extension further investigates employment responses by examining changes in full-time employment share, managerial employment, and differences in employment responses between company-owned and franchised restaurants.

## Research Questions

1. Did fast-food restaurants more exposed to New Jersey's minimum-wage increase experience larger changes in their full-time employment share between the first and second interviews?

2. Did New Jersey's minimum-wage increase affect managerial employment at fast-food restaurants relative to Pennsylvania?

3. Did the minimum-wage increase produce different employment responses among company-owned and franchised fast-food restaurants?

## Data

The project uses the New Jersey–Pennsylvania fast-food restaurant dataset from Card and Krueger (1994), which contains 410 observations of fast-food restaurants across New Jersey and Pennsylvania. The data include information on restaurant ownership, location, employment levels, starting wages, working hours, and other restaurant characteristics collected during the first and second interviews.

## Methods

**OLS Regression**: Used to examine the relationship between exposure to the minimum-wage increase and changes in full-time employment share between the first and second interviews.

**Difference-in-Differences (DiD)**: Used to estimate the effect of New Jersey's minimum-wage increase on managerial employment relative to Pennsylvania, whether employment responses to the minimum-wage increase differed between company-owned and franchised restaurants.

## How to Run

To reproduce the analysis and generate the results, run `report.qmd` from the project root directory.
