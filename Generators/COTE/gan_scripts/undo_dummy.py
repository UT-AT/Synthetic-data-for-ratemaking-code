# -*- coding: utf-8 -*-
# =============================================================================
# File    : gan_scripts/undo_dummy.py
# Group   : 02 Generators | COTE_MC_WGAN_GP (multi-categorical WGAN-GP) | building block
# Purpose : Converts dummy-coded columns named '<variable>__<level>' back to one
#           categorical column per variable (level with the largest value).
# =============================================================================
"""
This script recreates data from dummy matrix
"""

from itertools import groupby
import pandas as pd

# Columns '<var>__<level>' -> one column <var> holding the level with the largest value.
def back_from_dummies(df):
    result_series = {}

    # Find dummy columns and build pairs (category, category_value)
    dummmy_tuples = [(col.split("__")[0],col) for col in df.columns if "__" in col]

    # Find non-dummy columns that do not have a _
    non_dummy_cols = [col for col in df.columns if "__" not in col]

    # For each category column group use idxmax to find the value.
    for dummy, cols in groupby(dummmy_tuples, lambda item: item[0]):

        #Select columns for each category
        dummy_df = df[[col[1] for col in cols]]

        # Find max value among columns
        max_columns = dummy_df.idxmax(axis=1)

        # Remove category_ prefix
        result_series[dummy] = max_columns.apply(lambda item: item.split("__")[1])

    # Copy non-dummy columns over.
    for col in non_dummy_cols:
        result_series[col] = df[col]

    # Return dataframe of the resulting series
    return pd.DataFrame(result_series)
