#!/usr/bin/env python3
# -*- coding: utf-8 -*-
"""
@author: jayceekennett
"""

import eppi_helpers as ep
from typing import Any
import polars as pl

"""
The script relies on the polars library for data transformation and expects
the correct json files to be in the data/ dir unless the dict params is edited.
Helper functions anf further explanation can be found in eppi_helpers.py.
main() takes a params argument which must be set manually in the nested 
dictionary format below.
"""

params = {
 
    "human": {
        "include_codes": ["Include: [OA linked]"],
                      "exclude_codes": ["Exclude"],
                      "path": "data/LSR6_HUMAN_TA_DEC2026.json",
                      "if_both": "include",
            },
    
    "llm": {
        "baseline": {"include_codes": ["human cognitive bias anxiety study"],
                      "exclude_codes": ["NOT cognitive bias modification",
                      "NOT human study",
                      "NOT anxiety",
                      "Systematic review",
                      "Diagnosis of depression",
                      "Addiction diagnosis",
                      "Rationale"],
                      "path": "data/LSR6_GPT4_TA_APR2025.json",
                      "if_both": "include"},
         
         "update": {"include_codes": ["Human cognitive bias modification anxiety study"],
                       "exclude_codes": ["NOT cognitive bias modification",
                       "NOT human study",
                       "NOT anxiety",
                       "Systematic review",
                       "Diagnosis of depression",
                       "Addiction diagnosis",
                       "Rationale"],
                       "path": "data/LSR6_LUNA_TA_DEC2026.json",
                       "if_both": "include"},
         },
        }

# =============================================================================
# MAIN
# =============================================================================
def main(params: dict[str, Any],
         write_csv: bool | None = None) -> tuple[pl.DataFrame, 
                                                 dict[str, float], 
                                                 pl.DataFrame,
                                                 dict[str, Any]]:
    """
    Responsibilities (see full code in eppi_helpers.py):
    get_combined_data(): load and clean LLM and human screening data
    get_stats(): get performance metrics comparing LLM/human screening
    load_consistency_data(): load the consistency test files
    test_equality_of_decisions(): calculate LLM consistency
    get_consistency_report(): create a pl.Dataframe of inconsistencies
    
    params must be a nested dictionary in the structure above
    write_csv is optional and will be passed to individual helper functs
    which can create csv files (default is False)
    Note: if there are no inconsistencies between LLM runs,
    inconsistencies will be an empty dict {}.
    """
    
    update_data = ep.get_combined_data(params, write_csv)
    
    update_stats = ep.get_stats(update_data)
    
    cdat, cdat_t = ep.load_consistency_data("data", params)   
      
    res = ep.test_equality_of_decisions(cdat_t)           
    
    report = ep.get_consistency_report(cdat, write_csv)
    
    return update_data, update_stats, report, res
    
    
if __name__ == "__main__":
    data, stats, consistency_report, inconsistencies = main(params)
    
