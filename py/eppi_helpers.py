#!/usr/bin/env python3
# -*- coding: utf-8 -*-
"""
@author: jayceekennett
"""

from pathlib import Path
from typing import Any
import os
import json
import polars as pl  
from polars.exceptions import ComputeError


"""
A collection of helper functions to  load, clean, and analyse .json files
containing screening decisions by human and LLM reviewers.
"""

# =============================================================================
# LOAD FROM JSON
# =============================================================================
def load_data(filepath: str, 
              data: pl.DataFrame | None = None
              ) -> tuple[list[int], pl.DataFrame]:
    """load and clean EPPI-reviewer json file"""
    
    
    incompletes = None
    
    filepath = Path(filepath)
    try:
        with open(filepath, "r", encoding="utf-8") as f:
            data = json.load(f)
            
    except FileNotFoundError:
        print("ERROR: File not found, try again")
        data = None
        return data, incompletes
    
    except json.JSONDecodeError:
        print("Issue with .json encoding.")
        return data, incompletes
        
    if data is not None:
        rows = []
        for item in data["items"]:
            base = {
                "itemId": item.get("itemId"),
                "title": item.get("title"),
                "shortTitle": item.get("shortTitle"),
                "state": item.get("state")}
        
            for coding in item.get("codingsList", []) or []:
                key = coding.get("key", {}) or {}
                att = key.get("attName") or key.get("fullPath") or str(key.get("attId"))
        
                for v in coding.get("value", []) or []:
                    rows.append({
                        **base,
                        "attName": att,
                        "contactName": v.get("contactName"),
                        "contactId": v.get("contactId"),
                        "isComplete": v.get("isComplete"),
                        "infoBox": v.get("infoBox"),
                    })    
                    
        df_long = pl.from_dicts(rows).unique(
            subset=["itemId", "contactName", "attName"])
    
        incomplete_ids = (
            df_long
            .group_by("itemId")
            .agg(pl.col("isComplete").any().alias("has_complete"))
            .filter(~pl.col("has_complete"))
            .select("itemId")
        ) 
        incompletes = incomplete_ids["itemId"].to_list() 
    else:
        df_long = None
        
    return incompletes, df_long

# =============================================================================
# PRODUCE DF
# =============================================================================

def produce_df(df: pl.DataFrame, 
               params: dict[str, Any],
               write_csv: bool = False) -> pl.DataFrame:
    """
    take a pl.DataFrame of either human or LLM screeining decisions
    and using specified parameters return a pl.DataFrame with itemIds
    and decisions as string values. optional write_csv argument to
    write final df to csv with default as False
    """

    exclude_codes = params["exclude_codes"]
    include_codes = params["include_codes"]
    
    df1 = df.with_columns(
        pl.when(
            pl.col("isComplete") == True) 
        .then(pl.lit(2))
        .otherwise(pl.lit(1))
        .alias("value"))
    
    df1 = df1.filter(pl.col("value") == 2)
    
    df_exclude = df1.filter(pl.col("attName").is_in(exclude_codes))
    df_include = df1.filter(pl.col("attName").is_in(include_codes))
    
    if params["if_both"] is not None:
        
        if params["if_both"] == "include":
            df_exclude = df_exclude.filter(
                ~pl.col("itemId").is_in(df_include["itemId"]))
    
        else:
            df_include = df_exclude.filter(
                ~pl.col("itemId").is_in(df_exclude["itemId"]))
    
    
    dfe1 = df_exclude.select(pl.col(["itemId", "contactName", "value"]))
    dfi1 = df_include.select(pl.col(["itemId", "contactName", "value"]))
    
    try:
        dfe2 = dfe1.pivot("contactName", index="itemId")
        dfi2 = dfi1.pivot("contactName", index="itemId")
        
     # if both multiple codes have been ticked for each record by the same person   
    except ComputeError: 
        dfe2 = dfe1.pivot("contactName", index="itemId", aggregate_function = "first")
        dfi2 = dfi1.pivot("contactName", index="itemId", aggregate_function = "first")
        
    
    dfi2 = dfi2.with_columns(pl.all().fill_null(0))
    dfe2 = dfe2.with_columns(pl.all().fill_null(0))
    
    
    for rid in dfe2["itemId"].to_list():
        assert rid not in dfi2["itemId"].to_list()
    
    
    new_df = pl.concat([dfe2.select("itemId"), dfi2.select("itemId")])
    new1 = new_df.with_columns(
        pl.when(pl.col("itemId").is_in(dfi2["itemId"]))
        .then(pl.lit("INC"))
        .otherwise(pl.lit("EXC")).alias("decision"))
    
    if write_csv:
        outpath = params["path"].strip(".json")
        outpath = outpath + ".csv"
        new1.write_csv(outpath)
        
    return new1


# =============================================================================
# LOAD CONSISTENCY DATA
# =============================================================================
def load_consistency_data(path: str | Path,
                          params: dict[str, Any],
                          ) -> tuple[pl.DataFrame, pl.DataFrame]:
    """
    scans specified directory and loads .json files beginning with 
    'consistency check', cleans, checks there are no incomplete flags,
    and combines them or None if no files are found. Returns a combined
    pl.DataFrame and the same dataframe transposed and renamed
    """
    path = Path(path)
    files = [
        f.name for f in os.scandir(path) 
        if f.name.startswith("consistency_check")]

    i = 1
    existing = None
    if files:
        for file in files:
            incompletes, raw = load_data(f"data/{file}")
            assert len(incompletes) == 0
            
            df = produce_df(raw, params["llm"]["update"])
            df = df.rename({"decision": f"decision_check{i}"})
            
            i += 1
            if existing is None:
                existing = df
            else:            
                existing = existing.join(df, on="itemId", how="inner")
                
    if existing is not None:
        cdat = existing
        cdat_t = cdat.transpose()
    
        cdat = cdat.with_columns(pl.col("itemId").cast(pl.String()))
        colnames = cdat["itemId"].to_list()
        cdat_t = cdat_t.rename(dict(zip(cdat_t.columns, colnames)))
        cdat_t = cdat_t[1:]
                
    return cdat, cdat_t


     
# =============================================================================
# GET STATS   
# =============================================================================
def get_stats(df: pl.DataFrame) -> dict[str, float]:
    """ 
    takes a pl.DataFrame of human and LLM screeninh decisions
    and returns a dict of descriptive metrics
    """
    
    agreements = df.filter(
        pl.col("human_decision") ==  pl.col("llm_decision"))
    
    disagreements = df.filter(
        ~pl.col("itemId").is_in(agreements["itemId"].to_list()))
    
    tp = len(agreements.filter(pl.col("llm_decision").is_in(["INC"])))
    fn = len(disagreements.filter(pl.col("llm_decision").is_in(["EXC"])))
    fp = len(disagreements.filter(pl.col("llm_decision").is_in(["INC"])))
    tn = len(agreements.filter(pl.col("llm_decision").is_in(["EXC"])))

    sensitivity = tp / (tp+fn)
    specificity = tn/(tn +fp)
    accuracy = (tp +tn) / (tp + tn + fp + fn)
    ppv = tp/(tp+fp)
    
    return {"sensitivity": sensitivity,
           "specificity": specificity,
           "accuracy": accuracy,
           "ppv": ppv,
           "true_negatives": tn,
           "true_positives": tp,
           "false_negatives": tn,
           "false_positives": fp,
           "total_screened": len(df)
           }    


# =============================================================================
# TEST EQUALITY OF DECISIONS
# =============================================================================
def test_equality_of_decisions(df: pl.DataFrame) -> dict[Any]:
    """
    test if all decisions are equal between batches when given
    a pl.DataFrame if not, return a dict of record id and number of unique decisions
    """
    
    not_equal = {}
    for col in df.columns:
        decisions = set(df[col].to_list())
        if len(decisions) > 1:
            not_equal[col] = len(decisions)
    if len(not_equal) == 0:
        return {}
    return not_equal



# =============================================================================
# GET CONSISTENCY REPORT
# =============================================================================

def get_consistency_report(cdat: pl.DataFrame,
                           write_csv: bool = False) -> pl.DataFrame:
    """ 
    takes consistency data and produces a pl.DataFrame summarising
    the number of includes and excludes per consistency check,
    optional write_csv argument (default False)
    """
    
    colnames = cdat.columns
    colnames.pop(0)
    
    consistency_report = {
        "batch": [],
        "n_includes": [],
        "n_excludes": [],
        }
    
    col_lst = []
    for col in colnames:
        raw_col = cdat.select(col)
        agg_col = raw_col.group_by(col).agg(
            pl.count().alias(f"{col}_count"))
        agg_col = agg_col.sort(by=col)
        col_lst.append(agg_col)
        
    consistency_report = col_lst[0]
    col_lst.pop(0)
    
    for df in col_lst:
        consistency_report = pl.concat([consistency_report, df], how = "horizontal")
        
    final_report = consistency_report.drop(colnames)
    
    if write_csv:
        final_report.write_csv("results_consistency_check_includes.csv")
        
    return final_report



# =============================================================================
# GET COMBINED DATA
# =============================================================================
def get_combined_data(params: dict[str, Any],
                      write_csv: bool | None = None) -> pl.DataFrame:
    """
    load human and llm raw EPPI data and produce a combined dataframe
    """
    
    incompletes, human_raw = load_data(params["human"]["path"])
    if len(incompletes) != 0:
        raise ValueError("There are incomplete records in the human dataset")
    
    incompletes, llm_update_raw = load_data(params["llm"]["update"]["path"])
    if len(incompletes) != 0:
        raise ValueError("There are incomplete records in the LLM dataset")
        
    
    human_df = produce_df(human_raw, 
                          params["human"],
                          write_csv)
    
    human_df = human_df.rename(
        {"decision": "human_decision"}
        )
    

    llm_update_df = produce_df(llm_update_raw, 
                               params["llm"]["update"],
                               write_csv)
    
    llm_update_df = llm_update_df.rename(
        {"decision": "llm_decision"}
        )
        
    human_update = human_df.filter(
         pl.col("itemId").is_in(
            llm_update_df["itemId"]))
    
    for record_id in llm_update_df["itemId"]:
        if record_id not in human_update["itemId"]:
            raise ValueError(f"Item {record_id} not found in human data")
 
    combined_data = human_df.join(llm_update_df,
                                  on="itemId", 
                                  how="inner")
        
    return combined_data
