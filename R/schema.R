# Tables of a new project, as the engine's project.rs writes them at
# SCHEMA_VERSION. Copied verbatim: the app must read what R writes.

SCHEMA_VERSION <- 18L

SCHEMA <- "    CREATE TABLE schema_version (version INTEGER NOT NULL);
    CREATE TABLE about (title VARCHAR NOT NULL, description VARCHAR NOT NULL);
    CREATE TABLE screen_capture (allowed BOOLEAN NOT NULL);
    CREATE SEQUENCE dataset_id_seq START 1;
    CREATE TABLE datasets (
        id BIGINT PRIMARY KEY,
        name VARCHAR NOT NULL,
        row_count BIGINT NOT NULL,
        source_path VARCHAR NOT NULL,
        source_size BIGINT NOT NULL,
        source_sha256 VARCHAR NOT NULL,
        -- The Source ID's columns, in order, as a JSON list.
        source_id_columns VARCHAR NOT NULL DEFAULT '[]'
    );
    -- How each dataset was read, to read it again; never a key or password.
    -- Datasets imported before version 6 have none.
    CREATE TABLE dataset_origins (
        dataset_id BIGINT PRIMARY KEY REFERENCES datasets (id),
        origin VARCHAR NOT NULL
    );
    -- The columns chosen at import, in source order, as a JSON list; a
    -- dataset imported with every column has none, and a Refresh keeps it.
    CREATE TABLE dataset_choices (
        dataset_id BIGINT PRIMARY KEY REFERENCES datasets (id),
        columns VARCHAR NOT NULL
    );
    CREATE TABLE dataset_columns (
        dataset_id BIGINT NOT NULL REFERENCES datasets (id),
        position INTEGER NOT NULL,
        name VARCHAR NOT NULL,
        data_type VARCHAR NOT NULL,
        PRIMARY KEY (dataset_id, position)
    );
    CREATE TABLE mapping (mapping VARCHAR NOT NULL);
    CREATE TABLE cleaning_applied (mapping VARCHAR NOT NULL);
    CREATE TABLE exact_rules (rules VARCHAR NOT NULL);
    CREATE TABLE match_settings (settings VARCHAR NOT NULL);
    CREATE TABLE fuzzy_settings (settings VARCHAR NOT NULL);
    -- What the last matching run was made from, to tell when it is out of date.
    CREATE TABLE matching_run (inputs VARCHAR NOT NULL, summary VARCHAR NOT NULL);
    -- Every record's Match group from the last run; side 0 is dataset A, 1 is B.
    CREATE TABLE group_members (side TINYINT NOT NULL, record_id BIGINT NOT NULL, group_id BIGINT NOT NULL);
    -- Pairs the last run kept: every Exact rule match, and candidates scoring from the floor up.
    CREATE TABLE match_pairs (
        a BIGINT NOT NULL,
        b BIGINT NOT NULL,
        rules VARCHAR[] NOT NULL,
        score DOUBLE,
        levels VARCHAR[] NOT NULL,
        vetoed BOOLEAN NOT NULL,
        band VARCHAR NOT NULL,
        -- Blocking rules that made it a candidate, by name.
        blocks VARCHAR[] NOT NULL DEFAULT []::VARCHAR[],
        -- It joined a Match group: a Match by Band or Verdict when groups were built.
        linked BOOLEAN NOT NULL DEFAULT FALSE,
        -- The pair's Datasets, as Verdicts name them; NULL in a run made
        -- before version 15, whose pairs are all of the run's two.
        dataset_a BIGINT,
        dataset_b BIGINT,
        -- One-to-one linking made it Review: a record of it was better matched.
        lost_one_to_one BOOLEAN DEFAULT FALSE
    );
    -- How many candidate pairs scored in each 1-point bin, kept or not.
    CREATE TABLE score_histogram (bin INTEGER NOT NULL, pairs UBIGINT NOT NULL);
    -- Each pair's current Verdict, by the run's datasets and both Record IDs,
    -- with the Verdict the Match groups were last built from.
    CREATE TABLE verdicts (
        dataset_a BIGINT NOT NULL,
        dataset_b BIGINT NOT NULL,
        a BIGINT NOT NULL,
        b BIGINT NOT NULL,
        verdict VARCHAR,
        decided_at VARCHAR,
        grouped VARCHAR
    );
    -- Every change of a Verdict, never removed. One action may change many pairs.
    CREATE TABLE decisions (
        seq BIGINT NOT NULL,
        action BIGINT NOT NULL,
        dataset_a BIGINT NOT NULL,
        dataset_b BIGINT NOT NULL,
        a BIGINT NOT NULL,
        b BIGINT NOT NULL,
        previous VARCHAR,
        verdict VARCHAR,
        decided_at VARCHAR NOT NULL,
        -- The action this one undid, if it was an undo.
        undoes BIGINT
    );
    CREATE TABLE dataset_profiles (
        dataset_id BIGINT PRIMARY KEY REFERENCES datasets (id),
        profile VARCHAR NOT NULL
    );
    -- How long a dataset took to import (or last refresh) and to profile;
    -- a time is NULL when it was not kept. Datasets imported before version
    -- 8 have none.
    CREATE TABLE dataset_timings (
        dataset_id BIGINT PRIMARY KEY REFERENCES datasets (id),
        import_ms UBIGINT,
        profile_ms UBIGINT
    );
    -- Blocking estimates, so counting the pairs of a set of rules is done once:
    -- by a hash of what they were counted from, newest highest `seq`.
    CREATE TABLE blocking_estimates (
        made_from VARCHAR PRIMARY KEY,
        seq BIGINT NOT NULL,
        estimate VARCHAR NOT NULL
    );
    -- How many stored pairs there are at each whole Score, so the Bands at any
    -- thresholds are counted from a few rows, not from every pair. A bin of -2
    -- is no Score. Empty until the last run's pairs are counted.
    CREATE TABLE pair_bands (
        bin INTEGER NOT NULL,
        ruled BOOLEAN NOT NULL,
        vetoed BOOLEAN NOT NULL,
        pairs UBIGINT NOT NULL
    );
    -- The stored pairs in Band Review, so the Review queue is read from them
    -- and not from every pair; kept with `match_pairs`, whose columns it has.
    CREATE TABLE review_pairs (
        a BIGINT NOT NULL,
        b BIGINT NOT NULL,
        rules VARCHAR[] NOT NULL,
        score DOUBLE,
        levels VARCHAR[] NOT NULL,
        vetoed BOOLEAN NOT NULL,
        band VARCHAR NOT NULL,
        blocks VARCHAR[] NOT NULL DEFAULT []::VARCHAR[],
        linked BOOLEAN NOT NULL DEFAULT FALSE,
        dataset_a BIGINT,
        dataset_b BIGINT,
        lost_one_to_one BOOLEAN DEFAULT FALSE
    );
    -- Each Match group of two or more records: its size, the Exact rules that
    -- joined it and its lowest Score, worked out once when the groups are made.
    -- Groups of one are not here.
    CREATE TABLE group_summary (
        group_id BIGINT NOT NULL,
        size BIGINT NOT NULL,
        a_records BIGINT NOT NULL,
        b_records BIGINT NOT NULL,
        rules VARCHAR[] NOT NULL,
        lowest_score DOUBLE
    );
    -- What each stage of the last finished run of a kind did.
    CREATE TABLE run_stages (
        kind VARCHAR NOT NULL,
        position INTEGER NOT NULL,
        name VARCHAR NOT NULL,
        reused BOOLEAN NOT NULL,
        rows UBIGINT NOT NULL,
        ms UBIGINT NOT NULL,
        memory_bytes UBIGINT,
        spilled_bytes UBIGINT
    );
    -- The probabilistic scoring Model last trained, and what it was trained from.
    CREATE TABLE trained_model (inputs VARCHAR NOT NULL, model VARCHAR NOT NULL);
    -- Each Record's Panel ID from the last Panel run; every change of one,
    -- never removed; the next number to give out, so none is reused; and
    -- the first change made when IDs were last given out.
    CREATE TABLE panel_ids (dataset BIGINT NOT NULL, record_id BIGINT NOT NULL, panel_id VARCHAR NOT NULL);
    CREATE TABLE panel_id_changes (
        seq BIGINT NOT NULL, changed_at VARCHAR NOT NULL, dataset BIGINT NOT NULL,
        record_id BIGINT NOT NULL, old VARCHAR NOT NULL, new VARCHAR NOT NULL, reason VARCHAR NOT NULL
    );
    CREATE TABLE panel_id_next (next BIGINT NOT NULL, changes_from BIGINT NOT NULL);
    -- The last Panel run's links, each named by what it was made from, with
    -- its pairs before Verdicts and one-to-one linking, and its counts.
    CREATE TABLE panel_links (link VARCHAR NOT NULL);
    CREATE TABLE panel_link_pairs (
        link VARCHAR NOT NULL, a BIGINT NOT NULL, b BIGINT NOT NULL, rules VARCHAR[] NOT NULL,
        score DOUBLE, levels VARCHAR[] NOT NULL, vetoed BOOLEAN NOT NULL, band VARCHAR NOT NULL,
        blocks VARCHAR[] NOT NULL
    );
    CREATE TABLE panel_link_counts (link VARCHAR NOT NULL, kind VARCHAR NOT NULL, key BIGINT NOT NULL, n UBIGINT NOT NULL);
    -- Each Record's Household ID from the last Panel run, with its Household
    -- column's value; what happened to each Household; and the next number
    -- to give out, so none is reused (ADR 0014).
    CREATE TABLE household_ids (
        dataset BIGINT NOT NULL, record_id BIGINT NOT NULL, household_id VARCHAR NOT NULL,
        source_value VARCHAR
    );
    CREATE TABLE household_events (
        seq BIGINT NOT NULL, dataset BIGINT NOT NULL, household_id VARCHAR NOT NULL,
        kind VARCHAR NOT NULL, other VARCHAR
    );
    CREATE TABLE household_id_next (next BIGINT NOT NULL);
    -- Imported Labels, keyed like Verdicts.
    CREATE TABLE labels (
        dataset_a BIGINT NOT NULL, dataset_b BIGINT NOT NULL, a BIGINT NOT NULL, b BIGINT NOT NULL,
        is_match BOOLEAN NOT NULL
    );
"
