*&---------------------------------------------------------------------*
*& Function Module : Z_COUNT_DB_TABLE_ORACLE
*& Function Group  : ZDBTOOLS  (create it or use any group you like)
*&
*& PURPOSE
*&   Count (or estimate) rows in any Oracle table without blindly issuing
*&   a full-scan COUNT(*), which can time-out or lock resources on billion-
*&   row tables.  Six strategies are available and can be selected by the
*&   caller, or the FM picks the fastest viable one automatically (AUTO).
*&
*& STRATEGIES (IV_METHOD)
*&   AUTO       - cascade fastest-to-slowest until a result is obtained
*&   STATS      - read NUM_ROWS from ALL_TABLES / DBA_TABLES (zero I/O,
*&                result is an estimate as of LAST_ANALYZED date)
*&   PART_STATS - sum NUM_ROWS from ALL_TAB_PARTITIONS (good for large
*&                partitioned tables with up-to-date partition statistics)
*&   SAMPLE     - Oracle SAMPLE clause: count a random fraction of the
*&                table and scale the result back to 100 %
*&   PARALLEL   - exact COUNT(*) with FULL + PARALLEL Oracle hints,
*&                spreading the scan across multiple server processes
*&   EXACT      - plain serial COUNT(*); accurate but potentially very
*&                slow on huge tables - use as last resort only
*&
*& HOW TO INSTALL IN SE37
*&   1. SE37 → Edit → Create function module → Z_COUNT_DB_TABLE_ORACLE
*&   2. Attributes tab  : Processing type = Normal Function Module
*&   3. Import tab      : add each VALUE(IV_*) parameter with its type
*&   4. Export tab      : add EV_COUNT (INT8), EV_METHOD_USED (STRING),
*&                        EV_IS_ESTIMATE (ABAP_BOOL)
*&   5. Exceptions tab  : TABLE_NOT_FOUND   COUNTING_FAILED
*&   6. Source tab      : paste everything between FUNCTION / ENDFUNCTION
*&   7. Activate (Ctrl+F3)
*&
*& REQUIRES
*&   - Oracle database back-end (not SAP HANA / DB2 / MSSQL)
*&   - Authorization to execute Native SQL via ADBC (cl_sql_connection)
*&   - SELECT privilege on ALL_TABLES (always available)
*&   - SELECT_CATALOG_ROLE or DBA role when IV_SCHEMA_NAME is supplied
*&     (needed to query DBA_TABLES / DBA_TAB_PARTITIONS)
*&---------------------------------------------------------------------*

FUNCTION z_count_db_table_oracle.
*"----------------------------------------------------------------------
*"*"Local Interface:
*"  IMPORTING
*"     VALUE(IV_TABLE_NAME) TYPE  TABNAME
*"       Database table name to count (case-insensitive).
*"     VALUE(IV_SCHEMA_NAME) TYPE  STRING OPTIONAL
*"       Oracle owner/schema.  Omit to search ALL_TABLES visible to the
*"       current DB user.  When supplied, DBA_TABLES is queried instead,
*"       which requires SELECT_CATALOG_ROLE or DBA role.
*"     VALUE(IV_METHOD) TYPE  CHAR10 DEFAULT 'AUTO'
*"       Counting strategy.  See header comment for details.
*"     VALUE(IV_SAMPLE_PERCENT) TYPE  DECFLOAT16 DEFAULT 5
*"       Fraction of the table to sample (method SAMPLE only).
*"       Valid range: 0.000001 - 99.999999.  Default: 5 %.
*"     VALUE(IV_PARALLEL_DEGREE) TYPE  INT4 DEFAULT 4
*"       Oracle degree of parallelism for the PARALLEL method (1-64).
*"     VALUE(IV_STATS_MAX_AGE_DAYS) TYPE  INT4 DEFAULT 7
*"       Statistics are considered "fresh" when LAST_ANALYZED is within
*"       this many days.  AUTO uses stale stats as a fallback estimate.
*"  EXPORTING
*"     VALUE(EV_COUNT) TYPE  INT8
*"       Row count or estimate.
*"     VALUE(EV_METHOD_USED) TYPE  STRING
*"       Which strategy produced the result (e.g. 'AUTO>STATS').
*"     VALUE(EV_IS_ESTIMATE) TYPE  ABAP_BOOL
*"       ABAP_TRUE when the result is an approximation (STATS / PART_STATS
*"       / SAMPLE); ABAP_FALSE for exact counts (PARALLEL / EXACT).
*"  EXCEPTIONS
*"      TABLE_NOT_FOUND
*"      COUNTING_FAILED
*"----------------------------------------------------------------------

  " ── Data declarations ─────────────────────────────────────────────────
  DATA: lv_table        TYPE string,         " sanitized table name
        lv_schema       TYPE string,         " sanitized schema/owner
        lv_table_fq     TYPE string,         " [schema.]table for SQL FROM
        lv_method       TYPE char10,
        lv_sample_pct   TYPE decfloat16,
        lv_par_deg      TYPE string,         " degree as string for hints
        lv_sql          TYPE string,
        lv_count_raw    TYPE int8,
        " statistics from ALL_TABLES / DBA_TABLES
        lv_num_rows     TYPE int8,
        lv_last_analyzed TYPE c LENGTH 20,
        lv_partitioned  TYPE c LENGTH 3,
        lv_table_found  TYPE abap_bool,
        lv_stats_fresh  TYPE abap_bool,
        lv_days_old     TYPE int4,
        lv_analyzed_d   TYPE d.

  DATA: lo_conn    TYPE REF TO cl_sql_connection,
        lo_stmt    TYPE REF TO cl_sql_statement,
        lo_result  TYPE REF TO cl_sql_result_set,
        lx_sql_exc TYPE REF TO cx_sql_exception.

  " ── Input sanitization ────────────────────────────────────────────────
  " Strip everything outside the valid Oracle unquoted-identifier charset.
  " This prevents SQL injection in the parts of SQL that cannot use bind
  " parameters (identifiers inside hints, SAMPLE clause).
  lv_table  = to_upper( iv_table_name ).
  lv_schema = to_upper( iv_schema_name ).
  lv_method = to_upper( iv_method ).

  REPLACE ALL OCCURRENCES OF REGEX '[^A-Z0-9_#$]' IN lv_table  WITH ''.
  REPLACE ALL OCCURRENCES OF REGEX '[^A-Z0-9_#$]' IN lv_schema WITH ''.

  IF lv_table IS INITIAL.
    RAISE table_not_found.
  ENDIF.

  IF iv_sample_percent > 0 AND iv_sample_percent < 100.
    lv_sample_pct = iv_sample_percent.
  ELSE.
    lv_sample_pct = 5.
  ENDIF.

  IF iv_parallel_degree BETWEEN 1 AND 64.
    lv_par_deg = iv_parallel_degree.
  ELSE.
    lv_par_deg = '4'.
  ENDIF.
  CONDENSE lv_par_deg.

  " Fully-qualified table reference: schema.table or just table
  IF lv_schema IS NOT INITIAL.
    lv_table_fq = lv_schema && '.' && lv_table.
  ELSE.
    lv_table_fq = lv_table.
  ENDIF.

  " ── Native Oracle connection via ADBC ─────────────────────────────────
  TRY.
      lo_conn = cl_sql_connection=>get_connection( ).
    CATCH cx_sql_exception INTO lx_sql_exc.
      RAISE counting_failed.
  ENDTRY.

  " ── Read Oracle optimizer statistics ──────────────────────────────────
  " We always attempt this; a failure (e.g. no DBA role) is non-fatal in
  " AUTO mode — the cascade will fall through to other strategies.
  CLEAR: lv_num_rows, lv_last_analyzed, lv_partitioned,
         lv_table_found, lv_stats_fresh, lv_days_old.

  TRY.
      lo_stmt = lo_conn->create_statement( ).

      " Use DBA_TABLES when an explicit owner was supplied (cross-schema
      " visibility), otherwise ALL_TABLES which requires no extra role.
      IF lv_schema IS NOT INITIAL.
        lv_sql = |SELECT NVL(NUM_ROWS, -1),| &&
                 | TO_CHAR(LAST_ANALYZED, 'YYYY-MM-DD'),| &&
                 | PARTITIONED| &&
                 | FROM DBA_TABLES| &&
                 | WHERE TABLE_NAME = '{ lv_table }' AND OWNER = '{ lv_schema }'|.
      ELSE.
        lv_sql = |SELECT NVL(NUM_ROWS, -1),| &&
                 | TO_CHAR(LAST_ANALYZED, 'YYYY-MM-DD'),| &&
                 | PARTITIONED| &&
                 | FROM ALL_TABLES| &&
                 | WHERE TABLE_NAME = '{ lv_table }'|.
      ENDIF.

      lo_result = lo_stmt->execute_query( lv_sql ).
      lo_result->set_param_column( EXPORTING p_col_index = 1
                                             p_param_ref = REF #( lv_num_rows ) ).
      lo_result->set_param_column( EXPORTING p_col_index = 2
                                             p_param_ref = REF #( lv_last_analyzed ) ).
      lo_result->set_param_column( EXPORTING p_col_index = 3
                                             p_param_ref = REF #( lv_partitioned ) ).

      IF lo_result->next( ) = 1.
        lv_table_found = abap_true.
      ENDIF.
      lo_result->close( ).

    CATCH cx_sql_exception INTO lx_sql_exc.
      " DBA_TABLES inaccessible or other DB error — not fatal in AUTO mode
      CLEAR lx_sql_exc.
  ENDTRY.

  " ── Statistics freshness ──────────────────────────────────────────────
  IF lv_table_found = abap_true
    AND lv_num_rows  >= 0
    AND lv_last_analyzed IS NOT INITIAL.

    " Parse 'YYYY-MM-DD' → ABAP date YYYYMMDD
    lv_analyzed_d = lv_last_analyzed(4)   &&
                    lv_last_analyzed+5(2) &&
                    lv_last_analyzed+8(2).

    lv_days_old = sy-datum - lv_analyzed_d.

    IF lv_days_old >= 0 AND lv_days_old <= iv_stats_max_age_days.
      lv_stats_fresh = abap_true.
    ENDIF.
  ENDIF.

  " ══════════════════════════════════════════════════════════════════════
  " Strategy dispatch
  " ══════════════════════════════════════════════════════════════════════
  CASE lv_method.

    " ────────────────────────────────────────────────────────────────────
    " STATS: return NUM_ROWS from optimizer statistics — zero I/O cost.
    " Result is as fresh as the last DBMS_STATS run on the table.
    " ────────────────────────────────────────────────────────────────────
    WHEN 'STATS'.
      IF lv_table_found = abap_false.
        RAISE table_not_found.
      ENDIF.
      IF lv_num_rows < 0.
        " NUM_ROWS is NULL: statistics have never been gathered
        RAISE counting_failed.
      ENDIF.

      ev_count       = lv_num_rows.
      ev_is_estimate = abap_true.
      IF lv_stats_fresh = abap_true.
        ev_method_used = 'STATS'.
      ELSE.
        ev_method_used = |STATS (stale, { lv_days_old } days old)|.
      ENDIF.

    " ────────────────────────────────────────────────────────────────────
    " PART_STATS: sum partition-level NUM_ROWS from ALL_TAB_PARTITIONS.
    " More granular than global stats and often more accurate after DML
    " that touches only some partitions.
    " ────────────────────────────────────────────────────────────────────
    WHEN 'PART_STATS'.
      TRY.
          lo_stmt = lo_conn->create_statement( ).

          IF lv_schema IS NOT INITIAL.
            lv_sql = |SELECT NVL(SUM(NUM_ROWS), -1)| &&
                     | FROM DBA_TAB_PARTITIONS| &&
                     | WHERE TABLE_NAME = '{ lv_table }'| &&
                     | AND TABLE_OWNER = '{ lv_schema }'|.
          ELSE.
            lv_sql = |SELECT NVL(SUM(NUM_ROWS), -1)| &&
                     | FROM ALL_TAB_PARTITIONS| &&
                     | WHERE TABLE_NAME = '{ lv_table }'|.
          ENDIF.

          lo_result = lo_stmt->execute_query( lv_sql ).
          lo_result->set_param_column( EXPORTING p_col_index = 1
                                                 p_param_ref = REF #( lv_count_raw ) ).

          IF lo_result->next( ) = 1 AND lv_count_raw >= 0.
            ev_count       = lv_count_raw.
            ev_is_estimate = abap_true.
            ev_method_used = 'PART_STATS'.
          ELSE.
            lo_result->close( ).
            RAISE counting_failed.
          ENDIF.
          lo_result->close( ).

        CATCH cx_sql_exception INTO lx_sql_exc.
          RAISE counting_failed.
      ENDTRY.

    " ────────────────────────────────────────────────────────────────────
    " SAMPLE: read a random fraction of the table and scale the count.
    " Oracle's SAMPLE clause cannot accept bind variables so the sanitized
    " percentage is interpolated directly.
    " Formula: estimated_total = sample_count × (100 / sample_pct)
    " ────────────────────────────────────────────────────────────────────
    WHEN 'SAMPLE'.
      TRY.
          " Alias 't' so Oracle hints can reference it without schema prefix
          lv_sql = |SELECT COUNT(*) FROM { lv_table_fq } t| &&
                   | SAMPLE({ lv_sample_pct DECIMALS 4 })|.

          lo_stmt = lo_conn->create_statement( ).
          lo_result = lo_stmt->execute_query( lv_sql ).
          lo_result->set_param_column( EXPORTING p_col_index = 1
                                                 p_param_ref = REF #( lv_count_raw ) ).

          lo_result->next( ).   " COUNT always returns exactly one row
          lo_result->close( ).

          ev_count       = CONV int8( lv_count_raw * ( 100 / lv_sample_pct ) ).
          ev_is_estimate = abap_true.
          ev_method_used = |SAMPLE ({ lv_sample_pct DECIMALS 1 } %)|.

        CATCH cx_sql_exception INTO lx_sql_exc.
          RAISE counting_failed.
      ENDTRY.

    " ────────────────────────────────────────────────────────────────────
    " PARALLEL: exact COUNT(*) using Oracle parallel execution.
    " FULL hint forces a full-table scan; PARALLEL spreads it across
    " multiple server processes → linear speed-up on multi-CPU systems.
    " ────────────────────────────────────────────────────────────────────
    WHEN 'PARALLEL'.
      TRY.
          lv_sql = |SELECT /*+ FULL(t) PARALLEL(t,{ lv_par_deg }) */| &&
                   | COUNT(*) FROM { lv_table_fq } t|.

          lo_stmt = lo_conn->create_statement( ).
          lo_result = lo_stmt->execute_query( lv_sql ).
          lo_result->set_param_column( EXPORTING p_col_index = 1
                                                 p_param_ref = REF #( lv_count_raw ) ).

          IF lo_result->next( ) = 1.
            ev_count       = lv_count_raw.
            ev_is_estimate = abap_false.
            ev_method_used = |PARALLEL (DOP = { lv_par_deg })|.
          ELSE.
            lo_result->close( ).
            RAISE counting_failed.
          ENDIF.
          lo_result->close( ).

        CATCH cx_sql_exception INTO lx_sql_exc.
          RAISE counting_failed.
      ENDTRY.

    " ────────────────────────────────────────────────────────────────────
    " EXACT: standard serial COUNT(*).
    " Always accurate; potentially very slow on multi-billion-row tables.
    " ────────────────────────────────────────────────────────────────────
    WHEN 'EXACT'.
      TRY.
          lv_sql = |SELECT COUNT(*) FROM { lv_table_fq }|.

          lo_stmt = lo_conn->create_statement( ).
          lo_result = lo_stmt->execute_query( lv_sql ).
          lo_result->set_param_column( EXPORTING p_col_index = 1
                                                 p_param_ref = REF #( lv_count_raw ) ).

          IF lo_result->next( ) = 1.
            ev_count       = lv_count_raw.
            ev_is_estimate = abap_false.
            ev_method_used = 'EXACT'.
          ELSE.
            lo_result->close( ).
            RAISE counting_failed.
          ENDIF.
          lo_result->close( ).

        CATCH cx_sql_exception INTO lx_sql_exc.
          RAISE counting_failed.
      ENDTRY.

    " ────────────────────────────────────────────────────────────────────
    " AUTO: cascade fastest → most expensive until a result is obtained.
    "
    " Order:
    "   1. Fresh global statistics  (zero DB I/O)
    "   2. Partition statistics sum (zero DB I/O, partitioned tables only)
    "   3. Stale global statistics  (still useful rough estimate)
    "   4. SAMPLE estimate          (fast, minimal I/O)
    "   5. Parallel COUNT(*)        (exact, resource-intensive)
    "   6. Serial COUNT(*)          (exact, last resort)
    " ────────────────────────────────────────────────────────────────────
    WHEN 'AUTO'.

      " 1. Fresh global statistics ─────────────────────────────────────
      IF lv_stats_fresh = abap_true AND lv_num_rows >= 0.
        ev_count       = lv_num_rows.
        ev_is_estimate = abap_true.
        ev_method_used = 'AUTO > STATS (fresh)'.
        RETURN.
      ENDIF.

      " 2. Partition statistics (partitioned tables only) ───────────────
      IF lv_table_found = abap_true AND lv_partitioned = 'YES'.
        TRY.
            lo_stmt = lo_conn->create_statement( ).

            IF lv_schema IS NOT INITIAL.
              lv_sql = |SELECT NVL(SUM(NUM_ROWS), -1)| &&
                       | FROM DBA_TAB_PARTITIONS| &&
                       | WHERE TABLE_NAME = '{ lv_table }'| &&
                       | AND TABLE_OWNER = '{ lv_schema }'|.
            ELSE.
              lv_sql = |SELECT NVL(SUM(NUM_ROWS), -1)| &&
                       | FROM ALL_TAB_PARTITIONS| &&
                       | WHERE TABLE_NAME = '{ lv_table }'|.
            ENDIF.

            lo_result = lo_stmt->execute_query( lv_sql ).
            lo_result->set_param_column( EXPORTING p_col_index = 1
                                                   p_param_ref = REF #( lv_count_raw ) ).

            IF lo_result->next( ) = 1 AND lv_count_raw >= 0.
              lo_result->close( ).
              ev_count       = lv_count_raw.
              ev_is_estimate = abap_true.
              ev_method_used = 'AUTO > PART_STATS'.
              RETURN.
            ENDIF.
            lo_result->close( ).

          CATCH cx_sql_exception INTO lx_sql_exc.
            CLEAR lx_sql_exc.  " fall through to next strategy
        ENDTRY.
      ENDIF.

      " 3. Stale global statistics — a rough estimate beats nothing ─────
      IF lv_table_found = abap_true AND lv_num_rows >= 0.
        ev_count       = lv_num_rows.
        ev_is_estimate = abap_true.
        ev_method_used = |AUTO > STATS (stale, { lv_days_old } days old)|.
        RETURN.
      ENDIF.

      " 4. SAMPLE estimate ──────────────────────────────────────────────
      TRY.
          lv_sql = |SELECT COUNT(*) FROM { lv_table_fq } t| &&
                   | SAMPLE({ lv_sample_pct DECIMALS 4 })|.

          lo_stmt = lo_conn->create_statement( ).
          lo_result = lo_stmt->execute_query( lv_sql ).
          lo_result->set_param_column( EXPORTING p_col_index = 1
                                                 p_param_ref = REF #( lv_count_raw ) ).

          IF lo_result->next( ) = 1.
            lo_result->close( ).
            ev_count       = CONV int8( lv_count_raw * ( 100 / lv_sample_pct ) ).
            ev_is_estimate = abap_true.
            ev_method_used = |AUTO > SAMPLE ({ lv_sample_pct DECIMALS 1 } %)|.
            RETURN.
          ENDIF.
          lo_result->close( ).

        CATCH cx_sql_exception INTO lx_sql_exc.
          CLEAR lx_sql_exc.
      ENDTRY.

      " 5. Parallel COUNT(*) ────────────────────────────────────────────
      TRY.
          lv_sql = |SELECT /*+ FULL(t) PARALLEL(t,{ lv_par_deg }) */| &&
                   | COUNT(*) FROM { lv_table_fq } t|.

          lo_stmt = lo_conn->create_statement( ).
          lo_result = lo_stmt->execute_query( lv_sql ).
          lo_result->set_param_column( EXPORTING p_col_index = 1
                                                 p_param_ref = REF #( lv_count_raw ) ).

          IF lo_result->next( ) = 1.
            lo_result->close( ).
            ev_count       = lv_count_raw.
            ev_is_estimate = abap_false.
            ev_method_used = |AUTO > PARALLEL (DOP = { lv_par_deg })|.
            RETURN.
          ENDIF.
          lo_result->close( ).

        CATCH cx_sql_exception INTO lx_sql_exc.
          CLEAR lx_sql_exc.
      ENDTRY.

      " 6. Serial exact COUNT(*) — last resort ──────────────────────────
      TRY.
          lv_sql = |SELECT COUNT(*) FROM { lv_table_fq }|.

          lo_stmt = lo_conn->create_statement( ).
          lo_result = lo_stmt->execute_query( lv_sql ).
          lo_result->set_param_column( EXPORTING p_col_index = 1
                                                 p_param_ref = REF #( lv_count_raw ) ).

          IF lo_result->next( ) = 1.
            lo_result->close( ).
            ev_count       = lv_count_raw.
            ev_is_estimate = abap_false.
            ev_method_used = 'AUTO > EXACT'.
            RETURN.
          ENDIF.
          lo_result->close( ).

        CATCH cx_sql_exception INTO lx_sql_exc.
          RAISE counting_failed.
      ENDTRY.

    WHEN OTHERS.
      RAISE counting_failed.

  ENDCASE.

ENDFUNCTION.
