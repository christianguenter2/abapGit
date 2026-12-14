CLASS zcl_abapgit_git_branch_list DEFINITION
  PUBLIC
  CREATE PUBLIC FINAL.

  PUBLIC SECTION.
    INTERFACES zif_abapgit_git_branch_list.

    METHODS constructor
      IMPORTING
        !iv_data           TYPE string OPTIONAL
        !iv_data_v2        TYPE xstring OPTIONAL
        !iv_head_requested TYPE abap_bool DEFAULT abap_false
      RAISING
        zcx_abapgit_exception .


  PROTECTED SECTION.
  PRIVATE SECTION.

    DATA mt_branches TYPE zif_abapgit_git_definitions=>ty_git_branch_list_tt .
    DATA mv_head_symref TYPE string .

    CLASS-METHODS skip_first_pkt
      IMPORTING
        !iv_data       TYPE string
      RETURNING
        VALUE(rv_data) TYPE string
      RAISING
        zcx_abapgit_exception .
    METHODS find_tag_by_name
      IMPORTING
        !iv_branch_name  TYPE string
      RETURNING
        VALUE(rs_branch) TYPE zif_abapgit_git_definitions=>ty_git_branch
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS parse_branch_list
      IMPORTING
        !iv_data        TYPE string
      EXPORTING
        !et_list        TYPE zif_abapgit_git_definitions=>ty_git_branch_list_tt
        !ev_head_symref TYPE string
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS parse_branch_list_v2
      IMPORTING
        !iv_data           TYPE xstring
        !iv_head_requested TYPE abap_bool DEFAULT abap_false
      EXPORTING
        !et_list           TYPE zif_abapgit_git_definitions=>ty_git_branch_list_tt
        !ev_head_symref    TYPE string
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS parse_head_params
      IMPORTING
        !iv_data              TYPE string
      RETURNING
        VALUE(rv_head_symref) TYPE string .
ENDCLASS.



CLASS zcl_abapgit_git_branch_list IMPLEMENTATION.


  METHOD constructor.

    IF iv_data_v2 IS SUPPLIED.
      parse_branch_list_v2(
        EXPORTING
          iv_data           = iv_data_v2
          iv_head_requested = iv_head_requested
        IMPORTING
          et_list        = mt_branches
          ev_head_symref = mv_head_symref ).
    ELSE.
      parse_branch_list(
        EXPORTING
          iv_data        = iv_data
        IMPORTING
          et_list        = mt_branches
          ev_head_symref = mv_head_symref ).
    ENDIF.

  ENDMETHOD.


  METHOD zif_abapgit_git_branch_list~find_by_name.

    IF iv_branch_name IS INITIAL.
      zcx_abapgit_exception=>raise( 'Branch name empty' ).
    ENDIF.

    IF iv_branch_name CP zif_abapgit_git_definitions=>c_git_branch-tags.
      rs_branch = find_tag_by_name( iv_branch_name ).
    ELSE.

      READ TABLE mt_branches INTO rs_branch
        WITH TABLE KEY name_key
        COMPONENTS name = iv_branch_name.
      IF sy-subrc <> 0.
        zcx_abapgit_exception=>raise( |{ zcl_abapgit_git_branch_utils=>get_description( iv_branch_name ) } not found| ).
      ENDIF.

    ENDIF.

  ENDMETHOD.


  METHOD find_tag_by_name.

    READ TABLE mt_branches INTO rs_branch
        WITH TABLE KEY name_key
        COMPONENTS name = zcl_abapgit_git_tag=>add_peel( iv_branch_name ).
    IF sy-subrc <> 0.

      READ TABLE mt_branches INTO rs_branch
        WITH TABLE KEY name_key
        COMPONENTS name = iv_branch_name.
      IF sy-subrc <> 0.
        zcx_abapgit_exception=>raise( |{ zcl_abapgit_git_branch_utils=>get_description( iv_branch_name ) } not found| ).
      ENDIF.

    ENDIF.

  ENDMETHOD.


  METHOD zif_abapgit_git_branch_list~get_all.

    rt_branches = mt_branches.

  ENDMETHOD.


  METHOD zif_abapgit_git_branch_list~get_branches_only.
    FIELD-SYMBOLS <ls_branch> LIKE LINE OF mt_branches.

    LOOP AT mt_branches ASSIGNING <ls_branch>.
      IF <ls_branch>-type = zif_abapgit_git_definitions=>c_git_branch_type-branch.
        APPEND <ls_branch> TO rt_branches.
      ENDIF.
    ENDLOOP.
  ENDMETHOD.



  METHOD zif_abapgit_git_branch_list~get_head_symref.
    rv_head_symref = mv_head_symref.
  ENDMETHOD.


  METHOD zif_abapgit_git_branch_list~get_tags_only.
    FIELD-SYMBOLS <ls_branch> LIKE LINE OF mt_branches.

    LOOP AT mt_branches ASSIGNING <ls_branch>
        WHERE type = zif_abapgit_git_definitions=>c_git_branch_type-lightweight_tag
        OR type = zif_abapgit_git_definitions=>c_git_branch_type-annotated_tag.
      APPEND <ls_branch> TO rt_tags.
    ENDLOOP.

  ENDMETHOD.


  METHOD parse_branch_list.

    DATA: lt_result            TYPE TABLE OF string,
          lv_hash              TYPE zif_abapgit_git_definitions=>ty_sha1,
          lv_name              TYPE string,
          lv_head_params       TYPE string,
          lv_char              TYPE c,
          lv_data              LIKE LINE OF lt_result,
          lv_current_row_index TYPE syst-tabix.

    FIELD-SYMBOLS: <ls_branch> LIKE LINE OF et_list.

    CLEAR: et_list, ev_head_symref.

    lv_data = skip_first_pkt( iv_data ).
    SPLIT lv_data AT cl_abap_char_utilities=>newline INTO TABLE lt_result.

    LOOP AT lt_result INTO lv_data.
      lv_current_row_index = sy-tabix.

      IF sy-tabix = 1 AND strlen( lv_data ) > 12 AND lv_data(4) = '0000' AND lv_data+8(3) = 'ERR'.
        lv_name = lv_data+8.
        zcx_abapgit_exception=>raise( lv_name ).
      ELSEIF sy-tabix = 1 AND strlen( lv_data ) > 49.
        lv_hash = lv_data+8.
        lv_name = lv_data+49.
        lv_char = zcl_abapgit_git_utils=>get_null( ).

        SPLIT lv_name AT lv_char INTO lv_name lv_head_params.
        ev_head_symref = parse_head_params( lv_head_params ).
        IF ev_head_symref IS INITIAL AND lv_name CS 'refs/heads/'.
          ev_head_symref = lv_name.
        ENDIF.
      ELSEIF sy-tabix > 1 AND strlen( lv_data ) > 45.
        lv_hash = lv_data+4.
        lv_name = lv_data+45.
      ELSEIF sy-tabix = 1 AND strlen( lv_data ) = 8 AND lv_data(8) = '00000000'.
        zcx_abapgit_exception=>raise( 'No branches, create branch manually by adding file' ).
      ELSE.
        CONTINUE.
      ENDIF.

      ASSERT lv_name IS NOT INITIAL.

      APPEND INITIAL LINE TO et_list ASSIGNING <ls_branch>.
      <ls_branch>-sha1         = lv_hash.
      <ls_branch>-name         = lv_name.
      <ls_branch>-display_name = zcl_abapgit_git_branch_utils=>get_display_name( lv_name ).
      <ls_branch>-type         = zcl_abapgit_git_branch_utils=>get_type(
        iv_branch_name       = lv_name
        it_result            = lt_result
        iv_current_row_index = lv_current_row_index ).
      IF <ls_branch>-name = zif_abapgit_git_definitions=>c_head_name OR <ls_branch>-name = ev_head_symref.
        <ls_branch>-is_head = abap_true.
      ENDIF.
    ENDLOOP.

  ENDMETHOD.


  METHOD parse_branch_list_v2.

    CONSTANTS lc_symref_prefix TYPE string VALUE 'symref-target:'.
    CONSTANTS lc_peeled_prefix TYPE string VALUE 'peeled:'.

    DATA: lv_offset      TYPE i,
          lv_total       TYPE i,
          lv_len         TYPE i,
          lv_payload_off TYPE i,
          lv_payload_len TYPE i,
          lv_hex4        TYPE xstring,
          lv_payload     TYPE xstring,
          lv_line        TYPE string,
          lv_line_len    TYPE i,
          lv_last_off    TYPE i,
          lt_parts       TYPE string_table,
          lv_oid         TYPE string,
          lv_name        TYPE string,
          lv_attr        TYPE string,
          lv_peeled      TYPE zif_abapgit_git_definitions=>ty_sha1.

    FIELD-SYMBOLS: <ls_branch> LIKE LINE OF et_list.

    CLEAR: et_list, ev_head_symref.

    lv_total = xstrlen( iv_data ).
    lv_offset = 0.

    WHILE lv_offset < lv_total.
      IF lv_total - lv_offset < 4.
        zcx_abapgit_exception=>raise( 'Invalid pkt-line length in ls-refs response' ).
      ENDIF.

      lv_hex4 = iv_data+lv_offset(4).
      lv_len = zcl_abapgit_git_utils=>length_utf8_hex( lv_hex4 ).

      IF lv_len = 0.
        " flush-pkt terminates ls-refs response
        EXIT.
      ELSEIF lv_len = 1 OR lv_len = 2.
        " delim-pkt (0001) or response-end-pkt (0002)
        lv_offset = lv_offset + 4.
        CONTINUE.
      ELSEIF lv_len < 4 OR lv_offset + lv_len > lv_total.
        zcx_abapgit_exception=>raise( 'Invalid pkt-line length in ls-refs response' ).
      ENDIF.

      lv_payload_off = lv_offset + 4.
      lv_payload_len = lv_len - 4.
      lv_offset = lv_offset + lv_len.

      IF lv_payload_len = 0.
        CONTINUE.
      ENDIF.

      lv_payload = iv_data+lv_payload_off(lv_payload_len).
      lv_line = zcl_abapgit_convert=>xstring_to_string_utf8_raw( lv_payload ).

      lv_line_len = strlen( lv_line ).
      IF lv_line_len > 0.
        lv_last_off = lv_line_len - 1.
        IF lv_line+lv_last_off(1) = cl_abap_char_utilities=>newline.
          lv_line = lv_line(lv_last_off).
        ENDIF.
      ENDIF.

      IF lv_line IS INITIAL.
        CONTINUE.
      ENDIF.

      IF strlen( lv_line ) >= 4 AND lv_line(4) = `ERR `.
        zcx_abapgit_exception=>raise( lv_line ).
      ENDIF.

      CLEAR: lt_parts, lv_oid, lv_name, lv_peeled.
      SPLIT lv_line AT space INTO TABLE lt_parts.
      IF lines( lt_parts ) < 2.
        CONTINUE.
      ENDIF.

      READ TABLE lt_parts INTO lv_oid INDEX 1.
      READ TABLE lt_parts INTO lv_name INDEX 2.

      LOOP AT lt_parts INTO lv_attr FROM 3.
        IF strlen( lv_attr ) > 14 AND lv_attr(14) = lc_symref_prefix.
          IF lv_name = zif_abapgit_git_definitions=>c_head_name.
            ev_head_symref = lv_attr+14.
          ENDIF.
        ELSEIF strlen( lv_attr ) > 7 AND lv_attr(7) = lc_peeled_prefix.
          lv_peeled = lv_attr+7.
        ENDIF.
      ENDLOOP.

      IF lv_oid = 'unborn'.
        CONTINUE.
      ENDIF.

      ASSERT lv_name IS NOT INITIAL.

      APPEND INITIAL LINE TO et_list ASSIGNING <ls_branch>.
      <ls_branch>-sha1         = lv_oid.
      <ls_branch>-name         = lv_name.
      <ls_branch>-display_name = zcl_abapgit_git_branch_utils=>get_display_name( lv_name ).
      IF lv_peeled IS NOT INITIAL AND lv_name CP zif_abapgit_git_definitions=>c_git_branch-tags.
        <ls_branch>-type = zif_abapgit_git_definitions=>c_git_branch_type-annotated_tag.

        APPEND INITIAL LINE TO et_list ASSIGNING <ls_branch>.
        <ls_branch>-sha1         = lv_peeled.
        <ls_branch>-name         = zcl_abapgit_git_tag=>add_peel( lv_name ).
        <ls_branch>-display_name = zcl_abapgit_git_branch_utils=>get_display_name( lv_name ).
        <ls_branch>-type         = zif_abapgit_git_definitions=>c_git_branch_type-lightweight_tag.
      ELSE.
        <ls_branch>-type = zcl_abapgit_git_branch_utils=>get_type( lv_name ).
      ENDIF.
    ENDWHILE.

    " Like the v1 parser, use the first branch if the server sent no HEAD (#4703), but only if HEAD was
    " requested. A list for other prefixes, e.g. only refs/heads/, must not mark any branch as head
    IF ev_head_symref IS INITIAL AND iv_head_requested = abap_true.
      READ TABLE et_list ASSIGNING <ls_branch> INDEX 1.
      IF sy-subrc = 0 AND <ls_branch>-name CS zif_abapgit_git_definitions=>c_git_branch-heads_prefix.
        ev_head_symref = <ls_branch>-name.
      ENDIF.
    ENDIF.

    LOOP AT et_list ASSIGNING <ls_branch>.
      IF <ls_branch>-name = zif_abapgit_git_definitions=>c_head_name
          OR ( ev_head_symref IS NOT INITIAL AND <ls_branch>-name = ev_head_symref ).
        <ls_branch>-is_head = abap_true.
      ENDIF.
    ENDLOOP.

  ENDMETHOD.


  METHOD parse_head_params.

    DATA: ls_match    TYPE match_result,
          ls_submatch LIKE LINE OF ls_match-submatches.

    FIND FIRST OCCURRENCE OF REGEX '\ssymref=HEAD:([^\s]+)' IN iv_data RESULTS ls_match ##REGEX_POSIX.
    READ TABLE ls_match-submatches INTO ls_submatch INDEX 1.
    IF sy-subrc IS INITIAL.
      rv_head_symref = iv_data+ls_submatch-offset(ls_submatch-length).
    ENDIF.

  ENDMETHOD.


  METHOD skip_first_pkt.

    DATA: lv_hex    TYPE x LENGTH 1,
          lv_length TYPE i.

* channel
    ASSERT iv_data(2) = '00'.

    lv_hex = to_upper( iv_data+2(2) ).
    lv_length = lv_hex.

    rv_data = iv_data+lv_length.

  ENDMETHOD.
ENDCLASS.
