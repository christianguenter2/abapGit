CLASS ltcl_parse DEFINITION DEFERRED.
CLASS zcl_abapgit_git_branch_list DEFINITION LOCAL FRIENDS ltcl_parse.

CLASS ltcl_parse DEFINITION FOR TESTING
  DURATION SHORT
  RISK LEVEL HARMLESS FINAL.

  PRIVATE SECTION.
    METHODS:
      parse
        IMPORTING
          iv_expected_lines TYPE i DEFAULT 2
        RAISING
          zcx_abapgit_exception.

    METHODS:
      parse_ok_without_first_lf FOR TESTING RAISING zcx_abapgit_exception,
      parse_works FOR TESTING RAISING zcx_abapgit_exception,
      captcha_response_is_caught FOR TESTING RAISING zcx_abapgit_exception,
      parse_raw FOR TESTING RAISING cx_static_check,
      use_refs_if_head_is_missing FOR TESTING RAISING cx_static_check,
      parse_v2_head_and_branches FOR TESTING RAISING cx_static_check,
      parse_v2_tags_peeled FOR TESTING RAISING cx_static_check,
      parse_v2_empty FOR TESTING RAISING cx_static_check,
      parse_v2_unborn FOR TESTING RAISING cx_static_check,
      parse_v2_err FOR TESTING RAISING cx_static_check,
      parse_v2_missing_head FOR TESTING RAISING cx_static_check,
      parse_v2_prefix_without_head FOR TESTING RAISING cx_static_check,
      parse_v2_utf8_ref_name FOR TESTING RAISING cx_static_check.

    DATA: mt_data TYPE STANDARD TABLE OF string WITH DEFAULT KEY.

ENDCLASS.


CLASS ltcl_parse IMPLEMENTATION.

  METHOD parse.

    DATA: lv_data TYPE string,
          lt_list TYPE zif_abapgit_git_definitions=>ty_git_branch_list_tt.

    CONCATENATE LINES OF mt_data INTO lv_data SEPARATED BY cl_abap_char_utilities=>newline.

    zcl_abapgit_git_branch_list=>parse_branch_list(
      EXPORTING
        iv_data = lv_data
      IMPORTING
        et_list = lt_list ).

    cl_abap_unit_assert=>assert_not_initial( lt_list ).

    cl_abap_unit_assert=>assert_equals(
      act = lines( lt_list )
      exp = iv_expected_lines ).

    READ TABLE lt_list WITH TABLE KEY name_key
                       COMPONENTS name = zif_abapgit_git_definitions=>c_git_branch-main
                       TRANSPORTING NO FIELDS.
    cl_abap_unit_assert=>assert_subrc( ).

  ENDMETHOD.

  METHOD parse_ok_without_first_lf.

* without linefeed after first pkt-line
*
* see https://github.com/git/git/blob/master/Documentation/technical/pack-protocol.txt
*
* "unless otherwise noted the usual pkt-line LF rules apply: the sender SHOULD include a
* LF, but the receiver MUST NOT complain if it is not present"

    APPEND '001d# service=git-upload-pack000000d2b5d5f1f84ebcaeb8a299edd14c959518e9d81bb5 HEAD#asdf' TO mt_data.
    APPEND '003fb5d5f1f84ebcaeb8a299edd14c959518e9d81bb5 refs/heads/main' TO mt_data.
    APPEND '0000' TO mt_data.

    parse( ).

  ENDMETHOD.

  METHOD parse_works.

    APPEND '001e# service=git-upload-pack' TO mt_data.
    APPEND '000001080e6fe6b311f789ccbac6c5122702d4f48a4f6bda HEAD#asdf' TO mt_data.
    APPEND '003f0e6fe6b311f789ccbac6c5122702d4f48a4f6bda refs/heads/main' TO mt_data.

    parse( ).

  ENDMETHOD.

  METHOD captcha_response_is_caught.

* https://github.com/abapGit/abapGit/issues/4523

    DATA lx_error TYPE REF TO zcx_abapgit_exception.
    DATA lv_data TYPE string.

    lv_data = |001e\n service=git-upload-pack\n00000230ERR CAPTCHA required\nYour Bitbucket account etc..|.
    APPEND lv_data TO mt_data.

    TRY.
        parse( ).
        cl_abap_unit_assert=>fail( ).
      CATCH zcx_abapgit_exception INTO lx_error.
        cl_abap_unit_assert=>assert_char_cp(
          act = lx_error->get_text( )
          exp = '*CAPTCHA*' ).
    ENDTRY.

  ENDMETHOD.

  METHOD use_refs_if_head_is_missing.

    " https://github.com/abapGit/abapGit/issues/4703
    " In case HEAD is missing, it should use refs/heads/xxxxx as the default branch

    APPEND '001e# service=git-upload-pack' TO mt_data.
    APPEND '000000f7e6e5b066fb4177bf0780bf343ab2de06368dd973 refs/heads/main' TO mt_data.
    APPEND '0000' TO mt_data.

    parse( 1 ).

  ENDMETHOD.

  METHOD parse_raw.
* this is a real as hex, which contains the null value
    DATA lv_xstr TYPE xstring.
    DATA lv_data TYPE string.
    DATA lv_ref TYPE string.

    lv_xstr = '303031652320736572766963653D6769742D7570'
    && '6C6F61642D7061636B0A30303030303135346639'
    && '6563323364366439333561613764633236656531'
    && '3431633762343666656564396434363835652048'
    && '454144006D756C74695F61636B207468696E2D70'
    && '61636B20736964652D62616E6420736964652D62'
    && '616E642D36346B206F66732D64656C7461207368'
    && '616C6C6F772064656570656E2D73696E63652064'
    && '656570656E2D6E6F742064656570656E2D72656C'
    && '6174697665206E6F2D70726F677265737320696E'
    && '636C7564652D746167206D756C74695F61636B5F'
    && '64657461696C656420616C6C6F772D7469702D73'
    && '6861312D696E2D77616E7420616C6C6F772D7265'
    && '61636861626C652D736861312D696E2D77616E74'
    && '206E6F2D646F6E652073796D7265663D48454144'
    && '3A726566732F68656164732F6D61696E2066696C'
    && '746572206F626A6563742D666F726D61743D7368'
    && '6131206167656E743D6769742F6769746875622D'
    && '673964323537636462383634300A303033646639'
    && '6563323364366439333561613764633236656531'
    && '3431633762343666656564396434363835652072'
    && '6566732F68656164732F6D61696E0A30303030'.

    lv_data = zcl_abapgit_convert=>xstring_to_string_utf8_raw( lv_xstr ).

    zcl_abapgit_git_branch_list=>parse_branch_list(
      EXPORTING
        iv_data        = lv_data
      IMPORTING
        ev_head_symref = lv_ref ).

    cl_abap_unit_assert=>assert_char_cp(
      act = lv_ref
      exp = 'refs/heads/main' ).

  ENDMETHOD.

  METHOD parse_v2_head_and_branches.

    CONSTANTS lc_sha1 TYPE zif_abapgit_git_definitions=>ty_sha1 VALUE 'df564dcfcec1eef3af0af19c99d55cacd92b6458'.
    CONSTANTS lc_sha2 TYPE zif_abapgit_git_definitions=>ty_sha1 VALUE '5165a4cb833396d224b25ba4c4deddaca3ef3500'.

    DATA: lv_pkt      TYPE string,
          lv_xstr     TYPE xstring,
          lo_list     TYPE REF TO zcl_abapgit_git_branch_list,
          lt_branches TYPE zif_abapgit_git_definitions=>ty_git_branch_list_tt,
          ls_branch   TYPE zif_abapgit_git_definitions=>ty_git_branch.

    lv_pkt = zcl_abapgit_git_utils=>pkt_string(
        |{ lc_sha1 } HEAD symref-target:refs/heads/main{ cl_abap_char_utilities=>newline }| )
      && zcl_abapgit_git_utils=>pkt_string( |{ lc_sha1 } refs/heads/main{ cl_abap_char_utilities=>newline }| )
      && zcl_abapgit_git_utils=>pkt_string( |{ lc_sha2 } refs/heads/feature{ cl_abap_char_utilities=>newline }| )
      && '0000'.
    lv_xstr = zcl_abapgit_convert=>string_to_xstring_utf8( lv_pkt ).

    CREATE OBJECT lo_list
      EXPORTING
        iv_data_v2 = lv_xstr.

    cl_abap_unit_assert=>assert_equals(
      act = lo_list->zif_abapgit_git_branch_list~get_head_symref( )
      exp = 'refs/heads/main' ).

    lt_branches = lo_list->zif_abapgit_git_branch_list~get_branches_only( ).
    cl_abap_unit_assert=>assert_equals(
      act = lines( lt_branches )
      exp = 3 ).

    ls_branch = lo_list->zif_abapgit_git_branch_list~find_by_name( 'refs/heads/main' ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_branch-sha1
      exp = lc_sha1 ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_branch-is_head
      exp = abap_true ).

    ls_branch = lo_list->zif_abapgit_git_branch_list~find_by_name( 'refs/heads/feature' ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_branch-sha1
      exp = lc_sha2 ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_branch-is_head
      exp = abap_false ).

  ENDMETHOD.

  METHOD parse_v2_tags_peeled.

    CONSTANTS lc_tag_obj TYPE zif_abapgit_git_definitions=>ty_sha1 VALUE 'f4e6814c3e4e7a0de82a9e7cd20c626cc963a2f8'.
    CONSTANTS lc_peeled  TYPE zif_abapgit_git_definitions=>ty_sha1 VALUE '6f6d7e7ed97bb5f0054f2b1df789b39ca89b6ff9'.
    CONSTANTS lc_light   TYPE zif_abapgit_git_definitions=>ty_sha1 VALUE '5165a4cb833396d224b25ba4c4deddaca3ef3500'.

    DATA: lv_pkt  TYPE string,
          lv_xstr TYPE xstring,
          lo_list TYPE REF TO zcl_abapgit_git_branch_list,
          lt_tags TYPE zif_abapgit_git_definitions=>ty_git_branch_list_tt,
          ls_tag  TYPE zif_abapgit_git_definitions=>ty_git_branch.

    lv_pkt = zcl_abapgit_git_utils=>pkt_string(
        |{ lc_tag_obj } refs/tags/v1.0.0 peeled:{ lc_peeled }{ cl_abap_char_utilities=>newline }| )
      && zcl_abapgit_git_utils=>pkt_string( |{ lc_light } refs/tags/v1.0.1{ cl_abap_char_utilities=>newline }| )
      && '0000'.
    lv_xstr = zcl_abapgit_convert=>string_to_xstring_utf8( lv_pkt ).

    CREATE OBJECT lo_list
      EXPORTING
        iv_data_v2 = lv_xstr.

    " find_by_name returns peeled commit SHA1 for annotated tags
    ls_tag = lo_list->zif_abapgit_git_branch_list~find_by_name( 'refs/tags/v1.0.0' ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_tag-sha1
      exp = lc_peeled ).

    " find_by_name returns tag SHA1 for lightweight tags
    ls_tag = lo_list->zif_abapgit_git_branch_list~find_by_name( 'refs/tags/v1.0.1' ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_tag-sha1
      exp = lc_light ).

    " get_tags_only contains annotated tag entry with tag object SHA1 and peeled entry
    lt_tags = lo_list->zif_abapgit_git_branch_list~get_tags_only( ).
    cl_abap_unit_assert=>assert_equals(
      act = lines( lt_tags )
      exp = 3 ).

    READ TABLE lt_tags INTO ls_tag WITH TABLE KEY name_key COMPONENTS name = 'refs/tags/v1.0.0'.
    cl_abap_unit_assert=>assert_subrc( ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_tag-type
      exp = zif_abapgit_git_definitions=>c_git_branch_type-annotated_tag ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_tag-sha1
      exp = lc_tag_obj ).

    READ TABLE lt_tags INTO ls_tag WITH TABLE KEY name_key COMPONENTS name = 'refs/tags/v1.0.1'.
    cl_abap_unit_assert=>assert_subrc( ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_tag-type
      exp = zif_abapgit_git_definitions=>c_git_branch_type-lightweight_tag ).

  ENDMETHOD.

  METHOD parse_v2_empty.

    DATA: lv_xstr TYPE xstring,
          lo_list TYPE REF TO zcl_abapgit_git_branch_list.

    lv_xstr = zcl_abapgit_convert=>string_to_xstring_utf8( '0000' ).

    CREATE OBJECT lo_list
      EXPORTING
        iv_data_v2 = lv_xstr.

    cl_abap_unit_assert=>assert_initial( lo_list->zif_abapgit_git_branch_list~get_all( ) ).
    cl_abap_unit_assert=>assert_initial( lo_list->zif_abapgit_git_branch_list~get_head_symref( ) ).

  ENDMETHOD.

  METHOD parse_v2_unborn.

    DATA: lv_pkt  TYPE string,
          lv_xstr TYPE xstring,
          lo_list TYPE REF TO zcl_abapgit_git_branch_list.

    lv_pkt = zcl_abapgit_git_utils=>pkt_string(
        |unborn HEAD symref-target:refs/heads/main{ cl_abap_char_utilities=>newline }| )
      && '0000'.
    lv_xstr = zcl_abapgit_convert=>string_to_xstring_utf8( lv_pkt ).

    CREATE OBJECT lo_list
      EXPORTING
        iv_data_v2 = lv_xstr.

    cl_abap_unit_assert=>assert_initial( lo_list->zif_abapgit_git_branch_list~get_all( ) ).
    cl_abap_unit_assert=>assert_equals(
      act = lo_list->zif_abapgit_git_branch_list~get_head_symref( )
      exp = 'refs/heads/main' ).

  ENDMETHOD.

  METHOD parse_v2_err.

    DATA: lv_pkt   TYPE string,
          lv_xstr  TYPE xstring,
          lo_list  TYPE REF TO zcl_abapgit_git_branch_list,
          lx_error TYPE REF TO zcx_abapgit_exception.

    lv_pkt = zcl_abapgit_git_utils=>pkt_string( |ERR repository not found{ cl_abap_char_utilities=>newline }| )
      && '0000'.
    lv_xstr = zcl_abapgit_convert=>string_to_xstring_utf8( lv_pkt ).

    TRY.
        CREATE OBJECT lo_list
          EXPORTING
            iv_data_v2 = lv_xstr.
        cl_abap_unit_assert=>fail( ).
      CATCH zcx_abapgit_exception INTO lx_error.
        cl_abap_unit_assert=>assert_char_cp(
          act = lx_error->get_text( )
          exp = '*repository not found*' ).
    ENDTRY.

  ENDMETHOD.

  METHOD parse_v2_missing_head.

    CONSTANTS lc_sha1 TYPE zif_abapgit_git_definitions=>ty_sha1 VALUE 'df564dcfcec1eef3af0af19c99d55cacd92b6458'.

    DATA: lv_pkt    TYPE string,
          lv_xstr   TYPE xstring,
          lo_list   TYPE REF TO zcl_abapgit_git_branch_list,
          ls_branch TYPE zif_abapgit_git_definitions=>ty_git_branch.

    lv_pkt = zcl_abapgit_git_utils=>pkt_string( |{ lc_sha1 } refs/heads/main{ cl_abap_char_utilities=>newline }| )
      && '0000'.
    lv_xstr = zcl_abapgit_convert=>string_to_xstring_utf8( lv_pkt ).

    " HEAD requested, but the server sent none (#4703)
    CREATE OBJECT lo_list
      EXPORTING
        iv_data_v2        = lv_xstr
        iv_head_requested = abap_true.

    cl_abap_unit_assert=>assert_equals(
      act = lo_list->zif_abapgit_git_branch_list~get_head_symref( )
      exp = 'refs/heads/main' ).

    ls_branch = lo_list->zif_abapgit_git_branch_list~find_by_name( 'refs/heads/main' ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_branch-is_head
      exp = abap_true ).

  ENDMETHOD.

  METHOD parse_v2_prefix_without_head.

    " ls-refs with only 'ref-prefix refs/heads/': no branch is head, not even the first one
    CONSTANTS lc_sha1 TYPE zif_abapgit_git_definitions=>ty_sha1 VALUE 'df564dcfcec1eef3af0af19c99d55cacd92b6458'.
    CONSTANTS lc_sha2 TYPE zif_abapgit_git_definitions=>ty_sha1 VALUE '5165a4cb833396d224b25ba4c4deddaca3ef3500'.

    DATA: lv_pkt    TYPE string,
          lv_xstr   TYPE xstring,
          lo_list   TYPE REF TO zcl_abapgit_git_branch_list,
          ls_branch TYPE zif_abapgit_git_definitions=>ty_git_branch.

    lv_pkt = zcl_abapgit_git_utils=>pkt_string( |{ lc_sha1 } refs/heads/abc-feature{ cl_abap_char_utilities=>newline }| )
      && zcl_abapgit_git_utils=>pkt_string( |{ lc_sha2 } refs/heads/main{ cl_abap_char_utilities=>newline }| )
      && '0000'.
    lv_xstr = zcl_abapgit_convert=>string_to_xstring_utf8( lv_pkt ).

    CREATE OBJECT lo_list
      EXPORTING
        iv_data_v2 = lv_xstr.

    cl_abap_unit_assert=>assert_initial( lo_list->zif_abapgit_git_branch_list~get_head_symref( ) ).

    ls_branch = lo_list->zif_abapgit_git_branch_list~find_by_name( 'refs/heads/abc-feature' ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_branch-is_head
      exp = abap_false ).

    ls_branch = lo_list->zif_abapgit_git_branch_list~find_by_name( 'refs/heads/main' ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_branch-is_head
      exp = abap_false ).

  ENDMETHOD.

  METHOD parse_v2_utf8_ref_name.

    CONSTANTS lc_sha1 TYPE zif_abapgit_git_definitions=>ty_sha1 VALUE 'df564dcfcec1eef3af0af19c99d55cacd92b6458'.

    DATA: lv_umlaut TYPE string,
          lv_ref    TYPE string,
          lv_pkt    TYPE string,
          lv_xstr   TYPE xstring,
          lo_list   TYPE REF TO zcl_abapgit_git_branch_list,
          ls_branch TYPE zif_abapgit_git_definitions=>ty_git_branch.

    " UTF-8 for 'a-umlaut' (C3 A4) stays 7-bit ASCII clean in source
    lv_umlaut = zcl_abapgit_convert=>xstring_to_string_utf8( 'C3A4' ).
    lv_ref = |refs/heads/feat-{ lv_umlaut }|.

    lv_pkt = zcl_abapgit_git_utils=>pkt_string( |{ lc_sha1 } { lv_ref }{ cl_abap_char_utilities=>newline }| )
      && zcl_abapgit_git_utils=>pkt_string( |{ lc_sha1 } refs/heads/main{ cl_abap_char_utilities=>newline }| )
      && '0000'.
    lv_xstr = zcl_abapgit_convert=>string_to_xstring_utf8( lv_pkt ).

    CREATE OBJECT lo_list
      EXPORTING
        iv_data_v2 = lv_xstr.

    ls_branch = lo_list->zif_abapgit_git_branch_list~find_by_name( lv_ref ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_branch-sha1
      exp = lc_sha1 ).

    ls_branch = lo_list->zif_abapgit_git_branch_list~find_by_name( 'refs/heads/main' ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_branch-sha1
      exp = lc_sha1 ).

  ENDMETHOD.

ENDCLASS.
