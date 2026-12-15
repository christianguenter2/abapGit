CLASS zcl_abapgit_gitv2_porcelain DEFINITION
  PUBLIC
  CREATE PRIVATE
  GLOBAL FRIENDS zcl_abapgit_git_factory .

  PUBLIC SECTION.

    INTERFACES zif_abapgit_gitv2_porcelain.

  PROTECTED SECTION.
  PRIVATE SECTION.
    CLASS-METHODS send_command
      IMPORTING
        iv_url             TYPE string
        iv_command         TYPE string
        it_arguments       TYPE string_table OPTIONAL
      RETURNING
        VALUE(rv_response) TYPE xstring
      RAISING
        zcx_abapgit_exception.

    CLASS-METHODS decode_pack
      IMPORTING
        iv_xstring        TYPE xstring
      RETURNING
        VALUE(rt_objects) TYPE zif_abapgit_definitions=>ty_objects_tt
      RAISING
        zcx_abapgit_exception.

ENDCLASS.



CLASS zcl_abapgit_gitv2_porcelain IMPLEMENTATION.


  METHOD decode_pack.

    DATA lv_xstring TYPE xstring.
    DATA lv_pack    TYPE xstring.

    lv_xstring = iv_xstring.

    zcl_abapgit_gitv2_transport=>parse_pack(
      IMPORTING
        ev_pack = lv_pack
      CHANGING
        cv_data = lv_xstring ).

    IF lv_pack IS INITIAL.
      zcx_abapgit_exception=>raise( 'Response could not be parsed - empty pack returned.' ).
    ENDIF.

    rt_objects = zcl_abapgit_git_pack=>decode( lv_pack ).

  ENDMETHOD.


  METHOD send_command.

    DATA lo_client  TYPE REF TO zcl_abapgit_http_client.
    DATA ls_v2_caps TYPE zcl_abapgit_gitv2_transport=>ty_capabilities.
    DATA lv_closed  TYPE abap_bool.
    DATA lx_error   TYPE REF TO zcx_abapgit_exception.

    zcl_abapgit_gitv2_transport=>discover(
      EXPORTING
        iv_url    = iv_url
      IMPORTING
        eo_client = lo_client
        es_caps   = ls_v2_caps ).

    TRY.
        IF ls_v2_caps-supported = abap_false.
          zcx_abapgit_exception=>raise( 'Git protocol v2 is not supported by the server' ).
        ENDIF.

        rv_response = zcl_abapgit_gitv2_transport=>send_command(
          io_client    = lo_client
          iv_url       = iv_url
          iv_command   = iv_command
          it_arguments = it_arguments
          iv_close     = abap_true ).
        lv_closed = abap_true.
      CATCH zcx_abapgit_exception INTO lx_error.
        IF lv_closed = abap_false AND lo_client IS BOUND.
          lo_client->close( ).
        ENDIF.
        RAISE EXCEPTION lx_error.
    ENDTRY.

  ENDMETHOD.


  METHOD zif_abapgit_gitv2_porcelain~commits_last_days.
* including trees
    DATA lv_xstring   TYPE xstring.
    DATA lt_arguments TYPE string_table.
    DATA lv_argument  TYPE string.
    DATA lv_sha1      LIKE LINE OF it_sha1.


    ASSERT lines( it_sha1 ) > 0.
    ASSERT iv_days > 0.

    lv_argument = |deepen-since { zcl_abapgit_git_time=>get_unix_days_ago( iv_days ) }|.
    APPEND lv_argument TO lt_arguments.
    LOOP AT it_sha1 INTO lv_sha1.
      lv_argument = |want { lv_sha1 }|.
      APPEND lv_argument TO lt_arguments.
    ENDLOOP.
* 'filter object:type=commit' doesn't work on github
    APPEND 'filter blob:none' TO lt_arguments.
    APPEND 'no-progress' TO lt_arguments.
    APPEND 'done' TO lt_arguments.

    lv_xstring = send_command(
      iv_url       = iv_url
      iv_command   = |fetch|
      it_arguments = lt_arguments ).

    rt_objects = decode_pack( lv_xstring ).

  ENDMETHOD.


  METHOD zif_abapgit_gitv2_porcelain~fetch_blob.

    DATA lv_xstring   TYPE xstring.
    DATA lt_arguments TYPE string_table.
    DATA lv_argument  TYPE string.
    DATA lt_objects   TYPE zif_abapgit_definitions=>ty_objects_tt.
    DATA ls_object    LIKE LINE OF lt_objects.


    ASSERT iv_sha1 IS NOT INITIAL.

    lv_argument = |want { iv_sha1 }|.
    APPEND lv_argument TO lt_arguments.
    APPEND 'no-progress' TO lt_arguments.
    APPEND 'done' TO lt_arguments.

    lv_xstring = send_command(
      iv_url       = iv_url
      iv_command   = |fetch|
      it_arguments = lt_arguments ).

    lt_objects = decode_pack( lv_xstring ).
    IF lines( lt_objects ) <> 1.
      zcx_abapgit_exception=>raise( |Blob { iv_sha1 } not found in response.| ).
    ENDIF.

    READ TABLE lt_objects INTO ls_object INDEX 1.
    ASSERT sy-subrc = 0.
    rv_blob = ls_object-data.

  ENDMETHOD.


  METHOD zif_abapgit_gitv2_porcelain~fetch_blobs.

    DATA lv_xstring   TYPE xstring.
    DATA lt_arguments TYPE string_table.
    DATA lv_argument  TYPE string.
    DATA lv_sha1      LIKE LINE OF it_sha1.


    ASSERT lines( it_sha1 ) > 0.

    LOOP AT it_sha1 INTO lv_sha1.
      lv_argument = |want { lv_sha1 }|.
      APPEND lv_argument TO lt_arguments.
    ENDLOOP.
    APPEND 'no-progress' TO lt_arguments.
    APPEND 'done' TO lt_arguments.

    lv_xstring = send_command(
      iv_url       = iv_url
      iv_command   = |fetch|
      it_arguments = lt_arguments ).

    rt_objects = decode_pack( lv_xstring ).

  ENDMETHOD.


  METHOD zif_abapgit_gitv2_porcelain~list_branches.

    DATA lo_client   TYPE REF TO zcl_abapgit_http_client.
    DATA ls_v2_caps  TYPE zcl_abapgit_gitv2_transport=>ty_capabilities.
    DATA lt_prefixes TYPE string_table.
    DATA lv_closed   TYPE abap_bool.
    DATA lx_error    TYPE REF TO zcx_abapgit_exception.

    zcl_abapgit_gitv2_transport=>discover(
      EXPORTING
        iv_url    = iv_url
      IMPORTING
        eo_client = lo_client
        es_caps   = ls_v2_caps ).

    TRY.
        IF ls_v2_caps-supported = abap_false.
          zcx_abapgit_exception=>raise( 'Git protocol v2 is not supported by the server' ).
        ENDIF.

        IF iv_prefix IS NOT INITIAL.
          APPEND iv_prefix TO lt_prefixes.
        ENDIF.

        ro_list = zcl_abapgit_gitv2_transport=>ls_refs(
          io_client   = lo_client
          iv_url      = iv_url
          it_prefixes = lt_prefixes
          iv_close    = abap_true ).
        lv_closed = abap_true.
      CATCH zcx_abapgit_exception INTO lx_error.
        IF lv_closed = abap_false AND lo_client IS BOUND.
          lo_client->close( ).
        ENDIF.
        RAISE EXCEPTION lx_error.
    ENDTRY.

  ENDMETHOD.


  METHOD zif_abapgit_gitv2_porcelain~list_no_blobs.

    DATA lt_sha1    TYPE zif_abapgit_git_definitions=>ty_sha1_tt.
    DATA lt_objects TYPE zif_abapgit_definitions=>ty_objects_tt.

    ASSERT iv_sha1 IS NOT INITIAL.
    APPEND iv_sha1 TO lt_sha1.

    lt_objects = zif_abapgit_gitv2_porcelain~list_no_blobs_multi(
      iv_url  = iv_url
      it_sha1 = lt_sha1 ).

    rt_expanded = zcl_abapgit_git_objects=>full_tree(
      it_objects = lt_objects
      iv_parent  = iv_sha1 ).

  ENDMETHOD.


  METHOD zif_abapgit_gitv2_porcelain~list_no_blobs_multi.

    DATA lv_xstring   TYPE xstring.
    DATA lt_arguments TYPE string_table.
    DATA lv_argument  TYPE string.
    DATA lv_sha1      LIKE LINE OF it_sha1.


    ASSERT lines( it_sha1 ) > 0.

    APPEND 'deepen 1' TO lt_arguments.
    LOOP AT it_sha1 INTO lv_sha1.
      lv_argument = |want { lv_sha1 }|.
      APPEND lv_argument TO lt_arguments.
    ENDLOOP.
    APPEND 'filter blob:none' TO lt_arguments.
    APPEND 'no-progress' TO lt_arguments.
    APPEND 'done' TO lt_arguments.

    lv_xstring = send_command(
      iv_url       = iv_url
      iv_command   = |fetch|
      it_arguments = lt_arguments ).

    rt_objects = decode_pack( lv_xstring ).

  ENDMETHOD.
ENDCLASS.
