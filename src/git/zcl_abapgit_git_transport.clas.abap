CLASS zcl_abapgit_git_transport DEFINITION
  PUBLIC
  FINAL
  CREATE PUBLIC .

  PUBLIC SECTION.
    INTERFACES:
      zif_abapgit_git_transport.

* remote to local
    CLASS-METHODS upload_pack_by_branch
      IMPORTING
        !iv_url          TYPE string
        !iv_branch_name  TYPE string
        !iv_deepen_level TYPE i DEFAULT 1
        !it_branches     TYPE zif_abapgit_git_definitions=>ty_git_branch_list_tt OPTIONAL
        !iv_filter       TYPE string OPTIONAL
      EXPORTING
        !et_objects      TYPE zif_abapgit_definitions=>ty_objects_tt
        !ev_branch       TYPE zif_abapgit_git_definitions=>ty_sha1
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS upload_pack_by_commit
      IMPORTING
        !iv_url          TYPE string
        !iv_hash         TYPE zif_abapgit_git_definitions=>ty_sha1 OPTIONAL
        !iv_deepen_level TYPE i DEFAULT 0
        !iv_filter       TYPE string OPTIONAL
      EXPORTING
        !et_objects      TYPE zif_abapgit_definitions=>ty_objects_tt
        !ev_commit       TYPE zif_abapgit_git_definitions=>ty_sha1
      RAISING
        zcx_abapgit_exception .
* local to remote
    CLASS-METHODS receive_pack
      IMPORTING
        !iv_url         TYPE string
        !iv_old         TYPE zif_abapgit_git_definitions=>ty_sha1
        !iv_new         TYPE zif_abapgit_git_definitions=>ty_sha1
        !iv_branch_name TYPE string
        !iv_pack        TYPE xstring OPTIONAL
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS branches
      IMPORTING
        iv_url                TYPE string
        iv_prefix             TYPE string OPTIONAL
        it_prefixes           TYPE string_table OPTIONAL
      RETURNING
        VALUE(ri_branch_list) TYPE REF TO zif_abapgit_git_branch_list
      RAISING
        zcx_abapgit_exception .

  PROTECTED SECTION.
  PRIVATE SECTION.

    CONSTANTS:
      BEGIN OF c_service,
        receive TYPE string VALUE 'receive',                  "#EC NOTEXT
        upload  TYPE string VALUE 'upload',                   "#EC NOTEXT
      END OF c_service .

    CLASS-METHODS get_request_uri
      IMPORTING
        iv_url        TYPE string
        iv_service    TYPE string
      RETURNING
        VALUE(rv_uri) TYPE string
      RAISING
        zcx_abapgit_exception.

    CLASS-METHODS check_report_status
      IMPORTING
        !iv_string TYPE string
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS branch_list
      IMPORTING
        !iv_url         TYPE string
        !iv_service     TYPE string
      EXPORTING
        !eo_client      TYPE REF TO zcl_abapgit_http_client
        !ei_branch_list TYPE REF TO zif_abapgit_git_branch_list
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS find_branch
      IMPORTING
        !iv_url         TYPE string
        !iv_service     TYPE string
        !iv_branch_name TYPE string
      EXPORTING
        !eo_client      TYPE REF TO zcl_abapgit_http_client
        !ev_branch      TYPE zif_abapgit_git_definitions=>ty_sha1
        !ei_branch_list TYPE REF TO zif_abapgit_git_branch_list
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS parse
      EXPORTING
        !ev_pack TYPE xstring
      CHANGING
        !cv_data TYPE xstring
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS upload_pack
      IMPORTING
        !io_client        TYPE REF TO zcl_abapgit_http_client
        !iv_url           TYPE string
        !iv_deepen_level  TYPE i DEFAULT 0
        !it_hashes        TYPE zif_abapgit_git_definitions=>ty_sha1_tt
      RETURNING
        VALUE(rt_objects) TYPE zif_abapgit_definitions=>ty_objects_tt
      RAISING
        zcx_abapgit_exception .
ENDCLASS.



CLASS zcl_abapgit_git_transport IMPLEMENTATION.


  METHOD branches.

    " This method is kept for compatibility reasons
    ri_branch_list = zcl_abapgit_git_factory=>get_git_transport( )->branches(
      iv_url      = iv_url
      iv_prefix   = iv_prefix
      it_prefixes = it_prefixes ).

  ENDMETHOD.


  METHOD branch_list.

    CONSTANTS lc_content_regex TYPE string VALUE '^[0-9a-f]{4}#'.
    CONSTANTS lc_content_type  TYPE string VALUE 'application/x-git-<service>-pack-advertisement'.

    DATA lv_data                  TYPE string.
    DATA lv_expected_content_type TYPE string.
    DATA lt_headers               TYPE zcl_abapgit_http=>ty_headers.
    DATA ls_header                LIKE LINE OF lt_headers.

    ls_header-key   = '~request_uri'.
    ls_header-value = get_request_uri( iv_url     = iv_url
                                       iv_service = iv_service ).
    APPEND ls_header TO lt_headers.

    eo_client = zcl_abapgit_http=>create_by_url(
      iv_url     = iv_url
      it_headers = lt_headers ).

    lv_expected_content_type = lc_content_type.
    REPLACE '<service>' IN lv_expected_content_type WITH iv_service.

    eo_client->check_smart_response(
        iv_expected_content_type = lv_expected_content_type
        iv_content_regex         = lc_content_regex ).

    lv_data = eo_client->get_cdata( ).

    CREATE OBJECT ei_branch_list TYPE zcl_abapgit_git_branch_list
      EXPORTING
        iv_data = lv_data.

  ENDMETHOD.


  METHOD check_report_status.

    DATA:
      lv_string        TYPE string,
      lv_error         TYPE string,
      lv_unpack_status TYPE string,
      lv_unpack_code   TYPE string,
      lv_unpack_text   TYPE string,
      lv_commnd_status TYPE string,
      lv_commnd_code   TYPE string,
      lv_commnd_text   TYPE string.

    " Based on https://git-scm.com/docs/pack-protocol/2.2.3#_report_status
    lv_string = iv_string.

    IF lv_string = ''.
      lv_error = 'Unexpected empty reply'.
    ELSEIF strlen( lv_string ) < 4.
      lv_error = 'Missing pkt length for unpack status'.
    ELSE.
      lv_string = lv_string+4.
      SPLIT lv_string AT cl_abap_char_utilities=>newline INTO lv_unpack_status lv_string.
      SPLIT lv_unpack_status AT space INTO lv_unpack_text lv_unpack_code.

      IF lv_unpack_text <> 'unpack'.
        lv_error = 'Unexpected unpack status'.
      ELSEIF lv_unpack_code <> 'ok'.
        lv_error = |Unpack not ok ({ lv_unpack_code })|.
      ELSEIF lv_string = ''.
        lv_error = 'Unexpected command status'.
      ELSEIF strlen( lv_string ) < 4.
        lv_error = 'Missing pkt length for command status'.
      ELSE.
        lv_string = lv_string+4.
        SPLIT lv_string AT cl_abap_char_utilities=>newline INTO lv_commnd_status lv_string.
        SPLIT lv_commnd_status AT space INTO lv_commnd_code lv_commnd_text.

        IF lv_commnd_code <> 'ok'. "=ng
          " Some pre-defined error messages
          IF lv_commnd_text CP '*pre-receive hook declined*'.
            lv_error = 'Pre-receive hook declined'.
          ELSEIF lv_commnd_text CP '*protected branch hook declined*'.
            lv_error = 'Protected branch hook declined'.
          ELSEIF lv_commnd_text CP '*push declined due to email privacy*'.
            lv_error = 'Push declined due to email privacy'.
          ELSEIF lv_commnd_text CP '*funny refname*'.
            lv_error = 'Funny refname'.
          ELSEIF lv_commnd_text CP '*failed to update ref*'.
            lv_error = 'Failed to update ref'.
          ELSEIF lv_commnd_text CP '*missing necessary objects*'.
            lv_error = 'Missing necessary objects'.
          ELSEIF lv_commnd_text CP '*refusing to delete the current branch*'.
            lv_error = 'Branch delete not allowed'.
          ELSEIF lv_commnd_text CP '*cannot lock ref*reference already exists*'.
            lv_error = 'Branch already exists'.
          ELSEIF lv_commnd_text CP '*cannot lock ref*but expected*'.
            lv_error = 'Branch cannot be locked'.
          ELSEIF lv_commnd_text CP '*invalid committer*'.
            lv_error = 'Invalid committer'.
          ELSE.
            " Otherwise return full error message
            lv_error = lv_commnd_text.
          ENDIF.
        ELSEIF strlen( lv_string ) < 4.
          lv_error = 'Missing flush-pkt'.
        ELSEIF lv_string <> '0000' AND lv_string <> '00000000'.
          " We update only one reference at a time so this should be the end
          lv_error = 'Unexpected end of status (flush-pkt)'.
        ENDIF.
      ENDIF.
    ENDIF.

    IF lv_error IS NOT INITIAL.
      zcx_abapgit_exception=>raise( |Git protocol error: { lv_error }| ).
    ENDIF.

  ENDMETHOD.


  METHOD find_branch.

    CLEAR ev_branch.

    branch_list(
      EXPORTING
        iv_url          = iv_url
        iv_service      = iv_service
      IMPORTING
        eo_client       = eo_client
        ei_branch_list  = ei_branch_list ).

    IF ev_branch IS SUPPLIED.
      ev_branch = ei_branch_list->find_by_name( iv_branch_name )-sha1.
    ENDIF.

  ENDMETHOD.


  METHOD get_request_uri.
    rv_uri = zcl_abapgit_url=>path_name( iv_url ) && |/info/refs?service=git-{ iv_service }-pack|.
  ENDMETHOD.


  METHOD parse.

    zcl_abapgit_gitv2_transport=>parse_pack(
      IMPORTING
        ev_pack = ev_pack
      CHANGING
        cv_data = cv_data ).

  ENDMETHOD.


  METHOD receive_pack.

    DATA: lo_client   TYPE REF TO zcl_abapgit_http_client,
          lv_cmd_pkt  TYPE string,
          lv_line     TYPE string,
          lv_tmp      TYPE xstring,
          lv_xstring  TYPE xstring,
          lv_string   TYPE string,
          lv_cap_list TYPE string,
          lv_buffer   TYPE string.


    find_branch(
      EXPORTING
        iv_url         = iv_url
        iv_service     = c_service-receive
        iv_branch_name = iv_branch_name
      IMPORTING
        eo_client      = lo_client ).

    lo_client->set_headers(
      iv_url     = iv_url
      iv_service = c_service-receive ).

    lv_cap_list = 'report-status'.

    lv_line = iv_old &&
              ` ` &&
              iv_new &&
              ` ` &&
              iv_branch_name &&
              zcl_abapgit_git_utils=>get_null( ) &&
              ` ` &&
              lv_cap_list &&
              cl_abap_char_utilities=>newline.
    lv_cmd_pkt = zcl_abapgit_git_utils=>pkt_string( lv_line ).

    lv_buffer = lv_cmd_pkt && '0000'.
    lv_tmp = zcl_abapgit_convert=>string_to_xstring_utf8( lv_buffer ).

    CONCATENATE lv_tmp iv_pack INTO lv_xstring IN BYTE MODE.

    lv_xstring = lo_client->send_receive_close( lv_xstring ).

    lv_string = zcl_abapgit_convert=>xstring_to_string_utf8_raw( lv_xstring ).

    check_report_status( lv_string ).

  ENDMETHOD.


  METHOD upload_pack.

    DATA: lv_capa    TYPE string,
          lv_line    TYPE string,
          lv_buffer  TYPE string,
          lv_xstring TYPE xstring,
          lv_pack    TYPE xstring.

    FIELD-SYMBOLS: <lv_hash> LIKE LINE OF it_hashes.


    io_client->set_headers( iv_url     = iv_url
                            iv_service = c_service-upload ).

    LOOP AT it_hashes FROM 1 ASSIGNING <lv_hash>.
      IF sy-tabix = 1.
        lv_capa = 'side-band-64k no-progress multi_ack'.
        lv_line = 'want' && ` ` && <lv_hash>
          && ` ` && lv_capa && cl_abap_char_utilities=>newline.
      ELSE.
        lv_line = 'want' && ` ` && <lv_hash>
          && cl_abap_char_utilities=>newline.
      ENDIF.
      lv_buffer = lv_buffer && zcl_abapgit_git_utils=>pkt_string( lv_line ).
    ENDLOOP.

    IF iv_deepen_level > 0.
      lv_buffer = lv_buffer && zcl_abapgit_git_utils=>pkt_string( |deepen { iv_deepen_level }| &&
        cl_abap_char_utilities=>newline ).
    ENDIF.

    lv_buffer = lv_buffer
             && '0000'
             && '0009done' && cl_abap_char_utilities=>newline.

    lv_xstring = io_client->send_receive_close( zcl_abapgit_convert=>string_to_xstring_utf8( lv_buffer ) ).

    parse( IMPORTING ev_pack = lv_pack
           CHANGING  cv_data = lv_xstring ).

    IF lv_pack IS INITIAL.
      zcx_abapgit_exception=>raise( 'Response could not be parsed - empty pack returned.' ).
    ENDIF.

    rt_objects = zcl_abapgit_git_pack=>decode( lv_pack ).

  ENDMETHOD.


  METHOD upload_pack_by_branch.

    DATA: lo_client      TYPE REF TO zcl_abapgit_http_client,
          ls_v2_caps     TYPE zcl_abapgit_gitv2_transport=>ty_capabilities,
          lv_v1_data     TYPE string,
          li_branch_list TYPE REF TO zif_abapgit_git_branch_list,
          lt_prefixes    TYPE string_table,
          lt_hashes      TYPE zif_abapgit_git_definitions=>ty_sha1_tt,
          lv_closed      TYPE abap_bool,
          lx_error       TYPE REF TO zcx_abapgit_exception.

    FIELD-SYMBOLS: <ls_branch> LIKE LINE OF it_branches.


    CLEAR: et_objects,
           ev_branch.

    zcl_abapgit_gitv2_transport=>discover(
      EXPORTING
        iv_url     = iv_url
      IMPORTING
        eo_client  = lo_client
        es_caps    = ls_v2_caps
        ev_v1_data = lv_v1_data ).

    TRY.
        IF ls_v2_caps-supported = abap_true.

          IF it_branches IS INITIAL OR ev_branch IS SUPPLIED.
            APPEND zcl_abapgit_git_tag=>remove_peel( iv_branch_name ) TO lt_prefixes.
            li_branch_list = zcl_abapgit_gitv2_transport=>ls_refs(
              io_client   = lo_client
              iv_url      = iv_url
              it_prefixes = lt_prefixes
              iv_close    = abap_false ).
            ev_branch = li_branch_list->find_by_name( iv_branch_name )-sha1.
          ENDIF.

          IF it_branches IS INITIAL.
            APPEND ev_branch TO lt_hashes.
          ELSE.
            LOOP AT it_branches ASSIGNING <ls_branch>.
              APPEND <ls_branch>-sha1 TO lt_hashes.
            ENDLOOP.
          ENDIF.

          et_objects = zcl_abapgit_gitv2_transport=>fetch(
            io_client       = lo_client
            iv_url          = iv_url
            is_caps         = ls_v2_caps
            iv_deepen_level = iv_deepen_level
            iv_filter       = iv_filter
            it_hashes       = lt_hashes ).
          lv_closed = abap_true.

        ELSE.

          CREATE OBJECT li_branch_list TYPE zcl_abapgit_git_branch_list
            EXPORTING
              iv_data = lv_v1_data.

          ev_branch = li_branch_list->find_by_name( iv_branch_name )-sha1.

          IF it_branches IS INITIAL.
            APPEND ev_branch TO lt_hashes.
          ELSE.
            LOOP AT it_branches ASSIGNING <ls_branch>.
              APPEND <ls_branch>-sha1 TO lt_hashes.
            ENDLOOP.
          ENDIF.

          et_objects = upload_pack(
            io_client       = lo_client
            iv_url          = iv_url
            iv_deepen_level = iv_deepen_level
            it_hashes       = lt_hashes ).
          lv_closed = abap_true.

        ENDIF.
      CATCH zcx_abapgit_exception INTO lx_error.
        IF lv_closed = abap_false AND lo_client IS BOUND.
          lo_client->close( ).
        ENDIF.
        RAISE EXCEPTION lx_error.
    ENDTRY.

  ENDMETHOD.


  METHOD upload_pack_by_commit.

    DATA: lo_client  TYPE REF TO zcl_abapgit_http_client,
          ls_v2_caps TYPE zcl_abapgit_gitv2_transport=>ty_capabilities,
          lt_hashes  TYPE zif_abapgit_git_definitions=>ty_sha1_tt,
          lv_closed  TYPE abap_bool,
          lx_error   TYPE REF TO zcx_abapgit_exception.

    CLEAR: et_objects,
           ev_commit.

    APPEND iv_hash TO lt_hashes.
    ev_commit = iv_hash.

    zcl_abapgit_gitv2_transport=>discover(
      EXPORTING
        iv_url    = iv_url
      IMPORTING
        eo_client = lo_client
        es_caps   = ls_v2_caps ).

    TRY.
        IF ls_v2_caps-supported = abap_true.
          et_objects = zcl_abapgit_gitv2_transport=>fetch(
            io_client       = lo_client
            iv_url          = iv_url
            is_caps         = ls_v2_caps
            iv_deepen_level = iv_deepen_level
            iv_filter       = iv_filter
            it_hashes       = lt_hashes ).
          lv_closed = abap_true.
        ELSE.
          et_objects = upload_pack(
            io_client       = lo_client
            iv_url          = iv_url
            iv_deepen_level = iv_deepen_level
            it_hashes       = lt_hashes ).
          lv_closed = abap_true.
        ENDIF.
      CATCH zcx_abapgit_exception INTO lx_error.
        IF lv_closed = abap_false AND lo_client IS BOUND.
          lo_client->close( ).
        ENDIF.
        RAISE EXCEPTION lx_error.
    ENDTRY.

  ENDMETHOD.


  METHOD zif_abapgit_git_transport~branches.

    DATA: lo_client   TYPE REF TO zcl_abapgit_http_client,
          ls_v2_caps  TYPE zcl_abapgit_gitv2_transport=>ty_capabilities,
          lv_v1_data  TYPE string,
          lt_prefixes TYPE string_table,
          lv_closed   TYPE abap_bool,
          lx_error    TYPE REF TO zcx_abapgit_exception.

    zcl_abapgit_gitv2_transport=>discover(
      EXPORTING
        iv_url     = iv_url
      IMPORTING
        eo_client  = lo_client
        es_caps    = ls_v2_caps
        ev_v1_data = lv_v1_data ).

    TRY.
        IF ls_v2_caps-supported = abap_true.
          lt_prefixes = it_prefixes.
          IF iv_prefix IS NOT INITIAL.
            APPEND iv_prefix TO lt_prefixes.
          ENDIF.
          IF lt_prefixes IS INITIAL.
            APPEND zif_abapgit_git_definitions=>c_head_name TO lt_prefixes.
            APPEND zif_abapgit_git_definitions=>c_git_branch-heads_prefix TO lt_prefixes.
            APPEND zif_abapgit_git_definitions=>c_git_branch-tags_prefix TO lt_prefixes.
          ENDIF.

          ri_branch_list = zcl_abapgit_gitv2_transport=>ls_refs(
            io_client   = lo_client
            iv_url      = iv_url
            it_prefixes = lt_prefixes
            iv_close    = abap_true ).
          lv_closed = abap_true.
        ELSE.
          lo_client->close( ).
          lv_closed = abap_true.
          CREATE OBJECT ri_branch_list TYPE zcl_abapgit_git_branch_list
            EXPORTING
              iv_data = lv_v1_data.
        ENDIF.
      CATCH zcx_abapgit_exception INTO lx_error.
        IF lv_closed = abap_false AND lo_client IS BOUND.
          lo_client->close( ).
        ENDIF.
        RAISE EXCEPTION lx_error.
    ENDTRY.

  ENDMETHOD.
ENDCLASS.
