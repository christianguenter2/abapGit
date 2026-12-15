CLASS zcl_abapgit_gitv2_transport DEFINITION
  PUBLIC
  FINAL
  CREATE PRIVATE .

  PUBLIC SECTION.

    TYPES:
      BEGIN OF ty_capabilities,
        supported     TYPE abap_bool,
        ls_refs       TYPE abap_bool,
        fetch         TYPE abap_bool,
        fetch_shallow TYPE abap_bool,
        fetch_filter  TYPE abap_bool,
      END OF ty_capabilities .

    "! Gets the upload-pack advertisement (or a cached client for known v2 servers).
    "! es_caps-supported is only set when the server offers v2 with ls-refs and fetch;
    "! otherwise ev_v1_data holds a v1 advertisement.
    CLASS-METHODS discover
      IMPORTING
        !iv_url     TYPE string
      EXPORTING
        !eo_client  TYPE REF TO zcl_abapgit_http_client
        !es_caps    TYPE ty_capabilities
        !ev_v1_data TYPE string
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS fetch
      IMPORTING
        !io_client        TYPE REF TO zcl_abapgit_http_client
        !iv_url           TYPE string
        !is_caps          TYPE ty_capabilities
        !iv_deepen_level  TYPE i DEFAULT 0
        !iv_filter        TYPE string OPTIONAL
        !it_hashes        TYPE zif_abapgit_git_definitions=>ty_sha1_tt
      RETURNING
        VALUE(rt_objects) TYPE zif_abapgit_definitions=>ty_objects_tt
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS ls_refs
      IMPORTING
        !io_client            TYPE REF TO zcl_abapgit_http_client
        !iv_url               TYPE string
        !it_prefixes          TYPE string_table OPTIONAL
        !iv_close             TYPE abap_bool DEFAULT abap_true
      RETURNING
        VALUE(ri_branch_list) TYPE REF TO zif_abapgit_git_branch_list
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS parse_pack
      EXPORTING
        !ev_pack TYPE xstring
      CHANGING
        !cv_data TYPE xstring
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS send_command
      IMPORTING
        !io_client         TYPE REF TO zcl_abapgit_http_client
        !iv_url            TYPE string
        !iv_command        TYPE string
        !it_arguments      TYPE string_table OPTIONAL
        !iv_close          TYPE abap_bool DEFAULT abap_true
      RETURNING
        VALUE(rv_response) TYPE xstring
      RAISING
        zcx_abapgit_exception .

  PROTECTED SECTION.
  PRIVATE SECTION.

    TYPES:
      BEGIN OF ty_v2_cache,
        url       TYPE string,
        caps      TYPE ty_capabilities,
        no_direct TYPE abap_bool,
      END OF ty_v2_cache .

    " Usable v2 capabilities per URL for this session. Known v2 servers get their command without
    " the GET info/refs first, which saves a round trip per operation
    CLASS-DATA gt_v2_cache TYPE HASHED TABLE OF ty_v2_cache WITH UNIQUE KEY url .

    CONSTANTS c_service_upload      TYPE string VALUE 'upload' ##NO_TEXT.
    CONSTANTS c_protocol_header     TYPE string VALUE 'Git-Protocol' ##NO_TEXT.
    CONSTANTS c_protocol_v0         TYPE string VALUE 'version=0' ##NO_TEXT.
    CONSTANTS c_protocol_v2         TYPE string VALUE 'version=2' ##NO_TEXT.
    CONSTANTS c_flush_pkt           TYPE c LENGTH 4 VALUE '0000' ##NO_TEXT.
    CONSTANTS c_delim_pkt           TYPE c LENGTH 4 VALUE '0001' ##NO_TEXT.
    " With protocol v2, git http-backend leaves out the '# service=' pkt-line and starts with 'version 2'
    CONSTANTS c_advertisement_regex TYPE string VALUE '^[0-9a-f]{4}(#|version 2)' ##NO_TEXT.

    CLASS-METHODS build_request
      IMPORTING
        !iv_command    TYPE string
        !it_arguments  TYPE string_table OPTIONAL
      RETURNING
        VALUE(rv_data) TYPE xstring
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS get_request_uri
      IMPORTING
        !iv_url       TYPE string
      RETURNING
        VALUE(rv_uri) TYPE string
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS parse_capabilities
      IMPORTING
        !iv_data       TYPE string
      RETURNING
        VALUE(rs_caps) TYPE ty_capabilities
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS parse_hex4
      IMPORTING
        !iv_hex       TYPE clike
      RETURNING
        VALUE(rv_len) TYPE i .
    CLASS-METHODS request_advertisement
      IMPORTING
        !iv_url          TYPE string
        !iv_v2           TYPE abap_bool
      RETURNING
        VALUE(ro_client) TYPE REF TO zcl_abapgit_http_client
      RAISING
        zcx_abapgit_exception .
    CLASS-METHODS send_request
      IMPORTING
        !io_client     TYPE REF TO zcl_abapgit_http_client
        !iv_url        TYPE string
        !iv_request    TYPE xstring
        !iv_close      TYPE abap_bool
      RETURNING
        VALUE(rv_data) TYPE xstring
      RAISING
        zcx_abapgit_exception .
    "! A v2 command failed on a client from the cache: always get the advertisement first from now on
    CLASS-METHODS v2_direct_failed
      IMPORTING
        !iv_url TYPE string .
ENDCLASS.



CLASS zcl_abapgit_gitv2_transport IMPLEMENTATION.


  METHOD build_request.

    DATA: lv_pkt      TYPE string,
          lv_argument TYPE string.

    lv_pkt = zcl_abapgit_git_utils=>pkt_string( |command={ iv_command }{ cl_abap_char_utilities=>newline }| )
      && zcl_abapgit_git_utils=>pkt_string( |agent={ zcl_abapgit_http=>get_agent( ) }{ cl_abap_char_utilities=>newline }| ).

    IF lines( it_arguments ) > 0.
      lv_pkt = lv_pkt && c_delim_pkt.
      LOOP AT it_arguments INTO lv_argument.
        lv_pkt = lv_pkt && zcl_abapgit_git_utils=>pkt_string( lv_argument && cl_abap_char_utilities=>newline ).
      ENDLOOP.
    ENDIF.

    lv_pkt = lv_pkt && c_flush_pkt.

    rv_data = zcl_abapgit_convert=>string_to_xstring_utf8( lv_pkt ).

  ENDMETHOD.


  METHOD discover.

    DATA lv_data TYPE string.
    DATA ls_cache TYPE ty_v2_cache.

    FIELD-SYMBOLS <ls_cache> TYPE ty_v2_cache.

    CLEAR: eo_client, es_caps, ev_v1_data.

    READ TABLE gt_v2_cache ASSIGNING <ls_cache> WITH TABLE KEY url = iv_url.
    IF sy-subrc = 0 AND <ls_cache>-no_direct = abap_false.
      " Known v2 server: no GET, the caller's first v2 command is the first request
      eo_client = zcl_abapgit_http=>create_by_url(
        iv_url  = iv_url
        iv_send = abap_false ).
      es_caps = <ls_cache>-caps.
      RETURN.
    ENDIF.

    eo_client = request_advertisement(
      iv_url = iv_url
      iv_v2  = abap_true ).
    lv_data = eo_client->get_cdata( ).
    es_caps = parse_capabilities( lv_data ).

    IF es_caps-supported = abap_true
        AND ( es_caps-ls_refs = abap_false OR es_caps-fetch = abap_false ).
      " v2 without ls-refs or fetch is not usable. Ask again without the Git-Protocol header to get
      " a v1 advertisement, on a new client, so that the following POST is not sent as v2 either
      eo_client->close( ).
      CLEAR: eo_client, es_caps.
      eo_client = request_advertisement(
        iv_url = iv_url
        iv_v2  = abap_false ).
      lv_data = eo_client->get_cdata( ).
      IF parse_capabilities( lv_data )-supported = abap_true.
        eo_client->close( ).
        CLEAR eo_client.
        zcx_abapgit_exception=>raise( 'Git server offers protocol v2 only, without ls-refs or fetch' ).
      ENDIF.
      ev_v1_data = lv_data.
    ELSEIF es_caps-supported = abap_false.
      " Server answered v1 despite Git-Protocol: version=2; downgrade header for any subsequent v1 POST
      eo_client->set_header(
        iv_key   = c_protocol_header
        iv_value = c_protocol_v0 ).
      ev_v1_data = lv_data.
    ELSE.
      READ TABLE gt_v2_cache ASSIGNING <ls_cache> WITH TABLE KEY url = iv_url.
      IF sy-subrc = 0.
        <ls_cache>-caps = es_caps.
        IF eo_client->is_digest( ) = abap_true.
          <ls_cache>-no_direct = abap_true.
        ENDIF.
      ELSE.
        ls_cache-url       = iv_url.
        ls_cache-caps      = es_caps.
        ls_cache-no_direct = eo_client->is_digest( ).
        INSERT ls_cache INTO TABLE gt_v2_cache.
      ENDIF.
    ENDIF.

  ENDMETHOD.


  METHOD fetch.

    DATA: lt_arguments TYPE string_table,
          lt_hashes    TYPE zif_abapgit_git_definitions=>ty_sha1_tt,
          lv_hash      LIKE LINE OF it_hashes,
          lv_arg       TYPE string,
          lv_xstring   TYPE xstring,
          lv_pack      TYPE xstring.

    IF iv_deepen_level > 0 AND is_caps-fetch_shallow = abap_true.
      lv_arg = |deepen { iv_deepen_level }|.
      APPEND lv_arg TO lt_arguments.
    ENDIF.

    IF iv_filter IS NOT INITIAL AND is_caps-fetch_filter = abap_true.
      lv_arg = |filter { iv_filter }|.
      APPEND lv_arg TO lt_arguments.
    ENDIF.

    lt_hashes = it_hashes.
    SORT lt_hashes.
    DELETE ADJACENT DUPLICATES FROM lt_hashes.

    LOOP AT lt_hashes INTO lv_hash.
      lv_arg = |want { lv_hash }|.
      APPEND lv_arg TO lt_arguments.
    ENDLOOP.

    APPEND 'no-progress' TO lt_arguments.
    APPEND 'done' TO lt_arguments.

    lv_xstring = send_command(
      io_client    = io_client
      iv_url       = iv_url
      iv_command   = 'fetch'
      it_arguments = lt_arguments
      iv_close     = abap_true ).

    parse_pack(
      IMPORTING
        ev_pack = lv_pack
      CHANGING
        cv_data = lv_xstring ).

    IF lv_pack IS INITIAL.
      zcx_abapgit_exception=>raise( 'Response could not be parsed - empty pack returned.' ).
    ENDIF.

    rt_objects = zcl_abapgit_git_pack=>decode( lv_pack ).

  ENDMETHOD.


  METHOD get_request_uri.
    rv_uri = zcl_abapgit_url=>path_name( iv_url ) && |/info/refs?service=git-{ c_service_upload }-pack|.
  ENDMETHOD.


  METHOD ls_refs.

    DATA: lt_arguments      TYPE string_table,
          lv_prefix         TYPE string,
          lv_arg            TYPE string,
          lv_response       TYPE xstring,
          lv_has_prefix     TYPE abap_bool,
          lv_head_requested TYPE abap_bool.

    APPEND 'peel' TO lt_arguments.
    APPEND 'symrefs' TO lt_arguments.

    LOOP AT it_prefixes INTO lv_prefix.
      IF lv_prefix IS NOT INITIAL.
        lv_has_prefix = abap_true.
        IF lv_prefix = zif_abapgit_git_definitions=>c_head_name.
          lv_head_requested = abap_true.
        ENDIF.
        lv_arg = |ref-prefix { lv_prefix }|.
        APPEND lv_arg TO lt_arguments.
      ENDIF.
    ENDLOOP.

    " Without ref-prefix arguments the server lists all refs, HEAD included
    IF lv_has_prefix = abap_false.
      lv_head_requested = abap_true.
    ENDIF.

    lv_response = send_command(
      io_client    = io_client
      iv_url       = iv_url
      iv_command   = 'ls-refs'
      it_arguments = lt_arguments
      iv_close     = iv_close ).

    CREATE OBJECT ri_branch_list TYPE zcl_abapgit_git_branch_list
      EXPORTING
        iv_data_v2        = lv_response
        iv_head_requested = lv_head_requested.

  ENDMETHOD.


  METHOD parse_capabilities.

    CONSTANTS lc_hash_byte TYPE x LENGTH 1 VALUE '23'.       " '#'
    CONSTANTS lc_flush_hex TYPE x LENGTH 4 VALUE '30303030'. " '0000'

    DATA: lv_data        TYPE xstring,
          lv_total       TYPE i,
          lv_offset      TYPE i,
          lv_len         TYPE i,
          lv_hex4_x      TYPE xstring,
          lv_hex4        TYPE string,
          lv_payload_off TYPE i,
          lv_payload_len TYPE i,
          lv_payload     TYPE xstring,
          lv_line        TYPE string,
          lv_line_len    TYPE i,
          lv_last_off    TYPE i,
          lv_key         TYPE string,
          lv_val         TYPE string,
          lt_tokens      TYPE string_table,
          lv_token       TYPE string.

    lv_data = zcl_abapgit_convert=>string_to_xstring_utf8( iv_data ).
    lv_total = xstrlen( lv_data ).
    IF lv_total < 4.
      RETURN.
    ENDIF.

    " Skip the smart-HTTP service pkt-line (e.g. '001e# service=git-upload-pack\n') and its flush-pkt.
    " git http-backend sends neither with protocol v2 and starts directly with 'version 2'
    lv_hex4_x = lv_data(4).
    lv_hex4 = zcl_abapgit_convert=>xstring_to_string_utf8_raw( lv_hex4_x ).
    lv_len = parse_hex4( lv_hex4 ).
    IF lv_len > 4 AND lv_len <= lv_total AND lv_data+4(1) = lc_hash_byte.
      lv_offset = lv_len.
      IF lv_total - lv_offset >= 4 AND lv_data+lv_offset(4) = lc_flush_hex.
        lv_offset = lv_offset + 4.
      ENDIF.
    ENDIF.

    " Next pkt-line must be 'version 2' (with or without trailing LF)
    IF lv_total - lv_offset < 4.
      RETURN.
    ENDIF.

    lv_hex4_x = lv_data+lv_offset(4).
    lv_hex4 = zcl_abapgit_convert=>xstring_to_string_utf8_raw( lv_hex4_x ).
    lv_len = parse_hex4( lv_hex4 ).
    IF lv_len < 13 OR lv_offset + lv_len > lv_total.
      RETURN.
    ENDIF.

    lv_payload_off = lv_offset + 4.
    lv_payload_len = lv_len - 4.
    lv_payload = lv_data+lv_payload_off(lv_payload_len).
    lv_line = zcl_abapgit_convert=>xstring_to_string_utf8_raw( lv_payload ).
    lv_line_len = strlen( lv_line ).
    IF lv_line_len > 0.
      lv_last_off = lv_line_len - 1.
      IF lv_line+lv_last_off(1) = cl_abap_char_utilities=>newline.
        lv_line = lv_line(lv_last_off).
      ENDIF.
    ENDIF.

    IF lv_line <> 'version 2'.
      RETURN.
    ENDIF.

    rs_caps-supported = abap_true.
    lv_offset = lv_offset + lv_len.

    WHILE lv_total - lv_offset >= 4.
      lv_hex4_x = lv_data+lv_offset(4).
      lv_hex4 = zcl_abapgit_convert=>xstring_to_string_utf8_raw( lv_hex4_x ).
      lv_len = parse_hex4( lv_hex4 ).
      IF lv_len <= 0.
        EXIT.
      ELSEIF lv_len < 4 OR lv_offset + lv_len > lv_total.
        EXIT.
      ENDIF.

      lv_payload_off = lv_offset + 4.
      lv_payload_len = lv_len - 4.
      lv_offset = lv_offset + lv_len.

      IF lv_payload_len = 0.
        CONTINUE.
      ENDIF.

      lv_payload = lv_data+lv_payload_off(lv_payload_len).
      lv_line = zcl_abapgit_convert=>xstring_to_string_utf8_raw( lv_payload ).
      lv_line_len = strlen( lv_line ).
      IF lv_line_len > 0.
        lv_last_off = lv_line_len - 1.
        IF lv_line+lv_last_off(1) = cl_abap_char_utilities=>newline.
          lv_line = lv_line(lv_last_off).
        ENDIF.
      ENDIF.

      CLEAR: lv_key, lv_val.
      SPLIT lv_line AT '=' INTO lv_key lv_val.

      CASE lv_key.
        WHEN 'ls-refs'.
          rs_caps-ls_refs = abap_true.
        WHEN 'fetch'.
          rs_caps-fetch = abap_true.
          CLEAR lt_tokens.
          SPLIT lv_val AT space INTO TABLE lt_tokens.
          LOOP AT lt_tokens INTO lv_token.
            CASE lv_token.
              WHEN 'shallow'.
                rs_caps-fetch_shallow = abap_true.
              WHEN 'filter'.
                rs_caps-fetch_filter = abap_true.
            ENDCASE.
          ENDLOOP.
      ENDCASE.
    ENDWHILE.

  ENDMETHOD.


  METHOD parse_hex4.

    DATA: lv_char4 TYPE c LENGTH 4,
          lv_x     TYPE x LENGTH 2.

    rv_len = -1.
    IF strlen( iv_hex ) < 4.
      RETURN.
    ENDIF.

    lv_char4 = to_upper( iv_hex(4) ).
    IF lv_char4 CO '0123456789ABCDEF'.
      lv_x = lv_char4.
      rv_len = lv_x.
    ENDIF.

  ENDMETHOD.


  METHOD parse_pack.

    CONSTANTS: lc_band1      TYPE x LENGTH 1 VALUE '01',
               lc_band3      TYPE x LENGTH 1 VALUE '03',
               lc_err_prefix TYPE x LENGTH 4 VALUE '45525220'. " 'ERR '

    DATA: lv_offset      TYPE i,
          lv_total       TYPE i,
          lv_len         TYPE i,
          lv_payload_off TYPE i,
          lv_payload_len TYPE i,
          lv_data_off    TYPE i,
          lv_data_len    TYPE i,
          lv_hex4        TYPE xstring,
          lv_band        TYPE x LENGTH 1,
          lv_err_x       TYPE xstring,
          lv_err         TYPE string,
          lt_pack        TYPE STANDARD TABLE OF xstring WITH DEFAULT KEY,
          lv_chunk       TYPE xstring.

    CLEAR ev_pack.

    lv_total = xstrlen( cv_data ).
    lv_offset = 0.

    WHILE lv_total - lv_offset >= 4.
      lv_hex4 = cv_data+lv_offset(4).
      lv_len = zcl_abapgit_git_utils=>length_utf8_hex( lv_hex4 ).

      IF lv_len = 0 OR lv_len = 1 OR lv_len = 2.
        " flush-pkt (0000), delim-pkt (0001), response-end-pkt (0002)
        lv_offset = lv_offset + 4.
        CONTINUE.
      ELSEIF lv_len = 3.
        zcx_abapgit_exception=>raise( 'parse, invalid packet length' ).
      ELSEIF lv_len > lv_total - lv_offset.
        zcx_abapgit_exception=>raise( 'parse, string length too large' ).
      ENDIF.

      lv_payload_off = lv_offset + 4.
      lv_payload_len = lv_len - 4.
      lv_offset = lv_offset + lv_len.

      IF lv_payload_len >= 4 AND cv_data+lv_payload_off(4) = lc_err_prefix.
        lv_err_x = cv_data+lv_payload_off(lv_payload_len).
        lv_err = zcl_abapgit_convert=>xstring_to_string_utf8_raw( lv_err_x ).
        REPLACE ALL OCCURRENCES OF cl_abap_char_utilities=>newline IN lv_err WITH ` `.
        CONDENSE lv_err.
        zcx_abapgit_exception=>raise( |Git protocol error: { lv_err }| ).
      ENDIF.

      IF lv_payload_len > 1.
        lv_band = cv_data+lv_payload_off(1).
        lv_data_off = lv_payload_off + 1.
        lv_data_len = lv_payload_len - 1.

        IF lv_band = lc_band1.
          lv_chunk = cv_data+lv_data_off(lv_data_len).
          APPEND lv_chunk TO lt_pack.
        ELSEIF lv_band = lc_band3.
          lv_err_x = cv_data+lv_data_off(lv_data_len).
          lv_err = zcl_abapgit_convert=>xstring_to_string_utf8_raw( lv_err_x ).
          REPLACE ALL OCCURRENCES OF cl_abap_char_utilities=>newline IN lv_err WITH ` `.
          CONDENSE lv_err.
          zcx_abapgit_exception=>raise( |Git protocol error: { lv_err }| ).
        ENDIF.
      ENDIF.
    ENDWHILE.

    IF lv_offset >= lv_total.
      CLEAR cv_data.
    ELSE.
      cv_data = cv_data+lv_offset.
    ENDIF.

    CONCATENATE LINES OF lt_pack INTO ev_pack IN BYTE MODE.

  ENDMETHOD.


  METHOD request_advertisement.

    DATA: lt_headers TYPE zcl_abapgit_http=>ty_headers,
          ls_header  LIKE LINE OF lt_headers,
          lx_error   TYPE REF TO zcx_abapgit_exception.

    IF iv_v2 = abap_true.
      ls_header-key   = c_protocol_header.
      ls_header-value = c_protocol_v2.
      APPEND ls_header TO lt_headers.
    ENDIF.

    ls_header-key   = '~request_uri'.
    ls_header-value = get_request_uri( iv_url ).
    APPEND ls_header TO lt_headers.

    ro_client = zcl_abapgit_http=>create_by_url(
      iv_url     = iv_url
      it_headers = lt_headers ).

    TRY.
        ro_client->check_smart_response(
          iv_expected_content_type = |application/x-git-{ c_service_upload }-pack-advertisement|
          iv_content_regex         = c_advertisement_regex ).
      CATCH zcx_abapgit_exception INTO lx_error.
        ro_client->close( ).
        RAISE EXCEPTION lx_error.
    ENDTRY.

  ENDMETHOD.


  METHOD send_command.

    DATA: lv_request TYPE xstring,
          lv_direct  TYPE abap_bool,
          lo_client  TYPE REF TO zcl_abapgit_http_client,
          lx_error   TYPE REF TO zcx_abapgit_exception.

    lv_request = build_request(
      iv_command   = iv_command
      it_arguments = it_arguments ).

    " Client from the cache of known v2 servers, which skipped the GET info/refs
    lv_direct = boolc( io_client->is_request_sent( ) = abap_false ).

    TRY.
        rv_response = send_request(
          io_client  = io_client
          iv_url     = iv_url
          iv_request = lv_request
          iv_close   = iv_close ).
      CATCH zcx_abapgit_exception INTO lx_error.
        IF lv_direct = abap_false.
          RAISE EXCEPTION lx_error.
        ENDIF.

        " E.g. digest authentication or expired credentials, which only the GET handles.
        " Do the GET now, continue on its connection and send the command again
        v2_direct_failed( iv_url ).
        io_client->close( ).
        lo_client = request_advertisement(
          iv_url = iv_url
          iv_v2  = abap_true ).
        IF parse_capabilities( lo_client->get_cdata( ) )-supported = abap_false.
          lo_client->close( ).
          RAISE EXCEPTION lx_error.
        ENDIF.
        io_client->take_over( lo_client ).

        rv_response = send_request(
          io_client  = io_client
          iv_url     = iv_url
          iv_request = lv_request
          iv_close   = iv_close ).
    ENDTRY.

  ENDMETHOD.


  METHOD send_request.

    io_client->set_headers(
      iv_url     = iv_url
      iv_service = c_service_upload ).

    io_client->set_header(
      iv_key   = c_protocol_header
      iv_value = c_protocol_v2 ).

    rv_data = io_client->send_receive_data( iv_request ).

    io_client->check_smart_response(
      iv_expected_content_type = |application/x-git-{ c_service_upload }-pack-result|
      iv_content_regex         = '' ).

    IF iv_close = abap_true.
      io_client->close( ).
    ENDIF.

  ENDMETHOD.


  METHOD v2_direct_failed.

    FIELD-SYMBOLS <ls_cache> TYPE ty_v2_cache.

    " Keep the entry, but never skip the GET again for this URL, e.g. with digest authentication,
    " which needs the challenge of the GET
    READ TABLE gt_v2_cache ASSIGNING <ls_cache> WITH TABLE KEY url = iv_url.
    IF sy-subrc = 0.
      <ls_cache>-no_direct = abap_true.
    ENDIF.

  ENDMETHOD.
ENDCLASS.
