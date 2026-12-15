CLASS ltcl_gitv2_transport DEFINITION DEFERRED.
CLASS zcl_abapgit_gitv2_transport DEFINITION LOCAL FRIENDS ltcl_gitv2_transport.

CLASS ltcl_gitv2_transport DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.

  PRIVATE SECTION.
    CONSTANTS c_test_cache_url TYPE string VALUE 'https://example.org/unit-test/v2-cache.git'.

    METHODS:
      teardown,
      parse_v2_fetch_pack FOR TESTING RAISING cx_static_check,
      parse_sideband_error FOR TESTING RAISING cx_static_check,
      parse_err_pkt FOR TESTING RAISING cx_static_check,
      parse_v2_caps_github FOR TESTING RAISING cx_static_check,
      parse_v2_caps_minimal FOR TESTING RAISING cx_static_check,
      parse_v2_caps_v1_fallback FOR TESTING RAISING cx_static_check,
      parse_v2_caps_http_backend FOR TESTING RAISING cx_static_check,
      parse_v2_caps_utf8 FOR TESTING RAISING cx_static_check,
      parse_v2_caps_err FOR TESTING RAISING cx_static_check,
      advertisement_regex FOR TESTING RAISING cx_static_check,
      v2_cache_direct_failed FOR TESTING RAISING cx_static_check,
      build_request_no_args FOR TESTING RAISING cx_static_check,
      build_request_with_args FOR TESTING RAISING cx_static_check.

ENDCLASS.

CLASS ltcl_gitv2_transport IMPLEMENTATION.

  METHOD teardown.
    DELETE TABLE zcl_abapgit_gitv2_transport=>gt_v2_cache WITH TABLE KEY url = c_test_cache_url.
  ENDMETHOD.

  METHOD parse_v2_fetch_pack.

    DATA: lv_data   TYPE xstring,
          lv_pack   TYPE xstring,
          lv_exp    TYPE xstring,
          lv_hdr    TYPE string,
          lv_chunk1 TYPE xstring,
          lv_chunk2 TYPE xstring,
          lv_prog   TYPE xstring,
          lv_flush  TYPE xstring.

    lv_hdr = zcl_abapgit_git_utils=>pkt_string( |shallow-info{ cl_abap_char_utilities=>newline }| )
      && zcl_abapgit_git_utils=>pkt_string( |shallow df564dcfcec1eef3af0af19c99d55cacd92b6458| )
      && '0001'
      && zcl_abapgit_git_utils=>pkt_string( |packfile{ cl_abap_char_utilities=>newline }| ).

    " band 2 progress packet (total len = 4 + 1 + 4 = 9 = 0009)
    lv_prog = '3030303902696E666F'.
    " band 1 pack chunk 1: 'PACK' (total len = 4 + 1 + 4 = 9 = 0009)
    lv_chunk1 = '30303039015041434B'.
    " band 1 pack chunk 2: 00000002 (total len = 4 + 1 + 4 = 9 = 0009)
    lv_chunk2 = '303030390100000002'.
    " response-end (0002) + flush (0000)
    lv_flush = '3030303230303030'.

    lv_data = zcl_abapgit_convert=>string_to_xstring_utf8( lv_hdr ).
    CONCATENATE lv_data lv_prog lv_chunk1 lv_chunk2 lv_flush INTO lv_data IN BYTE MODE.

    zcl_abapgit_gitv2_transport=>parse_pack(
      IMPORTING
        ev_pack = lv_pack
      CHANGING
        cv_data = lv_data ).

    cl_abap_unit_assert=>assert_equals(
      act = xstrlen( lv_data )
      exp = 0 ).

    lv_exp = '5041434B00000002'.
    cl_abap_unit_assert=>assert_equals(
      act = lv_pack
      exp = lv_exp ).

  ENDMETHOD.

  METHOD parse_sideband_error.

    DATA: lv_data  TYPE xstring,
          lv_pack  TYPE xstring,
          lx_error TYPE REF TO zcx_abapgit_exception.

    " 0016 + 0x03 + 'fatal: bad object\n' (4 + 1 + 17 = 22 = 0x0016)
    lv_data = '3030313603666174616C3A20626164206F626A656374'.

    TRY.
        zcl_abapgit_gitv2_transport=>parse_pack(
          IMPORTING
            ev_pack = lv_pack
          CHANGING
            cv_data = lv_data ).
        cl_abap_unit_assert=>fail( ).
      CATCH zcx_abapgit_exception INTO lx_error.
        cl_abap_unit_assert=>assert_char_cp(
          act = lx_error->get_text( )
          exp = '*fatal: bad object*' ).
    ENDTRY.

  ENDMETHOD.

  METHOD parse_err_pkt.

    DATA: lv_data  TYPE xstring,
          lv_pack  TYPE xstring,
          lv_pkt   TYPE string,
          lx_error TYPE REF TO zcx_abapgit_exception.

    lv_pkt = zcl_abapgit_git_utils=>pkt_string( |ERR access denied{ cl_abap_char_utilities=>newline }| ) && '0000'.
    lv_data = zcl_abapgit_convert=>string_to_xstring_utf8( lv_pkt ).

    TRY.
        zcl_abapgit_gitv2_transport=>parse_pack(
          IMPORTING
            ev_pack = lv_pack
          CHANGING
            cv_data = lv_data ).
        cl_abap_unit_assert=>fail( ).
      CATCH zcx_abapgit_exception INTO lx_error.
        cl_abap_unit_assert=>assert_char_cp(
          act = lx_error->get_text( )
          exp = '*ERR access denied*' ).
    ENDTRY.

  ENDMETHOD.

  METHOD parse_v2_caps_github.

    DATA: lv_data TYPE string,
          ls_caps TYPE zcl_abapgit_gitv2_transport=>ty_capabilities.

    lv_data = zcl_abapgit_git_utils=>pkt_string( |# service=git-upload-pack{ cl_abap_char_utilities=>newline }| )
      && '0000'
      && zcl_abapgit_git_utils=>pkt_string( |version 2{ cl_abap_char_utilities=>newline }| )
      && zcl_abapgit_git_utils=>pkt_string( |agent=git/github-1f03c1f1bb0b-Linux{ cl_abap_char_utilities=>newline }| )
      && zcl_abapgit_git_utils=>pkt_string( |ls-refs=unborn{ cl_abap_char_utilities=>newline }| )
      && zcl_abapgit_git_utils=>pkt_string( |fetch=shallow wait-for-done filter{ cl_abap_char_utilities=>newline }| )
      && zcl_abapgit_git_utils=>pkt_string( |object-format=sha1{ cl_abap_char_utilities=>newline }| )
      && '0000'.

    ls_caps = zcl_abapgit_gitv2_transport=>parse_capabilities( lv_data ).

    cl_abap_unit_assert=>assert_equals(
      act = ls_caps-supported
      exp = abap_true ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_caps-ls_refs
      exp = abap_true ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_caps-fetch
      exp = abap_true ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_caps-fetch_shallow
      exp = abap_true ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_caps-fetch_filter
      exp = abap_true ).

  ENDMETHOD.

  METHOD parse_v2_caps_minimal.

    DATA: lv_data TYPE string,
          ls_caps TYPE zcl_abapgit_gitv2_transport=>ty_capabilities.

    " No trailing LF on packets, minimal ls-refs and fetch without sub-capabilities
    lv_data = zcl_abapgit_git_utils=>pkt_string( '# service=git-upload-pack' )
      && '0000'
      && zcl_abapgit_git_utils=>pkt_string( 'version 2' )
      && zcl_abapgit_git_utils=>pkt_string( 'ls-refs' )
      && zcl_abapgit_git_utils=>pkt_string( 'fetch' )
      && '0000'.

    ls_caps = zcl_abapgit_gitv2_transport=>parse_capabilities( lv_data ).

    cl_abap_unit_assert=>assert_equals(
      act = ls_caps-supported
      exp = abap_true ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_caps-ls_refs
      exp = abap_true ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_caps-fetch
      exp = abap_true ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_caps-fetch_shallow
      exp = abap_false ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_caps-fetch_filter
      exp = abap_false ).

  ENDMETHOD.

  METHOD parse_v2_caps_v1_fallback.

    DATA: lv_data TYPE string,
          ls_caps TYPE zcl_abapgit_gitv2_transport=>ty_capabilities.

    lv_data = |001e# service=git-upload-pack{ cl_abap_char_utilities=>newline }|
      && |0000003df9ec23d6d935aa7dc26ee141c7b46feed9d4685e refs/heads/main{ cl_abap_char_utilities=>newline }|
      && |0000|.

    ls_caps = zcl_abapgit_gitv2_transport=>parse_capabilities( lv_data ).

    cl_abap_unit_assert=>assert_equals(
      act = ls_caps-supported
      exp = abap_false ).

  ENDMETHOD.

  METHOD parse_v2_caps_http_backend.

    " git http-backend sends no '# service=' pkt-line and no flush-pkt with protocol v2
    DATA: lv_data TYPE string,
          ls_caps TYPE zcl_abapgit_gitv2_transport=>ty_capabilities.

    lv_data = zcl_abapgit_git_utils=>pkt_string( |version 2{ cl_abap_char_utilities=>newline }| )
      && zcl_abapgit_git_utils=>pkt_string( |agent=git/2.56.1-Linux{ cl_abap_char_utilities=>newline }| )
      && zcl_abapgit_git_utils=>pkt_string( |ls-refs=unborn{ cl_abap_char_utilities=>newline }| )
      && zcl_abapgit_git_utils=>pkt_string( |fetch=shallow wait-for-done{ cl_abap_char_utilities=>newline }| )
      && zcl_abapgit_git_utils=>pkt_string( |server-option{ cl_abap_char_utilities=>newline }| )
      && zcl_abapgit_git_utils=>pkt_string( |object-format=sha1{ cl_abap_char_utilities=>newline }| )
      && '0000'.

    ls_caps = zcl_abapgit_gitv2_transport=>parse_capabilities( lv_data ).

    cl_abap_unit_assert=>assert_equals(
      act = ls_caps-supported
      exp = abap_true ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_caps-ls_refs
      exp = abap_true ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_caps-fetch
      exp = abap_true ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_caps-fetch_shallow
      exp = abap_true ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_caps-fetch_filter
      exp = abap_false ).

  ENDMETHOD.

  METHOD parse_v2_caps_utf8.

    DATA: lv_umlaut_x TYPE xstring VALUE 'C3BC',
          lv_umlaut   TYPE string,
          lv_data     TYPE string,
          ls_caps     TYPE zcl_abapgit_gitv2_transport=>ty_capabilities.

    " Multi-byte UTF-8 character (U+00FC = 2 UTF-8 bytes, 1 UTF-16 char) in agent capability
    lv_umlaut = zcl_abapgit_convert=>xstring_to_string_utf8_raw( lv_umlaut_x ).
    lv_data = zcl_abapgit_git_utils=>pkt_string( |# service=git-upload-pack{ cl_abap_char_utilities=>newline }| )
      && '0000'
      && zcl_abapgit_git_utils=>pkt_string( |version 2{ cl_abap_char_utilities=>newline }| )
      && zcl_abapgit_git_utils=>pkt_string( |agent=git/2.40-m{ lv_umlaut }nchen{ cl_abap_char_utilities=>newline }| )
      && zcl_abapgit_git_utils=>pkt_string( |ls-refs{ cl_abap_char_utilities=>newline }| )
      && zcl_abapgit_git_utils=>pkt_string( |fetch=shallow filter{ cl_abap_char_utilities=>newline }| )
      && '0000'.

    ls_caps = zcl_abapgit_gitv2_transport=>parse_capabilities( lv_data ).

    cl_abap_unit_assert=>assert_equals(
      act = ls_caps-supported
      exp = abap_true ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_caps-ls_refs
      exp = abap_true ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_caps-fetch
      exp = abap_true ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_caps-fetch_shallow
      exp = abap_true ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_caps-fetch_filter
      exp = abap_true ).

  ENDMETHOD.

  METHOD parse_v2_caps_err.

    DATA: lv_data TYPE string,
          ls_caps TYPE zcl_abapgit_gitv2_transport=>ty_capabilities.

    lv_data = |001e# service=git-upload-pack{ cl_abap_char_utilities=>newline }|
      && |0000001aERR CAPTCHA required{ cl_abap_char_utilities=>newline }|.

    ls_caps = zcl_abapgit_gitv2_transport=>parse_capabilities( lv_data ).

    cl_abap_unit_assert=>assert_equals(
      act = ls_caps-supported
      exp = abap_false ).

  ENDMETHOD.

  METHOD advertisement_regex.

    DATA lv_data TYPE string.

    " v1 and v2 with service pkt-line (GitHub)
    lv_data = |001e# service=git-upload-pack{ cl_abap_char_utilities=>newline }0000|.
    FIND REGEX zcl_abapgit_gitv2_transport=>c_advertisement_regex IN lv_data ##REGEX_POSIX.
    cl_abap_unit_assert=>assert_subrc( exp = 0 ).

    " v2 from git http-backend
    lv_data = |000eversion 2{ cl_abap_char_utilities=>newline }0013ls-refs=unborn|.
    FIND REGEX zcl_abapgit_gitv2_transport=>c_advertisement_regex IN lv_data ##REGEX_POSIX.
    cl_abap_unit_assert=>assert_subrc( exp = 0 ).

    " HTML login page
    lv_data = |<html><body>Login</body></html>|.
    FIND REGEX zcl_abapgit_gitv2_transport=>c_advertisement_regex IN lv_data ##REGEX_POSIX.
    cl_abap_unit_assert=>assert_subrc( exp = 4 ).

  ENDMETHOD.

  METHOD v2_cache_direct_failed.

    DATA ls_cache TYPE zcl_abapgit_gitv2_transport=>ty_v2_cache.

    ls_cache-url = c_test_cache_url.
    ls_cache-caps-supported = abap_true.
    ls_cache-caps-ls_refs = abap_true.
    ls_cache-caps-fetch = abap_true.
    INSERT ls_cache INTO TABLE zcl_abapgit_gitv2_transport=>gt_v2_cache.

    " Unknown URL: nothing happens
    zcl_abapgit_gitv2_transport=>v2_direct_failed( 'https://example.org/unit-test/unknown.git' ).

    zcl_abapgit_gitv2_transport=>v2_direct_failed( c_test_cache_url ).

    READ TABLE zcl_abapgit_gitv2_transport=>gt_v2_cache INTO ls_cache WITH TABLE KEY url = c_test_cache_url.
    cl_abap_unit_assert=>assert_subrc( exp = 0 ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_cache-no_direct
      exp = abap_true ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_cache-caps-supported
      exp = abap_true ).

  ENDMETHOD.

  METHOD build_request_no_args.

    DATA: lv_req TYPE xstring,
          lv_str TYPE string,
          lv_exp TYPE string.

    lv_req = zcl_abapgit_gitv2_transport=>build_request( 'ls-refs' ).
    lv_str = zcl_abapgit_convert=>xstring_to_string_utf8_raw( lv_req ).

    lv_exp = zcl_abapgit_git_utils=>pkt_string( |command=ls-refs{ cl_abap_char_utilities=>newline }| )
      && zcl_abapgit_git_utils=>pkt_string( |agent={ zcl_abapgit_http=>get_agent( ) }{ cl_abap_char_utilities=>newline }| )
      && '0000'.

    cl_abap_unit_assert=>assert_equals(
      act = lv_str
      exp = lv_exp ).

  ENDMETHOD.

  METHOD build_request_with_args.

    DATA: lt_args TYPE string_table,
          lv_req  TYPE xstring,
          lv_str  TYPE string,
          lv_exp  TYPE string.

    APPEND 'peel' TO lt_args.
    APPEND 'symrefs' TO lt_args.
    APPEND 'ref-prefix refs/heads/' TO lt_args.

    lv_req = zcl_abapgit_gitv2_transport=>build_request(
      iv_command   = 'ls-refs'
      it_arguments = lt_args ).
    lv_str = zcl_abapgit_convert=>xstring_to_string_utf8_raw( lv_req ).

    lv_exp = zcl_abapgit_git_utils=>pkt_string( |command=ls-refs{ cl_abap_char_utilities=>newline }| )
      && zcl_abapgit_git_utils=>pkt_string( |agent={ zcl_abapgit_http=>get_agent( ) }{ cl_abap_char_utilities=>newline }| )
      && '0001'
      && zcl_abapgit_git_utils=>pkt_string( |peel{ cl_abap_char_utilities=>newline }| )
      && zcl_abapgit_git_utils=>pkt_string( |symrefs{ cl_abap_char_utilities=>newline }| )
      && zcl_abapgit_git_utils=>pkt_string( |ref-prefix refs/heads/{ cl_abap_char_utilities=>newline }| )
      && '0000'.

    cl_abap_unit_assert=>assert_equals(
      act = lv_str
      exp = lv_exp ).

  ENDMETHOD.

ENDCLASS.
