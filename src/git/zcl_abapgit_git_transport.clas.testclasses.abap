CLASS ltcl_git_transport DEFINITION DEFERRED.
CLASS zcl_abapgit_git_transport DEFINITION LOCAL FRIENDS ltcl_git_transport.

CLASS ltcl_git_transport DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.

  PRIVATE SECTION.
    CONSTANTS c_test_cache_url TYPE string VALUE 'https://example.org/unit-test/v2-cache.git'.

    METHODS:
      teardown,
      all_ok FOR TESTING RAISING cx_static_check,
      unpack_error FOR TESTING RAISING cx_static_check,
      command_error FOR TESTING RAISING cx_static_check,
      flush_error FOR TESTING RAISING cx_static_check,
      parse FOR TESTING RAISING cx_static_check,
      parse_v2_fetch_pack FOR TESTING RAISING cx_static_check,
      parse_sideband_error FOR TESTING RAISING cx_static_check,
      parse_err_pkt FOR TESTING RAISING cx_static_check,
      parse_v2_caps_github FOR TESTING RAISING cx_static_check,
      parse_v2_caps_minimal FOR TESTING RAISING cx_static_check,
      parse_v2_caps_v1_fallback FOR TESTING RAISING cx_static_check,
      parse_v2_caps_http_backend FOR TESTING RAISING cx_static_check,
      parse_v2_caps_utf8 FOR TESTING RAISING cx_static_check,
      advertisement_regex FOR TESTING RAISING cx_static_check,
      v2_cache_direct_failed FOR TESTING RAISING cx_static_check,
      parse_v2_caps_err FOR TESTING RAISING cx_static_check,
      build_v2_request_no_args FOR TESTING RAISING cx_static_check,
      build_v2_request_with_args FOR TESTING RAISING cx_static_check,
      gitlab_flush_all_ok FOR TESTING RAISING cx_static_check.

ENDCLASS.

CLASS ltcl_git_transport IMPLEMENTATION.

  METHOD teardown.
    DELETE TABLE zcl_abapgit_git_transport=>gt_v2_cache WITH TABLE KEY url = c_test_cache_url.
  ENDMETHOD.

  METHOD parse.

    DATA lv_data TYPE xstring.
    DATA lv_pack TYPE xstring.

    lv_data = '303033347368616C6C6F77206639656332336436'
      && '6439333561613764633236656531343163376234'
      && '3666656564396434363835653030303030303038'
      && '4E414B0A30323564015041434B00000002000000'
      && '059E0C789C958BC109C3300C00FF9EC2FF428965'
      && '59B2A194AE22273209244D70D4FD1BE804BDCFC1'
      && 'C15957F543454488A47168A9317023168446B932'
      && 'C53171014E44EA0EE9FA361F529BA4D594558443'
      && '4C5827E0C20C5090545498931664271F9BF7EE57'
      && 'E9E77CF8C7CFAF79B74D96F53EEEDBD307CC9902'
      && '9610FC6DB87057DD1633FD7373A6A77D0161323D'
      && '31A307789C33343030333151D04B4C4A2C48CF2C'
      && 'D1ABC8CD61A85FBB4172EFBBF6E6BC39974DD41E'
      && 'BFEE08889FB0DA10A22EC8D5D1C5D7552F378561'
      && 'F3E315727BDDAF7059C5DEE7EFF415E369E4D2EF'
      && '842A4ACBCF4F4A2CD22BA928617877E244D7E46F'
      && 'EF44457F377B7C3AA874FE9633D35900D7032E45'
      && 'B31E789C6D91D16A83301486EF7D8AE0FD92ED6E'
      && '484C093515C1EA5007BB93D45A974D8D9854DDB3'
      && 'ED628FB45798D5C26CF1EEFCFFF7710827BFDF3F'
      && '78335425E8F2560959DBE6137C34415E67F228EA'
      && 'C236CFFAF4F06C6E8881B91A2C7EE00D18F55A59'
      && '63B4CD77AD1B0BA1BEEFA1E20DCC64852ECA6898'
      && 'B71B8901A6051D2FCFB91A13C00E4DE86500784F'
      && 'E38445A94F03F795BA8C308CEEABC98B131A255E'
      && 'E0A6BBD07758441046F7D5E4CD73EA87AEB7252F'
      && '11DB796F18DD9493E6B94118CDAB01163AAF0882'
      && '85D0A2A8659B6334354BE87B5B16C46C85448C3A'
      && '7B06ABE30A6B78F6C98B1C7E2859AF60A85BDE09'
      && '05BFAA72859EA43CF016EA412F2046FF2FC7E87A'
      && '468C96E79DD3E52B88F10759BF90313D789C5356'
      && '70CD2D28A9E42A492D2EE102001BCB042734789C'
      && 'CBCDCFE7020003ED0156C43280EA381436A38EE5'
      && 'E78491FF99CEAAC43A30303036017530303030'.

    zcl_abapgit_git_transport=>parse(
      IMPORTING
        ev_pack = lv_pack
      CHANGING
        cv_data = lv_data ).

    cl_abap_unit_assert=>assert_equals(
      act = xstrlen( lv_data )
      exp = 0 ).

    cl_abap_unit_assert=>assert_equals(
      act = xstrlen( lv_pack )
      exp = 601 ).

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

    zcl_abapgit_git_transport=>parse(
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
        zcl_abapgit_git_transport=>parse(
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
        zcl_abapgit_git_transport=>parse(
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
          ls_caps TYPE zcl_abapgit_git_transport=>ty_v2_capabilities.

    lv_data = zcl_abapgit_git_utils=>pkt_string( |# service=git-upload-pack{ cl_abap_char_utilities=>newline }| )
      && '0000'
      && zcl_abapgit_git_utils=>pkt_string( |version 2{ cl_abap_char_utilities=>newline }| )
      && zcl_abapgit_git_utils=>pkt_string( |agent=git/github-1f03c1f1bb0b-Linux{ cl_abap_char_utilities=>newline }| )
      && zcl_abapgit_git_utils=>pkt_string( |ls-refs=unborn{ cl_abap_char_utilities=>newline }| )
      && zcl_abapgit_git_utils=>pkt_string( |fetch=shallow wait-for-done filter{ cl_abap_char_utilities=>newline }| )
      && zcl_abapgit_git_utils=>pkt_string( |object-format=sha1{ cl_abap_char_utilities=>newline }| )
      && '0000'.

    ls_caps = zcl_abapgit_git_transport=>parse_v2_capabilities( lv_data ).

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
          ls_caps TYPE zcl_abapgit_git_transport=>ty_v2_capabilities.

    " No trailing LF on packets, minimal ls-refs and fetch without sub-capabilities
    lv_data = zcl_abapgit_git_utils=>pkt_string( '# service=git-upload-pack' )
      && '0000'
      && zcl_abapgit_git_utils=>pkt_string( 'version 2' )
      && zcl_abapgit_git_utils=>pkt_string( 'ls-refs' )
      && zcl_abapgit_git_utils=>pkt_string( 'fetch' )
      && '0000'.

    ls_caps = zcl_abapgit_git_transport=>parse_v2_capabilities( lv_data ).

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
          ls_caps TYPE zcl_abapgit_git_transport=>ty_v2_capabilities.

    lv_data = |001e# service=git-upload-pack{ cl_abap_char_utilities=>newline }|
      && |0000003df9ec23d6d935aa7dc26ee141c7b46feed9d4685e refs/heads/main{ cl_abap_char_utilities=>newline }|
      && |0000|.

    ls_caps = zcl_abapgit_git_transport=>parse_v2_capabilities( lv_data ).

    cl_abap_unit_assert=>assert_equals(
      act = ls_caps-supported
      exp = abap_false ).

  ENDMETHOD.

  METHOD parse_v2_caps_http_backend.

    " git http-backend sends no '# service=' pkt-line and no flush-pkt with protocol v2
    DATA: lv_data TYPE string,
          ls_caps TYPE zcl_abapgit_git_transport=>ty_v2_capabilities.

    lv_data = zcl_abapgit_git_utils=>pkt_string( |version 2{ cl_abap_char_utilities=>newline }| )
      && zcl_abapgit_git_utils=>pkt_string( |agent=git/2.56.1-Linux{ cl_abap_char_utilities=>newline }| )
      && zcl_abapgit_git_utils=>pkt_string( |ls-refs=unborn{ cl_abap_char_utilities=>newline }| )
      && zcl_abapgit_git_utils=>pkt_string( |fetch=shallow wait-for-done{ cl_abap_char_utilities=>newline }| )
      && zcl_abapgit_git_utils=>pkt_string( |server-option{ cl_abap_char_utilities=>newline }| )
      && zcl_abapgit_git_utils=>pkt_string( |object-format=sha1{ cl_abap_char_utilities=>newline }| )
      && '0000'.

    ls_caps = zcl_abapgit_git_transport=>parse_v2_capabilities( lv_data ).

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
          ls_caps     TYPE zcl_abapgit_git_transport=>ty_v2_capabilities.

    " Multi-byte UTF-8 character (U+00FC = 2 UTF-8 bytes, 1 UTF-16 char) in agent capability
    lv_umlaut = zcl_abapgit_convert=>xstring_to_string_utf8_raw( lv_umlaut_x ).
    lv_data = zcl_abapgit_git_utils=>pkt_string( |# service=git-upload-pack{ cl_abap_char_utilities=>newline }| )
      && '0000'
      && zcl_abapgit_git_utils=>pkt_string( |version 2{ cl_abap_char_utilities=>newline }| )
      && zcl_abapgit_git_utils=>pkt_string( |agent=git/2.40-m{ lv_umlaut }nchen{ cl_abap_char_utilities=>newline }| )
      && zcl_abapgit_git_utils=>pkt_string( |ls-refs{ cl_abap_char_utilities=>newline }| )
      && zcl_abapgit_git_utils=>pkt_string( |fetch=shallow filter{ cl_abap_char_utilities=>newline }| )
      && '0000'.

    ls_caps = zcl_abapgit_git_transport=>parse_v2_capabilities( lv_data ).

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

  METHOD advertisement_regex.

    DATA lv_data TYPE string.

    " v1 and v2 with service pkt-line (GitHub)
    lv_data = |001e# service=git-upload-pack{ cl_abap_char_utilities=>newline }0000|.
    FIND REGEX zcl_abapgit_git_transport=>c_advertisement_regex IN lv_data ##REGEX_POSIX.
    cl_abap_unit_assert=>assert_subrc( exp = 0 ).

    " v2 from git http-backend
    lv_data = |000eversion 2{ cl_abap_char_utilities=>newline }0013ls-refs=unborn|.
    FIND REGEX zcl_abapgit_git_transport=>c_advertisement_regex IN lv_data ##REGEX_POSIX.
    cl_abap_unit_assert=>assert_subrc( exp = 0 ).

    " HTML login page
    lv_data = |<html><body>Login</body></html>|.
    FIND REGEX zcl_abapgit_git_transport=>c_advertisement_regex IN lv_data ##REGEX_POSIX.
    cl_abap_unit_assert=>assert_subrc( exp = 4 ).

  ENDMETHOD.

  METHOD v2_cache_direct_failed.

    DATA ls_cache TYPE zcl_abapgit_git_transport=>ty_v2_cache.

    ls_cache-url = c_test_cache_url.
    ls_cache-caps-supported = abap_true.
    ls_cache-caps-ls_refs = abap_true.
    ls_cache-caps-fetch = abap_true.
    INSERT ls_cache INTO TABLE zcl_abapgit_git_transport=>gt_v2_cache.

    " Unknown URL: nothing happens
    zcl_abapgit_git_transport=>v2_direct_failed( 'https://example.org/unit-test/unknown.git' ).

    zcl_abapgit_git_transport=>v2_direct_failed( c_test_cache_url ).

    READ TABLE zcl_abapgit_git_transport=>gt_v2_cache INTO ls_cache WITH TABLE KEY url = c_test_cache_url.
    cl_abap_unit_assert=>assert_subrc( exp = 0 ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_cache-no_direct
      exp = abap_true ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_cache-caps-supported
      exp = abap_true ).

  ENDMETHOD.

  METHOD parse_v2_caps_err.

    DATA: lv_data TYPE string,
          ls_caps TYPE zcl_abapgit_git_transport=>ty_v2_capabilities.

    lv_data = |001e# service=git-upload-pack{ cl_abap_char_utilities=>newline }|
      && |0000001aERR CAPTCHA required{ cl_abap_char_utilities=>newline }|.

    ls_caps = zcl_abapgit_git_transport=>parse_v2_capabilities( lv_data ).

    cl_abap_unit_assert=>assert_equals(
      act = ls_caps-supported
      exp = abap_false ).

  ENDMETHOD.

  METHOD build_v2_request_no_args.

    DATA: lv_req TYPE xstring,
          lv_str TYPE string,
          lv_exp TYPE string.

    lv_req = zcl_abapgit_git_transport=>build_v2_request( 'ls-refs' ).
    lv_str = zcl_abapgit_convert=>xstring_to_string_utf8_raw( lv_req ).

    lv_exp = zcl_abapgit_git_utils=>pkt_string( |command=ls-refs{ cl_abap_char_utilities=>newline }| )
      && zcl_abapgit_git_utils=>pkt_string( |agent={ zcl_abapgit_http=>get_agent( ) }{ cl_abap_char_utilities=>newline }| )
      && '0000'.

    cl_abap_unit_assert=>assert_equals(
      act = lv_str
      exp = lv_exp ).

  ENDMETHOD.

  METHOD build_v2_request_with_args.

    DATA: lt_args TYPE string_table,
          lv_req  TYPE xstring,
          lv_str  TYPE string,
          lv_exp  TYPE string.

    APPEND 'peel' TO lt_args.
    APPEND 'symrefs' TO lt_args.
    APPEND 'ref-prefix refs/heads/' TO lt_args.

    lv_req = zcl_abapgit_git_transport=>build_v2_request(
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

  METHOD all_ok.

    DATA lv_status TYPE string.

    lv_status = `000eunpack ok` &&
      cl_abap_char_utilities=>newline &&
      `0017ok refs/heads/main` &&
      cl_abap_char_utilities=>newline &&
      `00000000`.
    TRY.
        zcl_abapgit_git_transport=>check_report_status( lv_status ).
      CATCH zcx_abapgit_exception.
        cl_abap_unit_assert=>fail( ).
    ENDTRY.

  ENDMETHOD.

  METHOD unpack_error.

    DATA lv_status TYPE string.
    DATA lx_error TYPE REF TO zcx_abapgit_exception.

    lv_status = `0012unpack failed` &&
      cl_abap_char_utilities=>newline &&
      `00000000`.

    TRY.
        zcl_abapgit_git_transport=>check_report_status( lv_status ).

        cl_abap_unit_assert=>fail( ).
      CATCH zcx_abapgit_exception INTO lx_error.
        cl_abap_unit_assert=>assert_equals(
          act = lx_error->get_text( )
          exp = 'Git protocol error: Unpack not ok (failed)' ).
    ENDTRY.

  ENDMETHOD.

  METHOD command_error.

    DATA lv_status TYPE string.
    DATA lx_error TYPE REF TO zcx_abapgit_exception.

    lv_status = `000eunpack ok` &&
      cl_abap_char_utilities=>newline &&
      `009fng refs/heads/main cannot lock ref 'refs/heads/main':` &&
      ` is at 625990aec9a9ebacbb99021804ce07bb6c350d05 but expected 77d2cfba9595de4c247d26b12cd40ce6cb75d61e` &&
      cl_abap_char_utilities=>newline &&
      `00000000`.

    TRY.
        zcl_abapgit_git_transport=>check_report_status( lv_status ).

        cl_abap_unit_assert=>fail( ).
      CATCH zcx_abapgit_exception INTO lx_error.
        cl_abap_unit_assert=>assert_equals(
          act = lx_error->get_text( )
          exp = 'Git protocol error: Branch cannot be locked' ).
    ENDTRY.

  ENDMETHOD.

  METHOD flush_error.

    DATA lv_status TYPE string.
    DATA lx_error TYPE REF TO zcx_abapgit_exception.

    lv_status = `000eunpack ok` &&
      cl_abap_char_utilities=>newline &&
      `0017ok refs/heads/main` &&
      cl_abap_char_utilities=>newline &&
      '0020ok refs/heads/main'. " example for more data instead of flush

    TRY.
        zcl_abapgit_git_transport=>check_report_status( lv_status ).

        cl_abap_unit_assert=>fail( ).
      CATCH zcx_abapgit_exception INTO lx_error.
        cl_abap_unit_assert=>assert_equals(
          act = lx_error->get_text( )
          exp = 'Git protocol error: Unexpected end of status (flush-pkt)' ).
    ENDTRY.

  ENDMETHOD.

  METHOD gitlab_flush_all_ok.

    " GitLab and Bitbucket use 0000 opposed to GitHub which uses 00000000

    DATA lv_status TYPE string.

    lv_status = `000eunpack ok` &&
      cl_abap_char_utilities=>newline &&
      `0019ok refs/heads/master` &&
      cl_abap_char_utilities=>newline &&
      `0000`.

    TRY.
        zcl_abapgit_git_transport=>check_report_status( lv_status ).
      CATCH zcx_abapgit_exception.
        cl_abap_unit_assert=>fail( ).
    ENDTRY.

  ENDMETHOD.

ENDCLASS.
