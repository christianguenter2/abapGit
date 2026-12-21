CLASS ltcl_git_delta_test DEFINITION FOR TESTING RISK LEVEL HARMLESS DURATION SHORT FINAL.

  PRIVATE SECTION.
    METHODS:
      test_decode_deltas_empty FOR TESTING RAISING cx_static_check,
      test_decode_deltas_no_delta FOR TESTING RAISING cx_static_check,
      test_decode_deltas_success FOR TESTING RAISING cx_static_check,
      test_copy_and_insert FOR TESTING RAISING cx_static_check,
      test_multibyte_offset_and_len FOR TESTING RAISING cx_static_check,
      test_default_length_65536 FOR TESTING RAISING cx_static_check,
      test_large_copy_lc4_lc64 FOR TESTING RAISING cx_static_check,
      test_reserved_opcode_00 FOR TESTING RAISING cx_static_check.

ENDCLASS.

CLASS ltcl_git_delta_test IMPLEMENTATION.

  METHOD test_decode_deltas_empty.
    DATA lt_objects TYPE zif_abapgit_definitions=>ty_objects_tt.

    zcl_abapgit_git_delta=>decode_deltas(
      EXPORTING iv_show_progress = abap_false
      CHANGING ct_objects = lt_objects ).

    cl_abap_unit_assert=>assert_equals(
      act = lines( lt_objects )
      exp = 0
      msg = 'Empty object table should remain empty' ).
  ENDMETHOD.

  METHOD test_decode_deltas_no_delta.
    DATA lt_objects TYPE zif_abapgit_definitions=>ty_objects_tt.
    DATA ls_object TYPE zif_abapgit_definitions=>ty_object.

    " Create a non-delta object
    ls_object-sha1 = '1234567890123456789012345678901234567890'.
    ls_object-type = zif_abapgit_git_definitions=>c_type-blob.
    ls_object-data = zcl_abapgit_convert=>string_to_xstring_utf8( `Hello World` ).
    ls_object-index = 1.
    APPEND ls_object TO lt_objects.

    zcl_abapgit_git_delta=>decode_deltas(
      EXPORTING iv_show_progress = abap_false
      CHANGING ct_objects = lt_objects ).

    cl_abap_unit_assert=>assert_equals(
      act = lines( lt_objects )
      exp = 1
      msg = 'Non-delta objects should remain unchanged' ).

    READ TABLE lt_objects INTO ls_object INDEX 1.
    cl_abap_unit_assert=>assert_equals(
      act = ls_object-type
      exp = zif_abapgit_git_definitions=>c_type-blob
      msg = 'Object type should remain blob' ).
  ENDMETHOD.

  METHOD test_decode_deltas_success.
    DATA lt_objects        TYPE zif_abapgit_definitions=>ty_objects_tt.
    DATA lv_original_count TYPE i.
    DATA ls_object         TYPE zif_abapgit_definitions=>ty_object.

    " Create a base blob object
    ls_object-sha1 = '1234567890123456789012345678901234567890'.
    ls_object-type = zif_abapgit_git_definitions=>c_type-blob.
    ls_object-data = zcl_abapgit_convert=>string_to_xstring_utf8( `Hello World` ).
    ls_object-index = 1.
    APPEND ls_object TO lt_objects.

    " Create a delta object that references the base blob
    CLEAR ls_object.
    ls_object-sha1 = '1234567890123456789012345678901234567890'. " same as base for reference
    ls_object-type = zif_abapgit_git_definitions=>c_type-ref_d.
    ls_object-data = '0B0D900B'.
    ls_object-index = 2.
    APPEND ls_object TO lt_objects.

    " Store original count
    lv_original_count = lines( lt_objects ).

    zcl_abapgit_git_delta=>decode_deltas(
      EXPORTING iv_show_progress = abap_false
      CHANGING ct_objects = lt_objects ).

    " Should have same number of objects after delta processing
    cl_abap_unit_assert=>assert_equals(
      act = lines( lt_objects )
      exp = lv_original_count
      msg = 'Should have same number of objects after delta processing' ).

    " Check that no delta objects remain
    LOOP AT lt_objects INTO ls_object.
      IF ls_object-type = zif_abapgit_git_definitions=>c_type-ref_d.
        cl_abap_unit_assert=>fail( 'No delta objects should remain after processing' ).
      ENDIF.
    ENDLOOP.
  ENDMETHOD.

  METHOD test_copy_and_insert.
    DATA lt_objects TYPE zif_abapgit_definitions=>ty_objects_tt.
    DATA ls_object  TYPE zif_abapgit_definitions=>ty_object.
    DATA lv_actual  TYPE string.

    " Base: 'Hello World' (11 bytes = 0x0B)
    ls_object-sha1  = 'aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa'.
    ls_object-type  = zif_abapgit_git_definitions=>c_type-blob.
    ls_object-data  = zcl_abapgit_convert=>string_to_xstring_utf8( `Hello World` ).
    ls_object-index = 1.
    APPEND ls_object TO lt_objects.

    " Delta -> 'Hello ABAP!':
    " Header: src=0x0B, dst=0x0B
    " Copy 6 bytes at offset 0: 0x90 (bit 7 + bit 4 = len1) 0x06 -> 'Hello '
    " Insert 5 bytes: 0x05 + 'ABAP!' (4142415021)
    CLEAR ls_object.
    ls_object-sha1  = 'aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa'.
    ls_object-type  = zif_abapgit_git_definitions=>c_type-ref_d.
    ls_object-data  = '0B0B9006054142415021'.
    ls_object-index = 2.
    APPEND ls_object TO lt_objects.

    zcl_abapgit_git_delta=>decode_deltas(
      EXPORTING iv_show_progress = abap_false
      CHANGING  ct_objects       = lt_objects ).

    READ TABLE lt_objects INTO ls_object INDEX 2.
    lv_actual = zcl_abapgit_convert=>xstring_to_string_utf8( ls_object-data ).
    cl_abap_unit_assert=>assert_equals(
      act = lv_actual
      exp = `Hello ABAP!` ).
  ENDMETHOD.

  METHOD test_multibyte_offset_and_len.
    DATA lt_objects TYPE zif_abapgit_definitions=>ty_objects_tt.
    DATA ls_object  TYPE zif_abapgit_definitions=>ty_object.
    DATA lv_base     TYPE xstring.
    DATA lv_pad      TYPE xstring.
    DATA lv_tail     TYPE xstring.
    DATA lv_expected TYPE xstring.

    " Build base of 600 bytes: 513 bytes of 'AA' + 87 bytes of 'BB'
    lv_pad = zcl_abapgit_convert=>string_to_xstring_utf8( repeat( val = `A`
                                                                  occ = 513 ) ).
    lv_tail = zcl_abapgit_convert=>string_to_xstring_utf8( repeat( val = `B`
                                                                   occ = 87 ) ).
    CONCATENATE lv_pad lv_tail INTO lv_base IN BYTE MODE.

    ls_object-sha1  = 'bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb'.
    ls_object-type  = zif_abapgit_git_definitions=>c_type-blob.
    ls_object-data  = lv_base.
    ls_object-index = 1.
    APPEND ls_object TO lt_objects.

    " Delta: copy 260 bytes (0x04 + 0x01*256) at offset 257 (0x01 + 0x01*256)
    " Varint src=600 (0xD8 0x04), dst=260 (0x84 0x02)
    " Op: 0x80 | 0x01 | 0x02 | 0x10 | 0x20 = 0xB3, off=01 01, len=04 01
    CLEAR ls_object.
    ls_object-sha1  = 'bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb'.
    ls_object-type  = zif_abapgit_git_definitions=>c_type-ref_d.
    ls_object-data  = 'D8048402B301010401'.
    ls_object-index = 2.
    APPEND ls_object TO lt_objects.

    zcl_abapgit_git_delta=>decode_deltas(
      EXPORTING iv_show_progress = abap_false
      CHANGING  ct_objects       = lt_objects ).

    lv_expected = lv_base+257(260).
    READ TABLE lt_objects INTO ls_object INDEX 2.
    cl_abap_unit_assert=>assert_equals(
      act = ls_object-data
      exp = lv_expected ).
  ENDMETHOD.

  METHOD test_default_length_65536.
    DATA lt_objects TYPE zif_abapgit_definitions=>ty_objects_tt.
    DATA ls_object  TYPE zif_abapgit_definitions=>ty_object.
    DATA lv_base    TYPE xstring.

    " Base of 65536 bytes
    lv_base = zcl_abapgit_convert=>string_to_xstring_utf8( repeat( val = `X`
                                                                   occ = 65536 ) ).

    ls_object-sha1  = 'cccccccccccccccccccccccccccccccccccccccc'.
    ls_object-type  = zif_abapgit_git_definitions=>c_type-blob.
    ls_object-data  = lv_base.
    ls_object-index = 1.
    APPEND ls_object TO lt_objects.

    " Delta: src=65536 (80 80 04), dst=65536 (80 80 04), op=0x80 (off=0, len=0 -> 65536)
    CLEAR ls_object.
    ls_object-sha1  = 'cccccccccccccccccccccccccccccccccccccccc'.
    ls_object-type  = zif_abapgit_git_definitions=>c_type-ref_d.
    ls_object-data  = '80800480800480'.
    ls_object-index = 2.
    APPEND ls_object TO lt_objects.

    zcl_abapgit_git_delta=>decode_deltas(
      EXPORTING iv_show_progress = abap_false
      CHANGING  ct_objects       = lt_objects ).

    READ TABLE lt_objects INTO ls_object INDEX 2.
    cl_abap_unit_assert=>assert_equals(
      act = xstrlen( ls_object-data )
      exp = 65536 ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_object-data
      exp = lv_base ).
  ENDMETHOD.

  METHOD test_large_copy_lc4_lc64.
    DATA lt_objects TYPE zif_abapgit_definitions=>ty_objects_tt.
    DATA ls_object  TYPE zif_abapgit_definitions=>ty_object.
    DATA lv_pad     TYPE xstring.
    DATA lv_tail    TYPE xstring.
    DATA lv_base    TYPE xstring.

    " Base: 65536 'A' + 65540 'B' = 131076 bytes (0x20004)
    lv_pad = zcl_abapgit_convert=>string_to_xstring_utf8( repeat( val = `A`
                                                                  occ = 65536 ) ).
    lv_tail = zcl_abapgit_convert=>string_to_xstring_utf8( repeat( val = `B`
                                                                   occ = 65540 ) ).
    CONCATENATE lv_pad lv_tail INTO lv_base IN BYTE MODE.

    ls_object-sha1  = 'dddddddddddddddddddddddddddddddddddddddd'.
    ls_object-type  = zif_abapgit_git_definitions=>c_type-blob.
    ls_object-data  = lv_base.
    ls_object-index = 1.
    APPEND ls_object TO lt_objects.

    " Delta: src=131076 (84 80 08), dst=65540 (84 80 04)
    " Op: 0x80 | 0x04 (lc_4) | 0x10 (lc_16) | 0x40 (lc_64) = 0xD4
    " offset = 0x01 * 65536 = 65536, len = 0x04 + 0x01 * 65536 = 65540
    CLEAR ls_object.
    ls_object-sha1  = 'dddddddddddddddddddddddddddddddddddddddd'.
    ls_object-type  = zif_abapgit_git_definitions=>c_type-ref_d.
    ls_object-data  = '848008848004D4010401'.
    ls_object-index = 2.
    APPEND ls_object TO lt_objects.

    zcl_abapgit_git_delta=>decode_deltas(
      EXPORTING iv_show_progress = abap_false
      CHANGING  ct_objects       = lt_objects ).

    READ TABLE lt_objects INTO ls_object INDEX 2.
    cl_abap_unit_assert=>assert_equals(
      act = xstrlen( ls_object-data )
      exp = 65540 ).
    cl_abap_unit_assert=>assert_equals(
      act = ls_object-data
      exp = lv_tail ).
  ENDMETHOD.

  METHOD test_reserved_opcode_00.
    DATA lt_objects TYPE zif_abapgit_definitions=>ty_objects_tt.
    DATA ls_object  TYPE zif_abapgit_definitions=>ty_object.

    ls_object-sha1  = 'eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee'.
    ls_object-type  = zif_abapgit_git_definitions=>c_type-blob.
    ls_object-data  = zcl_abapgit_convert=>string_to_xstring_utf8( `Hello World` ).
    ls_object-index = 1.
    APPEND ls_object TO lt_objects.

    CLEAR ls_object.
    ls_object-sha1  = 'eeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeeee'.
    ls_object-type  = zif_abapgit_git_definitions=>c_type-ref_d.
    ls_object-data  = '0B0B00'.
    ls_object-index = 2.
    APPEND ls_object TO lt_objects.

    TRY.
        zcl_abapgit_git_delta=>decode_deltas(
          EXPORTING iv_show_progress = abap_false
          CHANGING  ct_objects       = lt_objects ).
        cl_abap_unit_assert=>fail( 'Expected exception for reserved opcode 0x00' ).
      CATCH zcx_abapgit_exception.
    ENDTRY.
  ENDMETHOD.

ENDCLASS.
