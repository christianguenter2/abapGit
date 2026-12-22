CLASS zcl_abapgit_git_delta DEFINITION PUBLIC.
  PUBLIC SECTION.

    CLASS-METHODS decode_deltas
      IMPORTING
        iv_show_progress TYPE abap_bool DEFAULT abap_true
      CHANGING
        !ct_objects      TYPE zif_abapgit_definitions=>ty_objects_tt
      RAISING
        zcx_abapgit_exception .

  PRIVATE SECTION.
    TYPES:
      BEGIN OF ty_base,
        sha1 TYPE zif_abapgit_git_definitions=>ty_sha1,
        type TYPE zif_abapgit_git_definitions=>ty_type,
        data TYPE xstring,
      END OF ty_base,
      ty_bases_tt TYPE HASHED TABLE OF ty_base WITH UNIQUE KEY sha1.

    CLASS-METHODS delta
      IMPORTING
        !is_object       TYPE zif_abapgit_definitions=>ty_object
        !it_bases        TYPE ty_bases_tt
      RETURNING
        VALUE(rs_object) TYPE zif_abapgit_definitions=>ty_object
      RAISING
        zcx_abapgit_exception .

ENDCLASS.

CLASS zcl_abapgit_git_delta IMPLEMENTATION.

  METHOD decode_deltas.

    DATA: li_progress TYPE REF TO zif_abapgit_progress,
          lt_deltas   LIKE ct_objects,
          lt_bases    TYPE ty_bases_tt,
          ls_base     TYPE ty_base,
          ls_new      LIKE LINE OF ct_objects.

    FIELD-SYMBOLS: <ls_object> LIKE LINE OF ct_objects.


    LOOP AT ct_objects ASSIGNING <ls_object>
        USING KEY type
        WHERE type = zif_abapgit_git_definitions=>c_type-ref_d.
      INSERT <ls_object> INTO TABLE lt_deltas.
    ENDLOOP.

    IF lt_deltas IS INITIAL.
      RETURN.
    ENDIF.

    DELETE ct_objects
      USING KEY type
      WHERE type = zif_abapgit_git_definitions=>c_type-ref_d.

    LOOP AT ct_objects ASSIGNING <ls_object>.
      ls_base-sha1 = <ls_object>-sha1.
      ls_base-type = <ls_object>-type.
      ls_base-data = <ls_object>-data.
      INSERT ls_base INTO TABLE lt_bases.
    ENDLOOP.

    "Restore correct Delta Order
    SORT lt_deltas BY index.

    IF iv_show_progress = abap_true.
      li_progress = zcl_abapgit_progress=>get_instance( lines( lt_deltas ) ).
    ENDIF.

    LOOP AT lt_deltas ASSIGNING <ls_object>.
      IF li_progress IS NOT INITIAL.
        li_progress->show( iv_current = sy-tabix
                           iv_text    = 'Decode deltas' ).
      ENDIF.

      ls_new = delta(
        is_object = <ls_object>
        it_bases  = lt_bases ).
      ls_base-sha1 = ls_new-sha1.
      ls_base-type = ls_new-type.
      ls_base-data = ls_new-data.
      INSERT ls_base INTO TABLE lt_bases.
      APPEND ls_new TO ct_objects.
    ENDLOOP.

  ENDMETHOD.

  METHOD delta.

    CONSTANTS: lc_0   TYPE x LENGTH 1 VALUE '00',
               lc_1   TYPE x LENGTH 1 VALUE '01',
               lc_2   TYPE x LENGTH 1 VALUE '02',
               lc_4   TYPE x LENGTH 1 VALUE '04',
               lc_8   TYPE x LENGTH 1 VALUE '08',
               lc_16  TYPE x LENGTH 1 VALUE '10',
               lc_32  TYPE x LENGTH 1 VALUE '20',
               lc_64  TYPE x LENGTH 1 VALUE '40',
               lc_128 TYPE x LENGTH 1 VALUE '80'.

    DATA: lv_base   TYPE xstring,
          lv_data   TYPE xstring,
          lv_pos    TYPE i,
          lv_end    TYPE i,
          lv_result TYPE xstring,
          lt_chunks TYPE STANDARD TABLE OF xstring WITH DEFAULT KEY,
          lv_offset TYPE i,
          lv_len    TYPE i,
          lv_org    TYPE x LENGTH 1,
          lv_x      TYPE x LENGTH 1.

    FIELD-SYMBOLS: <ls_base> TYPE ty_base.


* find base
    READ TABLE it_bases ASSIGNING <ls_base>
      WITH TABLE KEY sha1 = is_object-sha1.
    IF sy-subrc <> 0.
      zcx_abapgit_exception=>raise( |Base not found, { is_object-sha1 }| ).
    ELSEIF <ls_base>-type = zif_abapgit_git_definitions=>c_type-ref_d.
* sanity check
      zcx_abapgit_exception=>raise( |Delta, base eq delta| ).
    ENDIF.

    lv_base = <ls_base>-data.
    lv_data = is_object-data.
    lv_pos  = 0.
    lv_end  = xstrlen( lv_data ).

* skip the 2 varint headers (source size and target size)
    DO 2 TIMES.
      DO.
        lv_x = lv_data+lv_pos(1).
        lv_pos = lv_pos + 1.
        IF lv_x < lc_128.
          EXIT.
        ENDIF.
      ENDDO.
    ENDDO.

    WHILE lv_pos < lv_end.

      lv_org = lv_data+lv_pos(1).
      lv_pos = lv_pos + 1.

      IF lv_org >= lc_128. " MSB = 1
* copy from base (unrolled for performance)
        lv_offset = 0.
        IF lv_org BIT-AND lc_1 = lc_1.
          lv_x = lv_data+lv_pos(1).
          lv_pos = lv_pos + 1.
          lv_offset = lv_x.
        ENDIF.
        IF lv_org BIT-AND lc_2 = lc_2.
          lv_x = lv_data+lv_pos(1).
          lv_pos = lv_pos + 1.
          lv_offset = lv_offset + lv_x * 256.
        ENDIF.
        IF lv_org BIT-AND lc_4 = lc_4.
          lv_x = lv_data+lv_pos(1).
          lv_pos = lv_pos + 1.
          lv_offset = lv_offset + lv_x * 65536.
        ENDIF.
        IF lv_org BIT-AND lc_8 = lc_8.
          lv_x = lv_data+lv_pos(1).
          lv_pos = lv_pos + 1.
          lv_offset = lv_offset + lv_x * 16777216.
        ENDIF.

        lv_len = 0.
        IF lv_org BIT-AND lc_16 = lc_16.
          lv_x = lv_data+lv_pos(1).
          lv_pos = lv_pos + 1.
          lv_len = lv_x.
        ENDIF.
        IF lv_org BIT-AND lc_32 = lc_32.
          lv_x = lv_data+lv_pos(1).
          lv_pos = lv_pos + 1.
          lv_len = lv_len + lv_x * 256.
        ENDIF.
        IF lv_org BIT-AND lc_64 = lc_64.
          lv_x = lv_data+lv_pos(1).
          lv_pos = lv_pos + 1.
          lv_len = lv_len + lv_x * 65536.
        ENDIF.

        IF lv_len = 0.
          lv_len = 65536.
        ENDIF.

        APPEND lv_base+lv_offset(lv_len) TO lt_chunks.
      ELSEIF lv_org = lc_0.
        zcx_abapgit_exception=>raise( 'Delta, reserved opcode 0x00' ).
      ELSE. " MSB = 0
* insert from delta
        lv_len = lv_org. " convert to int
        APPEND lv_data+lv_pos(lv_len) TO lt_chunks.
        lv_pos = lv_pos + lv_len.
      ENDIF.

    ENDWHILE.

    CONCATENATE LINES OF lt_chunks INTO lv_result IN BYTE MODE.

    rs_object-sha1 = zcl_abapgit_hash=>sha1( iv_type = <ls_base>-type
                                             iv_data = lv_result ).
    rs_object-type = <ls_base>-type.
    rs_object-data = lv_result.
    rs_object-index = is_object-index. "Retain sort index

  ENDMETHOD.

ENDCLASS.
