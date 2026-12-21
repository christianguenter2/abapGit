CLASS zcl_abapgit_longtexts DEFINITION
  PUBLIC
  CREATE PRIVATE
  GLOBAL FRIENDS zcl_abapgit_factory.

  PUBLIC SECTION.

    INTERFACES zif_abapgit_longtexts.

    CLASS-METHODS preload
      IMPORTING
        !it_tadir              TYPE zif_abapgit_definitions=>ty_tadir_tt
        !iv_main_language_only TYPE abap_bool DEFAULT abap_false.
    CLASS-METHODS clear_preload.

  PROTECTED SECTION.

    METHODS read
      IMPORTING
        !iv_object_name     TYPE clike
        !iv_longtext_id     TYPE dokil-id
        !it_dokil           TYPE zif_abapgit_definitions=>ty_dokil_tt
        !iv_main_lang_only  TYPE abap_bool DEFAULT abap_false
        !iv_clear_fields    TYPE abap_bool DEFAULT abap_true
        !io_i18n_params     TYPE REF TO zcl_abapgit_i18n_params OPTIONAL
      RETURNING
        VALUE(rt_longtexts) TYPE zif_abapgit_longtexts=>ty_longtexts
      RAISING
        zcx_abapgit_exception .
  PRIVATE SECTION.

    CONSTANTS c_docu_state_active TYPE dokstate VALUE 'A' ##NO_TEXT.
    CONSTANTS c_docu_type_general TYPE dokil-typ VALUE 'E' ##NO_TEXT.
    CONSTANTS c_prefix_chunk_size TYPE i VALUE 40.

    TYPES:
      ty_id_range     TYPE RANGE OF dokil-id,
      ty_object_range TYPE RANGE OF dokil-object,
      BEGIN OF ty_dokil_key,
        id     TYPE dokil-id,
        object TYPE dokil-object,
      END OF ty_dokil_key,
      ty_dokil_keys   TYPE HASHED TABLE OF ty_dokil_key WITH UNIQUE KEY id object,
      ty_dokil_sorted TYPE SORTED TABLE OF dokil WITH UNIQUE KEY id object langu typ,
      BEGIN OF ty_prefix_dokil,
        id     TYPE dokil-id,
        prefix TYPE c LENGTH 30,
        object TYPE dokil-object,
        langu  TYPE dokil-langu,
        typ    TYPE dokil-typ,
        dokil  TYPE dokil,
      END OF ty_prefix_dokil,
      ty_prefix_dokil_sorted TYPE SORTED TABLE OF ty_prefix_dokil
        WITH UNIQUE KEY id prefix object langu typ,
      BEGIN OF ty_dokil_by_id,
        id    TYPE dokil-id,
        name  TYPE string,
        dokil TYPE zif_abapgit_definitions=>ty_dokil_tt,
      END OF ty_dokil_by_id,
      ty_dokil_by_id_tt TYPE STANDARD TABLE OF ty_dokil_by_id WITH DEFAULT KEY.

    CLASS-DATA gv_preloaded TYPE abap_bool.
    CLASS-DATA gt_preloaded_keys TYPE ty_dokil_keys.
    CLASS-DATA gt_preloaded_dokil TYPE ty_dokil_sorted.
    CLASS-DATA gt_preloaded_prefix_keys TYPE ty_dokil_keys.
    CLASS-DATA gt_preloaded_prefix_dokil TYPE ty_prefix_dokil_sorted.

    CLASS-METHODS add_preload_key
      IMPORTING
        !iv_id     TYPE dokil-id
        !iv_object TYPE dokil-object.
    CLASS-METHODS add_preload_prefix_key
      IMPORTING
        !iv_id        TYPE dokil-id
        !iv_object    TYPE dokil-object
      RETURNING
        VALUE(rv_new) TYPE abap_bool.
    CLASS-METHODS select_prefix_chunked
      IMPORTING
        !it_id_range     TYPE ty_id_range
        !it_object_range TYPE ty_object_range.

    METHODS escape_name
      IMPORTING
        !iv_longtext_id  TYPE dokil-id
        !iv_object_name  TYPE clike
      RETURNING
        VALUE(rv_object) TYPE dokil-object.
    METHODS filter_dokil
      IMPORTING
        !io_i18n_params    TYPE REF TO zcl_abapgit_i18n_params OPTIONAL
        !iv_main_lang_only TYPE abap_bool DEFAULT abap_false
      CHANGING
        !ct_dokil          TYPE zif_abapgit_definitions=>ty_dokil_tt.
    METHODS select_dokil
      IMPORTING
        !it_id_range       TYPE ty_id_range
        !iv_object         TYPE dokil-object
        !io_i18n_params    TYPE REF TO zcl_abapgit_i18n_params OPTIONAL
        !iv_main_lang_only TYPE abap_bool DEFAULT abap_false
      RETURNING
        VALUE(rt_dokil)    TYPE zif_abapgit_definitions=>ty_dokil_tt.
    METHODS split_by_id
      IMPORTING
        !it_longtext_ids TYPE zif_abapgit_longtexts=>ty_longtext_ids
        !it_dokil        TYPE zif_abapgit_definitions=>ty_dokil_tt
      RETURNING
        VALUE(rt_split)  TYPE ty_dokil_by_id_tt.
ENDCLASS.



CLASS zcl_abapgit_longtexts IMPLEMENTATION.


  METHOD add_preload_key.

    DATA ls_key TYPE ty_dokil_key.

    ls_key-id     = iv_id.
    ls_key-object = iv_object.
    INSERT ls_key INTO TABLE gt_preloaded_keys.

  ENDMETHOD.


  METHOD add_preload_prefix_key.

    DATA ls_key TYPE ty_dokil_key.

    ls_key-id     = iv_id.
    ls_key-object = iv_object.
    INSERT ls_key INTO TABLE gt_preloaded_prefix_keys.
    rv_new = boolc( sy-subrc = 0 ).

  ENDMETHOD.


  METHOD select_prefix_chunked.

    DATA: lt_chunk      TYPE ty_object_range,
          lt_prefix_raw TYPE zif_abapgit_definitions=>ty_dokil_tt,
          ls_prefix     TYPE ty_prefix_dokil.

    FIELD-SYMBOLS: <ls_range> LIKE LINE OF it_object_range,
                   <ls_dokil> LIKE LINE OF lt_prefix_raw.

    LOOP AT it_object_range ASSIGNING <ls_range>.
      APPEND <ls_range> TO lt_chunk.
      IF lines( lt_chunk ) >= c_prefix_chunk_size.
        CLEAR lt_prefix_raw.
        SELECT * FROM dokil INTO TABLE lt_prefix_raw
          WHERE id IN it_id_range
            AND object IN lt_chunk
          ORDER BY PRIMARY KEY. "#EC CI_SUBRC
        LOOP AT lt_prefix_raw ASSIGNING <ls_dokil>.
          ls_prefix-id     = <ls_dokil>-id.
          ls_prefix-prefix = <ls_dokil>-object(30).
          ls_prefix-object = <ls_dokil>-object.
          ls_prefix-langu  = <ls_dokil>-langu.
          ls_prefix-typ    = <ls_dokil>-typ.
          ls_prefix-dokil  = <ls_dokil>.
          INSERT ls_prefix INTO TABLE gt_preloaded_prefix_dokil.
        ENDLOOP.
        CLEAR lt_chunk.
      ENDIF.
    ENDLOOP.

    IF lt_chunk IS NOT INITIAL.
      CLEAR lt_prefix_raw.
      SELECT * FROM dokil INTO TABLE lt_prefix_raw
        WHERE id IN it_id_range
          AND object IN lt_chunk
        ORDER BY PRIMARY KEY. "#EC CI_SUBRC
      LOOP AT lt_prefix_raw ASSIGNING <ls_dokil>.
        ls_prefix-id     = <ls_dokil>-id.
        ls_prefix-prefix = <ls_dokil>-object(30).
        ls_prefix-object = <ls_dokil>-object.
        ls_prefix-langu  = <ls_dokil>-langu.
        ls_prefix-typ    = <ls_dokil>-typ.
        ls_prefix-dokil  = <ls_dokil>.
        INSERT ls_prefix INTO TABLE gt_preloaded_prefix_dokil.
      ENDLOOP.
    ENDIF.

  ENDMETHOD.


  METHOD clear_preload.

    CLEAR: gv_preloaded,
           gt_preloaded_keys,
           gt_preloaded_dokil,
           gt_preloaded_prefix_keys,
           gt_preloaded_prefix_dokil.

  ENDMETHOD.


  METHOD preload.

    DATA: lt_keys       TYPE STANDARD TABLE OF ty_dokil_key WITH DEFAULT KEY,
          lv_object     TYPE dokil-object,
          lt_clas_range TYPE ty_object_range,
          lt_intf_range TYPE ty_object_range,
          lt_clas_ids   TYPE ty_id_range,
          lt_intf_ids   TYPE ty_id_range,
          ls_id_range   LIKE LINE OF lt_clas_ids,
          ls_obj_range  LIKE LINE OF lt_clas_range.

    FIELD-SYMBOLS <ls_tadir> LIKE LINE OF it_tadir.

    clear_preload( ).

    ls_obj_range-sign   = 'I'.
    ls_obj_range-option = 'CP'.

    LOOP AT it_tadir ASSIGNING <ls_tadir>.
      IF <ls_tadir>-obj_name CA '%#'.
        CONTINUE.
      ENDIF.
      lv_object = <ls_tadir>-obj_name.
      CASE <ls_tadir>-object.
        WHEN 'CLAS'.
          IF iv_main_language_only = abap_true OR <ls_tadir>-obj_name CA '*+'.
            CONTINUE.
          ENDIF.
          IF add_preload_prefix_key( iv_id     = 'CA'
                                     iv_object = lv_object ) = abap_true.
            add_preload_prefix_key( iv_id     = 'CO'
                                    iv_object = lv_object ).
            add_preload_prefix_key( iv_id     = 'CE'
                                    iv_object = lv_object ).
            add_preload_prefix_key( iv_id     = 'CT'
                                    iv_object = lv_object ).
            CLEAR ls_obj_range-low.
            ls_obj_range-low    = <ls_tadir>-obj_name.
            ls_obj_range-low+30 = '*'.
            APPEND ls_obj_range TO lt_clas_range.
          ENDIF.
        WHEN 'INTF'.
          IF <ls_tadir>-obj_name CA '*+'.
            CONTINUE.
          ENDIF.
          IF add_preload_prefix_key( iv_id     = 'IA'
                                     iv_object = lv_object ) = abap_true.
            add_preload_prefix_key( iv_id     = 'IO'
                                    iv_object = lv_object ).
            add_preload_prefix_key( iv_id     = 'IE'
                                    iv_object = lv_object ).
            CLEAR ls_obj_range-low.
            ls_obj_range-low    = <ls_tadir>-obj_name.
            ls_obj_range-low+30 = '*'.
            APPEND ls_obj_range TO lt_intf_range.
          ENDIF.
        WHEN 'DTEL'.
          add_preload_key( iv_id     = 'DE'
                           iv_object = lv_object ).
          add_preload_key( iv_id     = 'DZ'
                           iv_object = lv_object ).
        WHEN 'TABL'.
          add_preload_key( iv_id     = 'TB'
                           iv_object = lv_object ).
        WHEN 'DOMA'.
          add_preload_key( iv_id     = 'DO'
                           iv_object = lv_object ).
        WHEN 'PROG'.
          add_preload_key( iv_id     = 'RE'
                           iv_object = lv_object ).
        WHEN 'TTYP'.
          add_preload_key( iv_id     = 'TT'
                           iv_object = lv_object ).
        WHEN 'VIEW'.
          add_preload_key( iv_id     = 'VW'
                           iv_object = lv_object ).
        WHEN 'SFBF'.
          add_preload_key( iv_id     = 'BF'
                           iv_object = lv_object ).
        WHEN 'SFBS'.
          add_preload_key( iv_id     = 'BS'
                           iv_object = lv_object ).
        WHEN 'SFSW'.
          add_preload_key( iv_id     = 'SW'
                           iv_object = lv_object ).
        WHEN 'SUSO'.
          add_preload_key( iv_id     = 'UO'
                           iv_object = lv_object ).
        WHEN 'WDYA'.
          add_preload_key( iv_id     = 'WA'
                           iv_object = lv_object ).
        WHEN 'WDYN'.
          add_preload_key( iv_id     = 'WD'
                           iv_object = lv_object ).
        WHEN 'XINX'.
          add_preload_key( iv_id     = 'XI'
                           iv_object = lv_object ).
        WHEN 'CHAR'.
          add_preload_key( iv_id     = 'CH'
                           iv_object = lv_object ).
      ENDCASE.
    ENDLOOP.

    IF gt_preloaded_keys IS INITIAL AND gt_preloaded_prefix_keys IS INITIAL.
      RETURN.
    ENDIF.

    IF gt_preloaded_keys IS NOT INITIAL.
      lt_keys = gt_preloaded_keys.
      SELECT * FROM dokil INTO TABLE gt_preloaded_dokil
        FOR ALL ENTRIES IN lt_keys
        WHERE id     = lt_keys-id
          AND object = lt_keys-object
        ORDER BY PRIMARY KEY. "#EC CI_SUBRC
    ENDIF.

    IF lt_clas_range IS NOT INITIAL.
      ls_id_range-sign   = 'I'.
      ls_id_range-option = 'EQ'.
      ls_id_range-low    = 'CA'.
      APPEND ls_id_range TO lt_clas_ids.
      ls_id_range-low    = 'CO'.
      APPEND ls_id_range TO lt_clas_ids.
      ls_id_range-low    = 'CE'.
      APPEND ls_id_range TO lt_clas_ids.
      ls_id_range-low    = 'CT'.
      APPEND ls_id_range TO lt_clas_ids.
      select_prefix_chunked(
        it_id_range     = lt_clas_ids
        it_object_range = lt_clas_range ).
    ENDIF.

    IF lt_intf_range IS NOT INITIAL.
      ls_id_range-sign   = 'I'.
      ls_id_range-option = 'EQ'.
      ls_id_range-low    = 'IA'.
      APPEND ls_id_range TO lt_intf_ids.
      ls_id_range-low    = 'IO'.
      APPEND ls_id_range TO lt_intf_ids.
      ls_id_range-low    = 'IE'.
      APPEND ls_id_range TO lt_intf_ids.
      select_prefix_chunked(
        it_id_range     = lt_intf_ids
        it_object_range = lt_intf_range ).
    ENDIF.

    gv_preloaded = abap_true.

  ENDMETHOD.


  METHOD escape_name.
    " Prepare name for SQL LIKE condition
    rv_object = iv_object_name.

    IF 'CA,CE,CO,CT,IA,IE,IO,WC,FU,FX,DI,IS,PS' CS iv_longtext_id.
      " Document types of objects with sub-objects
      rv_object+30 = '%'.
    ELSEIF 'OD' CS iv_longtext_id.
      rv_object+10 = '%'.
    ENDIF.

    rv_object = replace(
      val  = rv_object
      sub  = '_'
      with = '#_'
      occ  = 0 ).
  ENDMETHOD.


  METHOD filter_dokil.

    DATA: lv_main_language   TYPE sy-langu,
          lt_language_filter TYPE zif_abapgit_environment=>ty_system_language_filter.

    IF io_i18n_params IS BOUND AND io_i18n_params->ms_params-main_language_only = abap_true.
      lv_main_language = io_i18n_params->ms_params-main_language.
      DELETE ct_dokil WHERE langu <> lv_main_language.
    ELSEIF io_i18n_params IS BOUND.
      lv_main_language = io_i18n_params->ms_params-main_language.
      lt_language_filter = io_i18n_params->build_language_filter( ).
      DELETE ct_dokil WHERE langu NOT IN lt_language_filter AND langu <> lv_main_language.
    ELSEIF iv_main_lang_only = abap_true.
      DELETE ct_dokil WHERE masterlang <> abap_true.
    ENDIF.

  ENDMETHOD.


  METHOD read.

    DATA: ls_longtext TYPE zif_abapgit_longtexts=>ty_longtext,
          lv_object   TYPE dokil-object,
          lv_raw_obj  TYPE dokil-object,
          lv_hit      TYPE abap_bool,
          lt_id_range TYPE ty_id_range,
          ls_id_range TYPE LINE OF ty_id_range,
          lt_dokil    TYPE zif_abapgit_definitions=>ty_dokil_tt.

    FIELD-SYMBOLS: <ls_dokil> LIKE LINE OF lt_dokil.

    IF iv_object_name CA '#'.
      zcx_abapgit_exception=>raise( |Invalid name for longtext: { iv_longtext_id } { iv_object_name }| ).
    ENDIF.

    IF lines( it_dokil ) > 0.

      lt_dokil = it_dokil.
      filter_dokil(
        EXPORTING
          io_i18n_params    = io_i18n_params
          iv_main_lang_only = iv_main_lang_only
        CHANGING
          ct_dokil          = lt_dokil ).

    ELSEIF iv_longtext_id IS NOT INITIAL.
      IF gv_preloaded = abap_true.
        lv_raw_obj = iv_object_name.
        READ TABLE gt_preloaded_keys TRANSPORTING NO FIELDS
          WITH TABLE KEY id = iv_longtext_id object = lv_raw_obj.
        IF sy-subrc = 0.
          lv_hit = abap_true.
          LOOP AT gt_preloaded_dokil ASSIGNING <ls_dokil>
              WHERE id = iv_longtext_id AND object = lv_raw_obj.
            APPEND <ls_dokil> TO lt_dokil.
          ENDLOOP.
          filter_dokil(
            EXPORTING
              io_i18n_params    = io_i18n_params
              iv_main_lang_only = iv_main_lang_only
            CHANGING
              ct_dokil          = lt_dokil ).
        ENDIF.
      ENDIF.

      IF lv_hit = abap_false.
        lv_object = escape_name(
          iv_longtext_id = iv_longtext_id
          iv_object_name = iv_object_name ).

        ls_id_range-sign   = 'I'.
        ls_id_range-option = 'EQ'.
        ls_id_range-low    = iv_longtext_id.
        INSERT ls_id_range INTO TABLE lt_id_range.

        lt_dokil = select_dokil(
          it_id_range       = lt_id_range
          iv_object         = lv_object
          io_i18n_params    = io_i18n_params
          iv_main_lang_only = iv_main_lang_only ).
      ENDIF.
    ELSE.

      zcx_abapgit_exception=>raise( |serialize_longtexts parameter error| ).

    ENDIF.

    LOOP AT lt_dokil ASSIGNING <ls_dokil>
                     WHERE txtlines > 0.

      CLEAR: ls_longtext.

      ls_longtext-dokil = <ls_dokil>.

      CALL FUNCTION 'DOCU_READ'
        EXPORTING
          id      = <ls_dokil>-id
          langu   = <ls_dokil>-langu
          object  = <ls_dokil>-object
          typ     = <ls_dokil>-typ
          version = <ls_dokil>-version
        IMPORTING
          head    = ls_longtext-head
        TABLES
          line    = ls_longtext-lines.

      IF iv_clear_fields = abap_true.
        CLEAR: ls_longtext-dokil-dokstate,
               ls_longtext-head-tdfuser,
               ls_longtext-head-tdfreles,
               ls_longtext-head-tdfdate,
               ls_longtext-head-tdftime,
               ls_longtext-head-tdluser,
               ls_longtext-head-tdlreles,
               ls_longtext-head-tdldate,
               ls_longtext-head-tdltime.
      ENDIF.

      INSERT ls_longtext INTO TABLE rt_longtexts.

    ENDLOOP.

  ENDMETHOD.


  METHOD select_dokil.

    DATA: lv_main_language   TYPE sy-langu,
          lt_language_filter TYPE zif_abapgit_environment=>ty_system_language_filter.

    IF io_i18n_params IS BOUND AND io_i18n_params->ms_params-main_language_only = abap_true.
      lv_main_language = io_i18n_params->ms_params-main_language.
      SELECT * FROM dokil
        INTO TABLE rt_dokil
        WHERE id IN it_id_range
          AND object LIKE iv_object ESCAPE '#'
          AND langu = lv_main_language
        ORDER BY PRIMARY KEY.
    ELSEIF io_i18n_params IS BOUND.
      lv_main_language = io_i18n_params->ms_params-main_language.
      lt_language_filter = io_i18n_params->build_language_filter( ).
      SELECT * FROM dokil
        INTO TABLE rt_dokil
        WHERE id IN it_id_range
          AND object LIKE iv_object ESCAPE '#'
          AND ( langu IN lt_language_filter OR langu = lv_main_language )
        ORDER BY PRIMARY KEY.
    ELSEIF iv_main_lang_only = abap_true.
      SELECT * FROM dokil
        INTO TABLE rt_dokil
        WHERE id IN it_id_range
          AND object LIKE iv_object ESCAPE '#'
          AND masterlang = abap_true
        ORDER BY PRIMARY KEY.
    ELSE.
      SELECT * FROM dokil
        INTO TABLE rt_dokil
        WHERE id IN it_id_range
          AND object LIKE iv_object ESCAPE '#'
        ORDER BY PRIMARY KEY.
    ENDIF.

  ENDMETHOD.


  METHOD split_by_id.

    DATA ls_split LIKE LINE OF rt_split.

    FIELD-SYMBOLS: <ls_id>    LIKE LINE OF it_longtext_ids,
                   <ls_dokil> LIKE LINE OF it_dokil.

    LOOP AT it_longtext_ids ASSIGNING <ls_id>.
      CLEAR ls_split.
      LOOP AT it_dokil ASSIGNING <ls_dokil> WHERE id = <ls_id>-id.
        INSERT <ls_dokil> INTO TABLE ls_split-dokil.
      ENDLOOP.

      IF ls_split-dokil IS INITIAL.
        CONTINUE.
      ENDIF.

      ls_split-id   = <ls_id>-id.
      ls_split-name = <ls_id>-name.
      IF ls_split-name IS INITIAL.
        ls_split-name = 'LONGTEXTS'.
      ENDIF.

      APPEND ls_split TO rt_split.
    ENDLOOP.

  ENDMETHOD.


  METHOD zif_abapgit_longtexts~changed_by.

    DATA: lt_longtexts TYPE zif_abapgit_longtexts=>ty_longtexts.
    FIELD-SYMBOLS: <ls_longtext> TYPE zif_abapgit_longtexts=>ty_longtext.

    lt_longtexts = read( iv_object_name  = iv_object_name
                         iv_longtext_id  = iv_longtext_id
                         it_dokil        = it_dokil
                         iv_clear_fields = abap_false ).

    READ TABLE lt_longtexts INDEX 1 ASSIGNING <ls_longtext>.
    IF sy-subrc = 0.
      rv_user = <ls_longtext>-head-tdluser.
      IF rv_user IS INITIAL.
        rv_user = <ls_longtext>-head-tdfuser.
      ENDIF.
    ENDIF.

  ENDMETHOD.


  METHOD zif_abapgit_longtexts~delete.

    DATA: lt_dokil  TYPE zif_abapgit_definitions=>ty_dokil_tt,
          lv_object TYPE dokil-object.

    FIELD-SYMBOLS: <ls_dokil> TYPE dokil.

    lv_object = escape_name(
      iv_longtext_id = iv_longtext_id
      iv_object_name = iv_object_name ).

    SELECT * FROM dokil
      INTO TABLE lt_dokil
      WHERE id = iv_longtext_id AND object LIKE lv_object ESCAPE '#'
      ORDER BY PRIMARY KEY.

    LOOP AT lt_dokil ASSIGNING <ls_dokil>.

      CALL FUNCTION 'DOCU_DEL'
        EXPORTING
          id       = <ls_dokil>-id
          langu    = <ls_dokil>-langu
          object   = <ls_dokil>-object
          typ      = <ls_dokil>-typ
        EXCEPTIONS
          ret_code = 1
          OTHERS   = 2.

      IF sy-subrc <> 0.
        zcx_abapgit_exception=>raise_t100( ).
      ENDIF.

    ENDLOOP.

  ENDMETHOD.


  METHOD zif_abapgit_longtexts~deserialize_aff.

    DATA ls_docu         TYPE zif_abapgit_aff_docu_v1=>ty_main.
    DATA ls_docu_info    TYPE dokil.
    DATA ls_head         TYPE thead.
    DATA lt_lines        TYPE tline_tab.
    DATA lt_dokil        TYPE zif_abapgit_definitions=>ty_dokil_tt.
    DATA lv_object       TYPE dokil-object.
    DATA lv_docu_object  TYPE doku_obj.
    DATA lv_json_string  TYPE string.
    DATA lv_version      TYPE dokvers.
    DATA lo_json_handler TYPE REF TO zcl_abapgit_json_handler.
    DATA lx_exception    TYPE REF TO cx_root.

    FIELD-SYMBOLS <ls_docu_line> TYPE zif_abapgit_aff_docu_v1=>ty_line.
    FIELD-SYMBOLS <ls_line>      TYPE tline.
    FIELD-SYMBOLS <ls_dokil>     TYPE dokil.

    lv_object = escape_name(
      iv_longtext_id = iv_longtext_id
      iv_object_name = iv_object_name ).

    IF io_files->contains_file( iv_extra = 'docu'
                                iv_ext   = 'json' ) = abap_true.

      lv_json_string = io_files->read_string(
        iv_extra = 'docu'
        iv_ext   = 'json' ).

      CREATE OBJECT lo_json_handler.

      TRY.
          lo_json_handler->deserialize(
            EXPORTING
              iv_content = lv_json_string
            IMPORTING
              ev_data    = ls_docu ).
        CATCH cx_root INTO lx_exception.
          zcx_abapgit_exception=>raise_with_text( lx_exception ).
      ENDTRY.

      LOOP AT ls_docu-lines ASSIGNING <ls_docu_line>.
        APPEND INITIAL LINE TO lt_lines ASSIGNING <ls_line>.
        <ls_line>-tdformat = <ls_docu_line>-format.
        <ls_line>-tdline   = <ls_docu_line>-line.
      ENDLOOP.

      lv_docu_object = iv_object_name.

      CALL FUNCTION 'DOCU_INIT'
        EXPORTING
          id     = iv_longtext_id
          langu  = iv_main_language
          object = lv_docu_object
          typ    = c_docu_type_general
        IMPORTING
          xdokil = ls_docu_info.

      lv_version = ls_docu_info-version.

      ls_head-tdobject = 'DOKU'.
      ls_head-tdname   = iv_object_name.
      ls_head-tdid     = iv_longtext_id.
      ls_head-tdspras  = iv_main_language.

      CALL FUNCTION 'DOCU_UPDATE'
        EXPORTING
          head    = ls_head
          state   = c_docu_state_active
          typ     = c_docu_type_general
          version = lv_version
        TABLES
          line    = lt_lines.

    ENDIF.

    SELECT * FROM dokil
      INTO TABLE lt_dokil
      WHERE id = iv_longtext_id
      AND object LIKE lv_object ESCAPE '#'
      AND masterlang = abap_true
      ORDER BY PRIMARY KEY.

    LOOP AT lt_dokil ASSIGNING <ls_dokil>
        WHERE langu <> iv_main_language
        OR object <> iv_object_name
        OR typ <> c_docu_type_general.

      CALL FUNCTION 'DOCU_DEL'
        EXPORTING
          id       = <ls_dokil>-id
          langu    = <ls_dokil>-langu
          object   = <ls_dokil>-object
          typ      = <ls_dokil>-typ
        EXCEPTIONS
          ret_code = 1
          OTHERS   = 2.

      IF sy-subrc <> 0.
        zcx_abapgit_exception=>raise_t100( ).
      ENDIF.

    ENDLOOP.

    IF ls_docu-lines IS INITIAL.
      READ TABLE lt_dokil TRANSPORTING NO FIELDS WITH KEY
        langu  = iv_main_language
        object = iv_object_name
        typ    = c_docu_type_general.
      IF sy-subrc = 0.
        CALL FUNCTION 'DOCU_DEL'
          EXPORTING
            id       = iv_longtext_id
            langu    = iv_main_language
            object   = iv_object_name
            typ      = c_docu_type_general
          EXCEPTIONS
            ret_code = 1
            OTHERS   = 2.

        IF sy-subrc <> 0.
          zcx_abapgit_exception=>raise_t100( ).
        ENDIF.
      ENDIF.
    ENDIF.

  ENDMETHOD.


  METHOD zif_abapgit_longtexts~deserialize.

    DATA: lt_longtexts    TYPE zif_abapgit_longtexts=>ty_longtexts,
          lv_object       TYPE dokil-object,
          lt_dokil        TYPE zif_abapgit_definitions=>ty_dokil_tt,
          lv_no_main_lang TYPE dokil-masterlang.

    FIELD-SYMBOLS: <ls_longtext> TYPE zif_abapgit_longtexts=>ty_longtext,
                   <ls_dokil>    TYPE dokil.

    lv_object = escape_name(
      iv_longtext_id = iv_longtext_id
      iv_object_name = iv_object_name ).

    ii_xml->read(
      EXPORTING
        iv_name = iv_longtext_name
      CHANGING
        cg_data = lt_longtexts ).

    LOOP AT lt_longtexts ASSIGNING <ls_longtext>.

      lv_no_main_lang = boolc( <ls_longtext>-dokil-masterlang IS INITIAL ).

      CALL FUNCTION 'DOCU_UPDATE'
        EXPORTING
          head          = <ls_longtext>-head
          state         = c_docu_state_active
          typ           = <ls_longtext>-dokil-typ
          version       = <ls_longtext>-dokil-version
          no_masterlang = lv_no_main_lang
        TABLES
          line          = <ls_longtext>-lines.

    ENDLOOP.

    " Read existing texts and check if they were deserialized above
    " If not, delete the texts
    SELECT * FROM dokil
      INTO TABLE lt_dokil
      WHERE id = iv_longtext_id AND object LIKE lv_object ESCAPE '#'
      ORDER BY PRIMARY KEY.

    LOOP AT lt_dokil ASSIGNING <ls_dokil>.

      READ TABLE lt_longtexts TRANSPORTING NO FIELDS WITH KEY
        dokil-id     = <ls_dokil>-id
        dokil-langu  = <ls_dokil>-langu
        dokil-object = <ls_dokil>-object
        dokil-typ    = <ls_dokil>-typ.
      IF sy-subrc <> 0.
        CALL FUNCTION 'DOCU_DEL'
          EXPORTING
            id       = <ls_dokil>-id
            langu    = <ls_dokil>-langu
            object   = <ls_dokil>-object
            typ      = <ls_dokil>-typ
          EXCEPTIONS
            ret_code = 1
            OTHERS   = 2.

        IF sy-subrc <> 0.
          zcx_abapgit_exception=>raise_t100( ).
        ENDIF.
      ENDIF.

    ENDLOOP.

  ENDMETHOD.


  METHOD zif_abapgit_longtexts~serialize.

    rt_longtexts = read( iv_object_name = iv_object_name
                         iv_longtext_id = iv_longtext_id
                         it_dokil       = it_dokil
                         io_i18n_params = io_i18n_params ).

    IF rt_longtexts IS SUPPLIED.
      RETURN.
    ENDIF.

    ii_xml->add( iv_name = iv_longtext_name
                 ig_data = rt_longtexts ).

  ENDMETHOD.

  METHOD zif_abapgit_longtexts~serialize_aff.

    DATA ls_longtext     LIKE LINE OF rt_longtexts.
    DATA ls_docu         TYPE zif_abapgit_aff_docu_v1=>ty_main.
    DATA ls_tdline       LIKE LINE OF ls_longtext-lines.
    DATA ls_line         LIKE LINE OF ls_docu-lines.
    DATA lo_json_handler TYPE REF TO zcl_abapgit_json_handler.
    DATA lv_xstr         TYPE xstring.
    DATA lx_exception    TYPE REF TO cx_root.


    rt_longtexts = read( iv_object_name    = iv_object_name
                         iv_longtext_id    = iv_longtext_id
                         it_dokil          = it_dokil
                         iv_main_lang_only = abap_true ).

    IF rt_longtexts IS SUPPLIED.
      RETURN.
    ENDIF.

    READ TABLE rt_longtexts INDEX 1 INTO ls_longtext.
    IF sy-subrc <> 0.
      RETURN.
    ENDIF.

    ls_docu-format_version = '1'.
    LOOP AT ls_longtext-lines INTO ls_tdline.
      CLEAR ls_line.
      ls_line-format = ls_tdline-tdformat.
      ls_line-line   = ls_tdline-tdline.
      INSERT ls_line INTO TABLE ls_docu-lines.
    ENDLOOP.

    CREATE OBJECT lo_json_handler.

    TRY.
        lv_xstr = lo_json_handler->serialize( ls_docu ).
      CATCH cx_root INTO lx_exception.
        zcx_abapgit_exception=>raise_with_text( lx_exception ).
    ENDTRY.

    io_files->add_string(
      iv_string = zcl_abapgit_convert=>xstring_to_string_utf8( lv_xstr )
      iv_extra  = 'docu'
      iv_ext    = 'json' ).

  ENDMETHOD.


  METHOD zif_abapgit_longtexts~serialize_multiple.

    TYPES:
      BEGIN OF ty_group,
        object   TYPE dokil-object,
        id_range TYPE ty_id_range,
      END OF ty_group.

    DATA: lt_groups    TYPE STANDARD TABLE OF ty_group WITH DEFAULT KEY,
          ls_id_range  TYPE LINE OF ty_id_range,
          lv_object    TYPE dokil-object,
          lv_raw_obj   TYPE dokil-object,
          lv_prefix    TYPE c LENGTH 30,
          lv_all_hit   TYPE abap_bool,
          lt_dokil     TYPE zif_abapgit_definitions=>ty_dokil_tt,
          lt_dokil_all TYPE zif_abapgit_definitions=>ty_dokil_tt,
          lt_seen_ids  TYPE HASHED TABLE OF dokil-id WITH UNIQUE KEY table_line,
          lt_split     TYPE ty_dokil_by_id_tt,
          lt_longtexts TYPE zif_abapgit_longtexts=>ty_longtexts.

    FIELD-SYMBOLS: <ls_id>     LIKE LINE OF it_longtext_ids,
                   <ls_group>  TYPE ty_group,
                   <ls_prefix> LIKE LINE OF gt_preloaded_prefix_dokil,
                   <ls_split>  LIKE LINE OF lt_split.

    IF it_longtext_ids IS INITIAL.
      RETURN.
    ENDIF.

    lv_all_hit = gv_preloaded.
    lv_raw_obj = iv_object_name.

    LOOP AT it_longtext_ids ASSIGNING <ls_id>.
      IF <ls_id>-id IS INITIAL.
        zcx_abapgit_exception=>raise( |serialize_longtexts parameter error| ).
      ENDIF.
      IF iv_object_name CA '#'.
        zcx_abapgit_exception=>raise( |Invalid name for longtext: { <ls_id>-id } { iv_object_name }| ).
      ENDIF.

      IF lv_all_hit = abap_true.
        READ TABLE gt_preloaded_prefix_keys TRANSPORTING NO FIELDS
          WITH TABLE KEY id = <ls_id>-id object = lv_raw_obj.
        IF sy-subrc <> 0.
          lv_all_hit = abap_false.
        ENDIF.
      ENDIF.
    ENDLOOP.

    IF lv_all_hit = abap_true.
      lv_prefix = iv_object_name.
      LOOP AT it_longtext_ids ASSIGNING <ls_id>.
        INSERT <ls_id>-id INTO TABLE lt_seen_ids.
        IF sy-subrc <> 0.
          CONTINUE.
        ENDIF.
        LOOP AT gt_preloaded_prefix_dokil ASSIGNING <ls_prefix>
            WHERE id = <ls_id>-id AND prefix = lv_prefix.
          APPEND <ls_prefix>-dokil TO lt_dokil_all.
        ENDLOOP.
      ENDLOOP.
      filter_dokil(
        EXPORTING
          io_i18n_params = io_i18n_params
        CHANGING
          ct_dokil       = lt_dokil_all ).
    ELSE.
      LOOP AT it_longtext_ids ASSIGNING <ls_id>.
        lv_object = escape_name(
          iv_longtext_id = <ls_id>-id
          iv_object_name = iv_object_name ).

        READ TABLE lt_groups ASSIGNING <ls_group> WITH KEY object = lv_object.
        IF sy-subrc <> 0.
          APPEND INITIAL LINE TO lt_groups ASSIGNING <ls_group>.
          <ls_group>-object = lv_object.
        ENDIF.

        CLEAR ls_id_range.
        ls_id_range-sign   = 'I'.
        ls_id_range-option = 'EQ'.
        ls_id_range-low    = <ls_id>-id.
        INSERT ls_id_range INTO TABLE <ls_group>-id_range.
      ENDLOOP.

      LOOP AT lt_groups ASSIGNING <ls_group>.
        lt_dokil = select_dokil(
          it_id_range    = <ls_group>-id_range
          iv_object      = <ls_group>-object
          io_i18n_params = io_i18n_params ).

        APPEND LINES OF lt_dokil TO lt_dokil_all.
      ENDLOOP.
    ENDIF.

    IF lt_dokil_all IS INITIAL.
      RETURN.
    ENDIF.

    lt_split = split_by_id(
      it_longtext_ids = it_longtext_ids
      it_dokil        = lt_dokil_all ).

    LOOP AT lt_split ASSIGNING <ls_split>.
      lt_longtexts = read(
        iv_object_name = iv_object_name
        iv_longtext_id = <ls_split>-id
        it_dokil       = <ls_split>-dokil
        io_i18n_params = io_i18n_params ).

      ii_xml->add(
        iv_name = <ls_split>-name
        ig_data = lt_longtexts ).
    ENDLOOP.

  ENDMETHOD.
ENDCLASS.
