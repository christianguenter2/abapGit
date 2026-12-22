CLASS zcl_abapgit_oo_base DEFINITION
  PUBLIC
  ABSTRACT
  CREATE PROTECTED.

  PUBLIC SECTION.

    INTERFACES zif_abapgit_oo_object_fnc .
    CONSTANTS c_cp_program_type TYPE c LENGTH 1 VALUE 'K'.
    CONSTANTS c_include_program_type TYPE c LENGTH 1 VALUE 'I'.
    CONSTANTS c_ip_program_type TYPE c LENGTH 1 VALUE 'J'.

    CLASS-METHODS preload
      IMPORTING
        !it_objects TYPE zcl_abapgit_serialize=>ty_parallel_objects.
    CLASS-METHODS clear_preload.
    CLASS-METHODS get_textpool_languages
      IMPORTING
        !iv_prog            TYPE progname
        !iv_main_langu      TYPE sy-langu
        !it_langu_filter    TYPE zif_abapgit_environment=>ty_system_language_filter
      RETURNING
        VALUE(rt_languages) TYPE zif_abapgit_definitions=>ty_sap_langu_tab.
    CLASS-METHODS get_docu_languages
      IMPORTING
        !iv_id              TYPE dokhl-id
        !iv_clsname         TYPE seoclsname
        !iv_main_langu      TYPE sy-langu
        !it_langu_filter    TYPE zif_abapgit_environment=>ty_system_language_filter OPTIONAL
      RETURNING
        VALUE(rt_languages) TYPE zif_abapgit_definitions=>ty_sap_langu_tab.
    " True if the class was preloaded and its CS include contains the current active source
    CLASS-METHODS is_cs_preloaded
      IMPORTING
        !iv_clsname         TYPE seoclsname
      RETURNING
        VALUE(rv_preloaded) TYPE abap_bool.

  PROTECTED SECTION.
    CLASS-METHODS:
      convert_attrib_to_vseoattrib
        IMPORTING iv_clsname           TYPE seoclsname
                  it_attributes        TYPE zif_abapgit_oo_object_fnc=>ty_obj_attribute_tt
        RETURNING VALUE(rt_vseoattrib) TYPE seoo_attributes_r.

  PRIVATE SECTION.
    TYPES:
      BEGIN OF ty_d010tinf,
        prog     TYPE progname,
        language TYPE spras,
      END OF ty_d010tinf,
      BEGIN OF ty_dokhl_key,
        id     TYPE dokhl-id,
        object TYPE dokhl-object,
      END OF ty_dokhl_key,
      BEGIN OF ty_dokhl,
        id     TYPE dokhl-id,
        object TYPE dokhl-object,
        langu  TYPE dokhl-langu,
      END OF ty_dokhl,
      BEGIN OF ty_preloaded_attr,
        clsname   TYPE seoclsname,
        cmpname   TYPE seocmpname,
        attbusobj TYPE seobusobj,
        attkeyfld TYPE seokeyfld,
        exposure  TYPE seoexpose,
      END OF ty_preloaded_attr,
      BEGIN OF ty_include,
        progname TYPE progname,
        udat     TYPE d,
        utime    TYPE t,
      END OF ty_include,
      ty_includes TYPE SORTED TABLE OF ty_include WITH UNIQUE KEY progname,

      " Keep the requested keys even when a query returns no rows.
      BEGIN OF ty_batch,
        classes    TYPE HASHED TABLE OF seoclsname WITH UNIQUE KEY table_line,
        classpools TYPE HASHED TABLE OF progname WITH UNIQUE KEY table_line,
        docu_keys  TYPE HASHED TABLE OF ty_dokhl_key WITH UNIQUE KEY id object,
        d010tinf   TYPE SORTED TABLE OF ty_d010tinf WITH UNIQUE KEY prog language,
        dokhl      TYPE SORTED TABLE OF ty_dokhl WITH UNIQUE KEY id object langu,
        attributes TYPE SORTED TABLE OF ty_preloaded_attr WITH NON-UNIQUE KEY clsname cmpname,
        current_cs TYPE HASHED TABLE OF seoclsname WITH UNIQUE KEY table_line,
      END OF ty_batch.

    CONSTANTS c_docu_state_active TYPE dokstate VALUE 'A'. " See include SDOC_CONSTANTS

    CLASS-DATA gs_batch TYPE ty_batch.

    DATA mv_skip_test_classes TYPE abap_bool .

    CLASS-METHODS preload_current_cs.
    CLASS-METHODS is_cs_current
      IMPORTING
        !iv_cs_name       TYPE progname
        !iv_methods       TYPE i
        !it_includes      TYPE ty_includes
      RETURNING
        VALUE(rv_current) TYPE abap_bool.

ENDCLASS.



CLASS ZCL_ABAPGIT_OO_BASE IMPLEMENTATION.


  METHOD clear_preload.

    CLEAR gs_batch.

  ENDMETHOD.


  METHOD get_docu_languages.

    FIELD-SYMBOLS <ls_row> LIKE LINE OF gs_batch-dokhl.

    READ TABLE gs_batch-docu_keys TRANSPORTING NO FIELDS
      WITH TABLE KEY id = iv_id object = iv_clsname.
    IF sy-subrc = 0.
      LOOP AT gs_batch-dokhl ASSIGNING <ls_row> WHERE id = iv_id AND object = iv_clsname.
        APPEND <ls_row>-langu TO rt_languages.
      ENDLOOP.
    ELSE.
      SELECT DISTINCT langu FROM dokhl INTO TABLE rt_languages
        WHERE id     = iv_id
          AND object = iv_clsname
        ORDER BY langu.
    ENDIF.

    DELETE rt_languages WHERE table_line NOT IN it_langu_filter OR table_line = iv_main_langu.

  ENDMETHOD.


  METHOD get_textpool_languages.

    FIELD-SYMBOLS <ls_row> LIKE LINE OF gs_batch-d010tinf.

    READ TABLE gs_batch-classpools TRANSPORTING NO FIELDS WITH TABLE KEY table_line = iv_prog.
    IF sy-subrc = 0.
      LOOP AT gs_batch-d010tinf ASSIGNING <ls_row> WHERE prog = iv_prog.
        APPEND <ls_row>-language TO rt_languages.
      ENDLOOP.
    ELSE.
      SELECT DISTINCT language FROM d010tinf INTO TABLE rt_languages
        WHERE r3state = 'A'
          AND prog    = iv_prog
        ORDER BY language.
    ENDIF.

    DELETE rt_languages WHERE table_line NOT IN it_langu_filter AND table_line <> iv_main_langu.

  ENDMETHOD.


  METHOD preload.

    DATA: ls_docu_key TYPE ty_dokhl_key,
          lv_clsname  TYPE seoclsname.

    FIELD-SYMBOLS <ls_object> LIKE LINE OF it_objects.

    clear_preload( ).

    LOOP AT it_objects ASSIGNING <ls_object>.
      lv_clsname = <ls_object>-tadir-obj_name.
      CASE <ls_object>-tadir-object.
        WHEN 'CLAS'.
          ls_docu_key-id = 'CL'.
          INSERT lv_clsname INTO TABLE gs_batch-classes.
          INSERT cl_oo_classname_service=>get_classpool_name( lv_clsname ) INTO TABLE gs_batch-classpools.
        WHEN 'INTF'.
          ls_docu_key-id = 'IF'.
        WHEN OTHERS.
          CONTINUE.
      ENDCASE.
      ls_docu_key-object = lv_clsname.
      INSERT ls_docu_key INTO TABLE gs_batch-docu_keys.
    ENDLOOP.

    IF gs_batch-docu_keys IS INITIAL.
      RETURN.
    ENDIF.

    SELECT id object langu FROM dokhl INTO TABLE gs_batch-dokhl
      FOR ALL ENTRIES IN gs_batch-docu_keys
      WHERE id     = gs_batch-docu_keys-id
        AND object = gs_batch-docu_keys-object. "#EC CI_SUBRC

    IF gs_batch-classes IS NOT INITIAL.
      SELECT prog language FROM d010tinf INTO TABLE gs_batch-d010tinf
        FOR ALL ENTRIES IN gs_batch-classpools
        WHERE prog    = gs_batch-classpools-table_line
          AND r3state = 'A'. "#EC CI_SUBRC

      SELECT clsname cmpname attbusobj attkeyfld exposure FROM seocompodf INTO TABLE gs_batch-attributes
        FOR ALL ENTRIES IN gs_batch-classes
        WHERE clsname = gs_batch-classes-table_line
          AND ( attbusobj <> space OR attkeyfld <> space )
          AND version = '1'. "#EC CI_SUBRC

      preload_current_cs( ).
    ENDIF.

  ENDMETHOD.


  METHOD preload_current_cs.

    TYPES: BEGIN OF ty_count,
             clsname TYPE seoclsname,
             methods TYPE i,
           END OF ty_count.

    DATA: lt_classes   TYPE RANGE OF seoclsname,
          ls_class     LIKE LINE OF lt_classes,
          lt_programs  TYPE RANGE OF progname,
          ls_program   LIKE LINE OF lt_programs,
          lt_includes  TYPE ty_includes,
          lt_cache     TYPE HASHED TABLE OF ty_count WITH UNIQUE KEY clsname,
          ls_cache     LIKE LINE OF lt_cache,
          lt_methods   TYPE HASHED TABLE OF ty_count WITH UNIQUE KEY clsname,
          ls_methods   LIKE LINE OF lt_methods,
          lv_cs_name   TYPE progname,
          lv_cache_tab TYPE tabname VALUE 'SEO_CS_CACHE'.

    ls_class-sign     = 'I'.
    ls_class-option   = 'EQ'.
    ls_program-sign   = 'I'.
    ls_program-option = 'CP'.
    LOOP AT gs_batch-classes INTO ls_class-low.
      APPEND ls_class TO lt_classes.
      lv_cs_name = cl_oo_classname_service=>get_cs_name( ls_class-low ).
      CONCATENATE lv_cs_name(31) '*' INTO ls_program-low.
      APPEND ls_program TO lt_programs.
    ENDLOOP.

    " The table does not exist in older releases, there the source is read as before
    TRY.
        SELECT clsname no_of_method_impls FROM (lv_cache_tab) INTO TABLE lt_cache
          WHERE clsname IN lt_classes. "#EC CI_SUBRC
      CATCH cx_sy_dynamic_osql_error cx_sy_open_sql_db.
        RETURN.
    ENDTRY.
    IF lt_cache IS INITIAL.
      RETURN.
    ENDIF.

    SELECT progname udat utime FROM reposrc INTO TABLE lt_includes
      WHERE progname IN lt_programs AND r3state = 'A'. "#EC CI_SUBRC

    SELECT classname COUNT( * ) FROM tmdir BYPASSING BUFFER INTO TABLE lt_methods
      WHERE classname IN lt_classes AND methodindx <> 0
      GROUP BY classname. "#EC CI_SUBRC

    LOOP AT lt_cache INTO ls_cache.
      CLEAR ls_methods.
      READ TABLE lt_methods INTO ls_methods WITH TABLE KEY clsname = ls_cache-clsname.
      IF ls_methods-methods = ls_cache-methods AND is_cs_current(
          iv_cs_name  = cl_oo_classname_service=>get_cs_name( ls_cache-clsname )
          iv_methods  = ls_cache-methods
          it_includes = lt_includes ) = abap_true.
        INSERT ls_cache-clsname INTO TABLE gs_batch-current_cs.
      ENDIF.
    ENDLOOP.

  ENDMETHOD.


  METHOD is_cs_current.

    " Same rule as CL_OO_CLIF_SOURCE_HELPER: no section or method include is newer than the CS include

    DATA: lv_methods  TYPE i,
          lv_sections TYPE i,
          lv_suffix   TYPE c LENGTH 10.

    FIELD-SYMBOLS: <ls_cs>      LIKE LINE OF it_includes,
                   <ls_include> LIKE LINE OF it_includes.

    READ TABLE it_includes ASSIGNING <ls_cs> WITH TABLE KEY progname = iv_cs_name.
    IF sy-subrc <> 0 OR <ls_cs>-udat IS INITIAL.
      RETURN.
    ENDIF.

    LOOP AT it_includes ASSIGNING <ls_include> WHERE progname >= iv_cs_name(30).
      IF <ls_include>-progname(30) <> iv_cs_name(30).
        EXIT.
      ENDIF.
      lv_suffix = <ls_include>-progname+30.
      IF lv_suffix(2) = 'CM'.
        lv_methods = lv_methods + 1.
      ELSEIF lv_suffix = 'CU' OR lv_suffix = 'CO' OR lv_suffix = 'CI'.
        lv_sections = lv_sections + 1.
      ELSE.
        CONTINUE.
      ENDIF.
      IF <ls_include>-udat IS INITIAL OR <ls_include>-udat > <ls_cs>-udat
          OR ( <ls_include>-udat = <ls_cs>-udat AND <ls_include>-utime > <ls_cs>-utime ).
        RETURN.
      ENDIF.
    ENDLOOP.

    rv_current = boolc( lv_sections = 3 AND lv_methods = iv_methods ).

  ENDMETHOD.


  METHOD is_cs_preloaded.

    READ TABLE gs_batch-current_cs TRANSPORTING NO FIELDS WITH TABLE KEY table_line = iv_clsname.
    rv_preloaded = boolc( sy-subrc = 0 ).

  ENDMETHOD.


  METHOD convert_attrib_to_vseoattrib.
    FIELD-SYMBOLS: <ls_attribute>  LIKE LINE OF it_attributes,
                   <ls_vseoattrib> LIKE LINE OF rt_vseoattrib.

    LOOP AT it_attributes ASSIGNING <ls_attribute>.
      INSERT INITIAL LINE INTO TABLE rt_vseoattrib ASSIGNING <ls_vseoattrib>.
      MOVE-CORRESPONDING <ls_attribute> TO <ls_vseoattrib>.
      <ls_vseoattrib>-clsname = iv_clsname.
      <ls_vseoattrib>-state = seoc_state_implemented.
      <ls_vseoattrib>-exposure = <ls_attribute>-exposure.
      UNASSIGN <ls_vseoattrib>.
    ENDLOOP.
    UNASSIGN <ls_attribute>.
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~add_to_activation_list.
    zcl_abapgit_objects_activation=>add_item( is_item ).
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~create.
    ASSERT 0 = 1. "Subclass responsibility
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~create_documentation.
    CALL FUNCTION 'DOCU_UPD'
      EXPORTING
        id            = iv_id
        langu         = iv_language
        object        = iv_object_name
        no_masterlang = iv_no_masterlang
        state         = c_docu_state_active
      TABLES
        line          = it_lines
      EXCEPTIONS
        ret_code      = 1
        OTHERS        = 2.
    IF sy-subrc <> 0.
      zcx_abapgit_exception=>raise_t100( ).
    ENDIF.
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~create_sotr.
    ASSERT 0 = 1. "Subclass responsibility
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~delete.
    ASSERT 0 = 1. "Subclass responsibility
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~delete_documentation.
    CALL FUNCTION 'DOCU_DEL'
      EXPORTING
        id       = iv_id
        langu    = iv_language
        object   = iv_object_name
        typ      = 'E'
      EXCEPTIONS
        ret_code = 1
        OTHERS   = 2.
    IF sy-subrc <> 0.
      zcx_abapgit_exception=>raise( 'Error from DOCU_DEL' ).
    ENDIF.
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~deserialize_source.
    ASSERT 0 = 1. "Subclass responsibility
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~exists.
    ASSERT 0 = 1. "Subclass responsibility
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~generate_locals.
    ASSERT 0 = 1. "Subclass responsibility
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~get_class_properties.
    ASSERT 0 = 1. "Subclass responsibility
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~get_includes.
    ASSERT 0 = 1. "Subclass responsibility
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~get_interface_properties.
    ASSERT 0 = 1. "Subclass responsibility
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~get_skip_test_classes.
    rv_skip = mv_skip_test_classes.
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~insert_text_pool.
    ASSERT 0 = 1. "Subclass responsibility
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~read_attributes.
    DATA ls_attr LIKE LINE OF rt_attributes.
    FIELD-SYMBOLS <ls_preloaded> LIKE LINE OF gs_batch-attributes.

    READ TABLE gs_batch-classes TRANSPORTING NO FIELDS WITH TABLE KEY table_line = iv_object_name.
    IF sy-subrc = 0.
      LOOP AT gs_batch-attributes ASSIGNING <ls_preloaded> WHERE clsname = iv_object_name.
        MOVE-CORRESPONDING <ls_preloaded> TO ls_attr.
        APPEND ls_attr TO rt_attributes.
      ENDLOOP.
      RETURN.
    ENDIF.

    SELECT cmpname attbusobj attkeyfld exposure
      FROM seocompodf
      INTO CORRESPONDING FIELDS OF TABLE rt_attributes
      WHERE clsname = iv_object_name
        AND ( attbusobj <> space OR attkeyfld <> space )
        AND version = '1'
      ORDER BY PRIMARY KEY.
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~read_descriptions_class.
    FIELD-SYMBOLS <ls_description> LIKE LINE OF rt_descriptions.

    " Only translations i.e. not the main language
    SELECT * FROM seoclasstx INTO TABLE rt_descriptions
            WHERE clsname   = iv_object_name
              AND langu    <> iv_language
              AND descript <> ''
            ORDER BY PRIMARY KEY.                         "#EC CI_SUBRC

    LOOP AT rt_descriptions ASSIGNING <ls_description>.
      CLEAR <ls_description>-clsname.
    ENDLOOP.
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~read_descriptions_compo.
    FIELD-SYMBOLS <ls_description> LIKE LINE OF rt_descriptions.

    IF iv_language IS INITIAL.
      " load all languages
      SELECT * FROM seocompotx INTO TABLE rt_descriptions
             WHERE clsname   = iv_object_name
               AND descript <> ''
             ORDER BY PRIMARY KEY.                        "#EC CI_SUBRC
    ELSE.
      " load main language
      SELECT * FROM seocompotx INTO TABLE rt_descriptions
              WHERE clsname   = iv_object_name
                AND langu     = iv_language
                AND descript <> ''
              ORDER BY PRIMARY KEY.                       "#EC CI_SUBRC
    ENDIF.

    LOOP AT rt_descriptions ASSIGNING <ls_description>.
      CLEAR <ls_description>-clsname.
    ENDLOOP.
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~read_descriptions_subco.
    FIELD-SYMBOLS <ls_description> LIKE LINE OF rt_descriptions.

    IF iv_language IS INITIAL.
      " load all languages
      SELECT * FROM seosubcotx INTO TABLE rt_descriptions
             WHERE clsname   = iv_object_name
               AND descript <> ''
             ORDER BY PRIMARY KEY.                        "#EC CI_SUBRC
    ELSE.
      " load main language
      SELECT * FROM seosubcotx INTO TABLE rt_descriptions
              WHERE clsname   = iv_object_name
                AND langu     = iv_language
                AND descript <> ''
              ORDER BY PRIMARY KEY.                       "#EC CI_SUBRC
    ENDIF.

    LOOP AT rt_descriptions ASSIGNING <ls_description>.
      CLEAR <ls_description>-clsname.
    ENDLOOP.
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~read_documentation.
    DATA: lv_state TYPE dokstate,
          lt_lines TYPE tlinetab.

    READ TABLE gs_batch-docu_keys TRANSPORTING NO FIELDS
      WITH TABLE KEY id = iv_id object = iv_object_name.
    IF sy-subrc = 0.
      READ TABLE gs_batch-dokhl TRANSPORTING NO FIELDS
        WITH TABLE KEY id = iv_id object = iv_object_name langu = iv_language.
      IF sy-subrc <> 0.
        RETURN.
      ENDIF.
    ENDIF.

    CALL FUNCTION 'DOCU_GET'
      EXPORTING
        id                     = iv_id
        langu                  = iv_language
        object                 = iv_object_name
        version_active_or_last = space " retrieve active version
      IMPORTING
        dokstate               = lv_state
      TABLES
        line                   = lt_lines
      EXCEPTIONS
        no_docu_on_screen      = 1
        no_docu_self_def       = 2
        no_docu_temp           = 3
        ret_code               = 4
        OTHERS                 = 5.
    IF sy-subrc = 0 AND lv_state = c_docu_state_active.
      rt_lines = lt_lines.
    ELSE.
      CLEAR rt_lines.
    ENDIF.
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~read_sotr.
    ASSERT 0 = 1. "Subclass responsibility
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~read_superclass.
    SELECT SINGLE refclsname FROM seometarel INTO rv_superclass
      WHERE clsname = iv_classname
        AND reltype = '2'.
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~read_text_pool.
    ASSERT 0 = 1. "Subclass responsibility
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~serialize_abap.
    DATA lo_oo_serializer TYPE REF TO zcl_abapgit_oo_serializer.
    CREATE OBJECT lo_oo_serializer.
    CASE iv_type.
      WHEN seop_ext_class_locals_def.
        rt_source = lo_oo_serializer->serialize_locals_def( is_class_key ).
      WHEN seop_ext_class_locals_imp.
        rt_source = lo_oo_serializer->serialize_locals_imp( is_class_key ).
      WHEN seop_ext_class_macros.
        rt_source = lo_oo_serializer->serialize_macros( is_class_key ).
      WHEN seop_ext_class_testclasses.
        rt_source = lo_oo_serializer->serialize_testclasses( is_class_key ).
        mv_skip_test_classes = lo_oo_serializer->are_test_classes_skipped( ).
      WHEN OTHERS.
        rt_source = lo_oo_serializer->serialize_abap_clif_source( is_class_key ).
    ENDCASE.
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~syntax_check.
    ASSERT 0 = 1. "Subclass responsibility
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~update_descriptions_class.
    DATA lt_descriptions LIKE it_descriptions.
    DATA ls_description LIKE LINE OF it_descriptions.

    " Make sure we keep main language
    SELECT * FROM seoclasstx INTO TABLE lt_descriptions
      WHERE clsname = is_key-clsname AND langu = iv_language
      ORDER BY PRIMARY KEY.

    LOOP AT it_descriptions INTO ls_description WHERE langu <> iv_language.
      ls_description-clsname = is_key-clsname.
      INSERT ls_description INTO TABLE lt_descriptions.
    ENDLOOP.

    DELETE FROM seoclasstx WHERE clsname = is_key-clsname. "#EC CI_SUBRC
    INSERT seoclasstx FROM TABLE lt_descriptions.         "#EC CI_SUBRC
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~update_descriptions_compo.
    DATA lt_descriptions LIKE it_descriptions.
    DATA lt_components   TYPE seo_components.
    DATA ls_description  LIKE LINE OF it_descriptions.
    DATA lv_lang         TYPE tadir-masterlang.

    FIELD-SYMBOLS <ls_description> LIKE LINE OF it_descriptions.
    FIELD-SYMBOLS <ls_component> TYPE vseocompdf.

    lt_descriptions = it_descriptions.
    LOOP AT lt_descriptions ASSIGNING <ls_description>.
      <ls_description>-clsname = is_key-clsname.
    ENDLOOP.

    " make sure to not damage VSEO* views by deleting texts of all components - an empty text must be kept!!
    SELECT * FROM vseocompdf INTO TABLE lt_components
      WHERE clsname = is_key-clsname
        AND version <> seoc_version_deleted
        AND state = seoc_state_implemented
        AND alias = seox_false ORDER BY clsname cmpname version.

    IF lt_components IS NOT INITIAL.
      SELECT SINGLE masterlang FROM tadir INTO lv_lang
        WHERE pgmid = 'R3TR' AND ( object = 'CLAS' OR object = 'INTF' )
          AND obj_name = is_key-clsname.                "#EC CI_GENBUFF
      IF sy-subrc <> 0.
        lv_lang = sy-langu.
      ENDIF.

      LOOP AT lt_components ASSIGNING <ls_component>.
        READ TABLE lt_descriptions TRANSPORTING NO FIELDS WITH KEY
          clsname = is_key-clsname
          cmpname = <ls_component>-cmpname.
        IF sy-subrc <> 0.
          ls_description-clsname = is_key-clsname.
          ls_description-cmpname = <ls_component>-cmpname.
          ls_description-langu  = lv_lang.
          ls_description-descript = space.
          APPEND ls_description TO lt_descriptions.
        ENDIF.
      ENDLOOP.
    ENDIF.

    DELETE FROM seocompotx WHERE clsname = is_key-clsname. "#EC CI_SUBRC
    INSERT seocompotx FROM TABLE lt_descriptions.         "#EC CI_SUBRC
  ENDMETHOD.


  METHOD zif_abapgit_oo_object_fnc~update_descriptions_subco.
    DATA lt_descriptions  LIKE it_descriptions.
    DATA lt_subcomponents TYPE seo_subcomponents.
    DATA ls_description   LIKE LINE OF it_descriptions.
    DATA lv_lang          TYPE tadir-masterlang.

    FIELD-SYMBOLS <ls_description> LIKE LINE OF it_descriptions.
    FIELD-SYMBOLS <ls_subcomponent> TYPE vseosubcdf.

    lt_descriptions = it_descriptions.
    LOOP AT lt_descriptions ASSIGNING <ls_description>.
      <ls_description>-clsname = is_key-clsname.
    ENDLOOP.

    " make sure to not damage VSEO* views by deleting texts of all subcomponents - an empty text must be kept!!
    SELECT * FROM vseosubcdf INTO TABLE lt_subcomponents
      WHERE clsname = is_key-clsname
        AND version <> seoc_version_deleted ORDER BY clsname cmpname sconame version.

    IF lt_subcomponents IS NOT INITIAL.
      SELECT SINGLE masterlang FROM tadir INTO lv_lang
        WHERE pgmid = 'R3TR' AND ( object = 'CLAS' OR object = 'INTF' )
          AND obj_name = is_key-clsname.                "#EC CI_GENBUFF
      IF sy-subrc <> 0.
        lv_lang = sy-langu.
      ENDIF.

      LOOP AT lt_subcomponents ASSIGNING <ls_subcomponent>.
        READ TABLE lt_descriptions TRANSPORTING NO FIELDS WITH KEY
          clsname = is_key-clsname
          cmpname = <ls_subcomponent>-cmpname
          sconame = <ls_subcomponent>-sconame.
        IF sy-subrc <> 0.
          ls_description-clsname = is_key-clsname.
          ls_description-cmpname = <ls_subcomponent>-cmpname.
          ls_description-sconame = <ls_subcomponent>-sconame.
          ls_description-langu  = lv_lang.
          ls_description-descript = space.
          APPEND ls_description TO lt_descriptions.
        ENDIF.
      ENDLOOP.
    ENDIF.

    DELETE FROM seosubcotx WHERE clsname = is_key-clsname. "#EC CI_SUBRC
    INSERT seosubcotx FROM TABLE lt_descriptions.         "#EC CI_SUBRC
  ENDMETHOD.
ENDCLASS.
