FUNCTION z_abapgit_serialize_batch.
*"----------------------------------------------------------------------
*"*"Local Interface:
*"  IMPORTING
*"     VALUE(IV_OBJECTS) TYPE  XSTRING
*"     VALUE(IV_ABAP_LANGUAGE_VERS) TYPE  UCCHECK
*"     VALUE(IV_LANGUAGE) TYPE  SY-LANGU
*"     VALUE(IV_SUPPRESS_PO_COMMENTS) TYPE  CHAR1
*"     VALUE(IT_TRANSLATION_LANGS) TYPE  TFPLAISO
*"     VALUE(IV_USE_LXE) TYPE  CHAR1
*"  EXPORTING
*"     VALUE(EV_RESULT) TYPE  XSTRING
*"----------------------------------------------------------------------
  " Serializes several objects in one task, see ZCL_ABAPGIT_SERIALIZE

  DATA: lt_objects     TYPE zcl_abapgit_serialize=>ty_parallel_objects,
        lt_tadir       TYPE zif_abapgit_definitions=>ty_tadir_tt,
        lt_results     TYPE zcl_abapgit_serialize=>ty_parallel_results,
        ls_result      LIKE LINE OF lt_results,
        lx_error       TYPE REF TO zcx_abapgit_exception,
        ls_i18n_params TYPE zif_abapgit_definitions=>ty_i18n_params,
        lv_all_mlo     TYPE abap_bool,
        lt_checked     TYPE zcl_abapgit_objects_activation=>ty_item_keys,
        lt_inactive    TYPE zcl_abapgit_objects_activation=>ty_item_keys,
        ls_key         TYPE zcl_abapgit_objects_activation=>ty_item_key.

  FIELD-SYMBOLS <ls_object> LIKE LINE OF lt_objects.


  " Without objects the task would return no results, and its objects would look deleted
  IMPORT data = lt_objects FROM DATA BUFFER iv_objects. "#EC CI_SUBRC
  ASSERT sy-subrc = 0.

  ls_i18n_params-main_language         = iv_language.
  ls_i18n_params-suppress_po_comments  = iv_suppress_po_comments.
  ls_i18n_params-use_lxe               = iv_use_lxe.
  ls_i18n_params-translation_languages = it_translation_langs.

  lv_all_mlo = boolc( lt_objects IS NOT INITIAL ).
  LOOP AT lt_objects ASSIGNING <ls_object>.
    APPEND <ls_object>-tadir TO lt_tadir.
    IF <ls_object>-main_language_only = abap_false.
      lv_all_mlo = abap_false.
    ENDIF.
    IF <ls_object>-active_checked = abap_true.
      ls_key-obj_type = <ls_object>-tadir-object.
      ls_key-obj_name = <ls_object>-tadir-obj_name.
      INSERT ls_key INTO TABLE lt_checked.
      IF <ls_object>-inactive = abap_true.
        INSERT ls_key INTO TABLE lt_inactive.
      ENDIF.
    ENDIF.
  ENDLOOP.
  TRY.
      zcl_abapgit_longtexts=>preload(
        it_tadir              = lt_tadir
        iv_main_language_only = lv_all_mlo ).
      zcl_abapgit_oo_base=>preload( lt_objects ).
      zcl_abapgit_sotr_handler=>preload( lt_tadir ).
      zcl_abapgit_sots_handler=>preload( lt_tadir ).
      IF lt_checked IS NOT INITIAL.
        zcl_abapgit_objects_activation=>set_inactive_cache(
          it_checked  = lt_checked
          it_inactive = lt_inactive ).
      ENDIF.

      LOOP AT lt_objects ASSIGNING <ls_object>.
        CLEAR ls_result.
        ls_result-path                                 = <ls_object>-tadir-path.
        ls_result-file_item-item-obj_type              = <ls_object>-tadir-object.
        ls_result-file_item-item-obj_name              = <ls_object>-tadir-obj_name.
        ls_result-file_item-item-devclass              = <ls_object>-tadir-devclass.
        ls_result-file_item-item-srcsystem             = <ls_object>-tadir-srcsystem.
        ls_result-file_item-item-origlang              = <ls_object>-tadir-masterlang.
        ls_result-file_item-item-abap_language_version = iv_abap_language_vers.

        " TADIR rows of transportable objects remain until the transport is released
        IF zcl_abapgit_objects=>exists( ls_result-file_item-item ) = abap_false.
          ls_result-not_found = abap_true.
        ELSE.
          ls_i18n_params-main_language_only = <ls_object>-main_language_only.
          TRY.
              ls_result-file_item = zcl_abapgit_objects=>serialize(
                is_item        = ls_result-file_item-item
                io_i18n_params = zcl_abapgit_i18n_params=>new( is_params = ls_i18n_params ) ).
            CATCH zcx_abapgit_exception INTO lx_error.
              ls_result-error = lx_error->get_text( ).
          ENDTRY.
        ENDIF.

        APPEND ls_result TO lt_results.
      ENDLOOP.
    CLEANUP.
      zcl_abapgit_longtexts=>clear_preload( ).
      zcl_abapgit_oo_base=>clear_preload( ).
      zcl_abapgit_sotr_handler=>clear_preload( ).
      zcl_abapgit_sots_handler=>clear_preload( ).
      zcl_abapgit_objects_activation=>clear_inactive_cache( ).
  ENDTRY.

  zcl_abapgit_longtexts=>clear_preload( ).
  zcl_abapgit_oo_base=>clear_preload( ).
  zcl_abapgit_sotr_handler=>clear_preload( ).
  zcl_abapgit_sots_handler=>clear_preload( ).
  zcl_abapgit_objects_activation=>clear_inactive_cache( ).

  EXPORT data = lt_results TO DATA BUFFER ev_result.

ENDFUNCTION.
