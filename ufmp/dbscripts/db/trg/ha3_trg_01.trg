PROMPT Creating trigger 'ha3_trg_01'

-- Triggers for ZB_SORTIMENTSLISTE_VIEW

CREATE OR REPLACE TRIGGER ha3_trg_01
 INSTEAD OF
  INSERT OR DELETE OR UPDATE
 ON zb_sortiment_art_vl_view
REFERENCING NEW AS NEW OLD AS OLD
DECLARE
  l_step varchar2(100);
begin
 if updating then
    if nvl(:old.verarb_kz,0) != nvl(:new.verarb_kz,0)
    or :new.session_id is not null
    then
        update ZB_PROJEKT_ART_VL_XD
        set export_kz          = decode(:new.error ,NULL, :new.verarb_kz, 0),
            export_session_id  = :new.session_id,
            AEND_PERS_NR =  substr(C21k99.Get_User_ID,1,12)
        where projekt_art_vl_xd_id = :old.projekt_art_vl_xd_id;
        -- Behandlung zu terminierender Artikel im Falle von Sperrstat=2
        if :old.sperr_status=2 then 
            update ZB_PROJEKT_ART_VL_XD 
            set gueltig_bis  = trunc(sysdate),
                AEND_PERS_NR =  substr(C21k99.Get_User_ID,1,12)
            where projekt_art_vl_xd_id = :old.projekt_art_vl_xd_id
            and   trunc(sysdate) between gueltig_ab and  gueltig_bis;

            update zb_projektartikel_xd
            set gueltig_bis  = trunc(sysdate),
                AEND_PERS_NR =  substr(C21k99.Get_User_ID,1,12)
            where projektartikel_xd_id = :old.projektartikel_id
            and   trunc(sysdate) between gueltig_ab and gueltig_bis;

           begin
              delete from ZB_PROJEKT_ART_VL_XD
              where projekt_art_vl_xd_id = :old.projekt_art_vl_xd_id
              and   gueltig_ab  > trunc(sysdate) ;
            
              delete from zb_projektartikel_xd
              where projektartikel_xd_id = :old.projektartikel_id
              and   gueltig_ab  > trunc(sysdate) ;
             exception
                when others then
                   raise_application_Error(-20012, 'TRG ZB_T_EXPORTFEHLER, Art-No '
                    || to_char(:old.art_nr) ||' can not be deleted '|| SQLERRM);

             end ;
        end if;
        
    end if;

    if nvl(:old.error,'null') != nvl(:new.error,'null')
    then
        begin
           l_step := 'STEP INSERT ';
            insert into ZB_T_EXPORTFEHLER
            (projekt_id,
            art_nr,
            var,
            gebi_nr,
            lief_nr,
            hier_lfd,
            error_text,
            session_id)
            values
            (:old.id,
            :old.art_nr,
            :old.var,
            :old.gebi_nr,
            :old.lief_nr,
            :old.hier_lfd_vl,
            :new.error,
            :new.session_id);
         exception
            when dup_val_on_index then
                 l_step := 'STEP UPDATE ';
                  update ZB_T_EXPORTFEHLER
                  set   error_text      = :new.error,
                        session_id      = :new.session_id
                  where projekt_id      = :old.id
                  and   art_nr          = :old.art_nr
                  and   var             = :old.var
                  and   gebi_nr         = :old.gebi_nr
                  and   lief_nr         = :old.lief_nr
                  and   hier_lfd        = :old.hier_lfd_vl;
          end;
     end if;
 else
   raise_application_Error(-20011,
         'TRG ZB_T_EXPORTFEHLER: operation not allowed on this view ');
 end if;

exception
    when others then
       raise_application_Error(-20010, 'TRG ZB_T_EXPORTFEHLER '||l_step||
          SQLERRM);

end;
/