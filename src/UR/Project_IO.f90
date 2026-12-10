!-------------------------------------------------------------------------------------------------!
! This file is part of UncertRadio.
!
!    UncertRadio is free software: you can redistribute it and/or modify
!    it under the terms of the GNU General Public License as published by
!    the Free Software Foundation, either version 3 of the License, or
!    (at your option) any later version.
!
!    UncertRadio is distributed in the hope that it will be useful,
!    but WITHOUT ANY WARRANTY; without even the implied warranty of
!    MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
!    GNU General Public License for more details.
!
!    You should have received a copy of the GNU General Public License
!    along with UncertRadio. If not, see <http://www.gnu.org/licenses/>.
!
!-------------------------------------------------------------------------------------------------!
module Project_IO

    use UR_types, only: rn, charv
    use CHF, only: ucase

    private
    public  :: ProRead, ProSave, project_format

    ! One module for reading and writing project files. The storage format
    ! is recognised from the file name (see project_format): .CSV projects
    ! are handled by ProRead_CSV and ProSave_CSV, all other names are the
    ! native .TXP format. Further output formats only need a new pair of
    ! internal procedures and one case in project_format.

contains

    function project_format(fname) result(fmt)

        ! Recognises the storage format of a project file name.
        ! Known formats: TXP (native) and CSV; extend here
        ! together with a new read/write procedure pair.

        character(len=*), intent(in) :: fname
        character(len=8)             :: fmt

        character(len=:), allocatable :: up
        integer                       :: i1

        up = adjustl(ucase(fname))
        i1 = len_trim(up)
        fmt = 'TXP'
        if(i1 > 4) then
            if(up(i1-3:i1) == '.CSV') fmt = 'CSV'
        end if

    end function project_format

    ! #######################################################################

    subroutine ProRead()

        ! reads in a project file of format .TXP; it calls ProRead_CSV for the
        ! case of a CSV formatted project file.
        ! See chapter 3.6 "Structure of the project file" of the UncertRadio
        ! documentation for more information.
        ! It finally calls TransferToGTK to transfer the data into the GTK GUI.

        !     Copyright (C) 2014-2026  Günter Kanisch

        use, intrinsic :: iso_c_binding,       only: c_null_ptr,c_null_char, c_associated, c_ptr

        use gtk,                    only: GTK_BUTTONS_OK,GTK_MESSAGE_ERROR
        use top,                    only: FinditemS,idpt,WrStatusbar,RealModA1,CharModA1,IntModA1,LogModA1, &
                                          InitVarsTV6,ModVarsTV2,CharModStr
        USE ur_general_globals,     only: open_project_parts,modSymb,copyEQ,batest_user,fname,gross_negative, &
                                          gum_restricted,kmodeltype,project_loadw,proStartNew, &
                                          fileToSimulate,FDecM,GspkDT,covTB,FcalDT,MDDT, &
                                          fname, batf, batest_user, bat_serial
        USE UR_Gleich_globals,      only: Messwert,Stdunc,Symbole,symtyp,einheit,bedeutung,IVTl,IAR,SDformel, &
                                          SDwert,HBreite,Titeltext,Formeltext,FormeltextFit,cvformel, &
                                          SymboleG,ixdanf,coverf,icovtyp,ifehl,ilam_binom,ip_binom,itm_binom, &
                                          kbgv_binom,ISymbA,IsymbB,knumEGr,kEGr,ngrs,nab,nmu,SymboleA, &
                                          SymboleB,coverin,loadingPro,meanID,nvarsMD,refdataMD,missingval, &
                                          xdataMD,MDpoint,MDpointrev,MDused,k_MDtyp,nvalsMD,CovarVal,CorrVal, &
                                          ncov,SymboleX,symtypX,knetto,kbrutto,kbrutto_name,knetto_name, &
                                          CVFormel,covarvalSV,fBayMD, umeanMD,nvMD,smeanMD,meanMD,MDtyp,nmodf
        USE UR_DLIM,                only: kalpha,kbeta,alpha,beta,GamDistAdd,W1minusG
        USE UR_Linft,               only: ifit,nwei,nkovzr,kfitmeth,ndefall,CCtitle,CFaelldatum,CStartzeit, &
                                          d0impulse,d0messzeit,dbimpulse,dbzrate,defineallxt,dmesszeit, &
                                          dnetrate,export_r,FitCalCurve,FitDecay,fitmeth,kal_Polgrad,kfitmeth, &
                                          kpearson,kPMLE,linfzbase,mfitfix,nchannels,ndatmax,nkalpts,nkovzr, &
                                          numd,SumEval_fit,use_UfitKal,use_WTLS,sdbzrate,d0zrate,sd0zrate, &
                                          sdnetrate,xkalib,uxkalib,ykalib,uykalib,use_absTimeStart, &
                                          Kal_fixp1
        USE UR_Gspk1Fit,            only: ecorruse,FBT,Gamspk1_Fit,varadd_rn,WMextSD,unitradio,erg,gnetrate, &
                                          RateCB,RateBG,SDRateBG,effi,sdeffi,pgamm,sdpgamm,fatt,sdfatt, &
                                          fcoinsu,SDfcoinsu,kdatmax,guse,UnitR_effi_old,UnitR_pgamm_old, kmwtyp  !!!! 2025.01.23 GK
        use Rout,                   only: MessageShow,UpdateProName,WDPutSelRadio,WDPutEntryDouble, &
                                          WDPutEntryDouble,WDGetCheckMenuItem,WDSetCheckMenuItem,   &
                                          WDSetComboboxAct,WDPutSelRadioMenu,WDPutEntryString, &
                                          WTreeViewGetStrArray,WTreeViewPutDoubleCell, &
                                          WDSetCheckButton,WDputEntryInt,WDGetComboboxAct

        use Brandt,                 only: pnorm
        use UR_gtk_globals,         only: consoleout_gtk,item_setintern
        use RdSubs,                 only: TransferToGTK
        use UR_params,              only: EPS1MIN
        use CHF,                    only: ucase, flfu
        use file_io,                only: charv, read_text_file
        use LSTfillT,               only: WDListstoreFill_table
        use translation_module,     only: T => get_translation

        use UR_DecChain,            only: apply_separation,DCBuildupAtSepar,DCcommMeasmt, &
                                          chaincode,ChainSelected, DCnuclide,DCsymbT12,DCsymbLambda, &
                                          DCsymbEffiA,DCsymbEffiB,DCsymbEffiC,DCsymbYield,N_nuclides, &
                                          DChain_read_data,DCindx,DChain,DChainEGr
        use file_io,                only: logger

        implicit none

        external funcsKB

        character(:), allocatable :: ttext,text,text2,str1
        character(len=60)         :: csymbol
        integer                   :: k,ios,i,i1,i2,i3,imenu1,i22,kuseUfit,nv,j,jj              ! kmwtyp
        integer                   :: kWTLS,kk, iz0,k22,rmode,nbb,nddanf,kkL, nrec, resp
        integer                   :: enc_state
        type(charv), allocatable  :: lines(:)
        integer                   :: i_l

        LOGICAL                   :: ugr,cvgr,fit,abgr,gsp1gr,conda
        character(len=150)        :: subs,tmeanid
        integer                   :: jv,mm1, error_str_conv,iv,kc,kim,ksep,nnch
        character(len=15)         :: ModelType
        character(len=60)         :: cdummy
        character(len=max(len(fileToSimulate),len(fname)) + 32) :: fname_tmp
        character(len=4096)       :: log_str

        !-----------------------------------------------------------------------


        ifehl = 0
        allocate(character(len=800)  :: text,text2)
        allocate(character(len=1500) :: ttext)
        allocate(character(len=150)  :: str1)

        proStartNew = .false.
        Gum_restricted = .false.

        GamDistAdd = 0.0_rn    !  since 30.11.2019; new condition following ISO 11929:2019

        ! Add the individual filename at the begin for each project:
        if (batf .or. batest_user .or. bat_serial) then
            call logger(66, "   ")
            call logger(66, "Project:  " // trim(fname))
        else
            call logger(66, "Project:  " // trim(fname), new=.true.)
        end if

        text2 = ucase(fname)
        i1 = LEN_TRIM(text2)
        if(project_format(fname) == 'CSV') then
            deallocate(text,text2)
            deallocate(ttext)
            if(allocated(text)) deallocate(text)
            if(allocated(text2)) deallocate(text2)
            if(allocated(ttext)) deallocate(ttext)

            call ProRead_CSV()
            return
        end if

        item_setintern = .true.

        if(.not.open_project_parts .or. (open_project_parts .and. copyEQ)) then
            if(allocated(Formeltext)) deallocate(Formeltext)
            allocate(Formeltext(100))
            Formeltext(1)%s = ' '

            if(allocated(FormeltextFit)) deallocate(FormeltextFit)
            allocate(FormeltextFit(50))
            FormeltextFit(1)%s = ' '

            if(allocated(Titeltext)) deallocate(Titeltext)
            allocate(Titeltext(50))
            Titeltext(1)%s = ' '
        end if

        fit = .FALSE.
        if(.not.open_project_parts) then
            FitDecay = .false.
            SumEval_fit = .false.
            DChain = .false.           ! 16.12.2024
            DChainEGr = .false.        ! 27.12.2024
            Gamspk1_Fit = .false.      ! 18.11.2025
        end if

        if( .not. open_project_parts) then
            fname_tmp = fname
        else
            fname_tmp = fileToSimulate
        end if

        fname_tmp = flfu(fname_tmp, error_str_conv)
        if (error_str_conv > 0) write(*,*) 'Warning, could not convert file_name ' // &
                                           'to local encoding: ' // trim(fname_tmp)

        if(.not. open_project_parts) call UpdateProName(fname)

        ! the whole file is read in one go; text_files detects and corrects the
        ! encoding (doctrine: project files are UTF-8; foreign-saved files may
        ! be CP1252 or carry a BOM); lines(i_l)%s are consumed directly below
        call read_text_file(trim(fname_tmp), lines, ios, enc_state)
        i_l = 0
        if (enc_state == 2) call logger(66, 'ProRead: file is not UTF-8, read as Windows (CP1252): ' // trim(fname))
        if (enc_state == 3) call logger(66, 'ProRead: file is UTF-16, not supported as such: ' // trim(fname))

        if(consoleout_gtk) WRITE(0,*) 'PR: A',' ios=',int(ios,2)
        if(ios /= 0) then
            str1 = T('File cannot be opened') // ": " // trim(fname)
            call MessageShow(trim(str1), GTK_BUTTONS_OK, "ProRead:", resp,mtype=GTK_MESSAGE_ERROR)
            ifehl = 1
            goto 9000             ! return
        end if
        if(open_project_parts .and. FDecM) goto 1030
        if(open_project_parts .and. GspkDT) goto 1050
        if(open_project_parts .and. covTB) goto 50
        if(open_project_parts .and. FcalDT) goto 65

        if(open_project_parts .and. MDDT) goto 1115      ! 21.9.2023
        if(consoleout_gtk) WRITE(0,*) 'PR: B',' ios=',int(ios,2)
        if(.not.open_project_parts .or. (open_project_parts .and. copyEQ)) then
            i_l = i_l + 1
            do while (i_l <= size(lines))
                ttext = lines(i_l)%s
                if(index(ttext,'@Titeltext:') > 0) exit
                i_l = i_l + 1
            end do
            if(i_l > size(lines)) then      ! ran past the end: marker not found
                i_l = size(lines)
                ios = -1
                ifehl = 1
                return
            end if
            nrec = 0
            do while (i_l < size(lines))
                nrec = nrec + 1
                i_l = i_l + 1
                ttext = lines(i_l)%s
                if(index(ttext,'@Formeltext:') > 0) then
                    nrec = nrec - 1
                    exit
                else
                    Titeltext(nrec)%s = trim(ttext)
                    ! write(55,'(a)') Titeltext(nrec)%s     ! xxxxxxxx
                end if
            end do
            if(index(ttext,'@Formeltext:') == 0) then   ! ran past the end: no marker
                ios = -1
                ifehl = 1
                return
            end if
            call CharModA1(Titeltext,nrec)
            if(consoleout_gtk) WRITE(0,*) 'PR: B1',' ios=',int(ios,2)
            nrec = 0
            do while (i_l < size(lines))
                nrec = nrec + 1
                i_l = i_l + 1
                ttext = lines(i_l)%s
                if(index(ttext,'@FormeltextFit:') > 0 .or. index(ttext,'@Symbole-GRID:') > 0) then
                    nrec = nrec - 1
                    exit
                else
                    Formeltext(nrec)%s = trim(ttext)
                    ! write(55,'(a)') Formeltext(nrec)%s
                    if(index(ucase(ttext),'SUMEVAL') > 0) then
                        fit = .false.
                        SumEval_fit = .true.
                    end if
                    if(index(ucase(ttext),'LINFIT') > 0) then
                        fit = .true.
                        FitDecay = .true.
                    end if
                    ! folgende 6 Zeilen neu:
                    if(index(ucase(ttext),'SDECAY') > 0) then        ! 27.12.2024
                      DChain = .true.
                    end if
                    if(index(ucase(ttext),'GAMSPK1') > 0) then        ! 18.11.2025
                      Gamspk1_Fit = .true.
                    end if

                end if
            end do
            if(index(ttext,'@FormeltextFit:') == 0 .and. index(ttext,'@Symbole-GRID:') == 0) then
                ios = -1                            ! ran past the end: no marker
                ifehl = 1
                return
            end if
            if(consoleout_gtk) WRITE(0,*) 'PR: B2',' ios=',int(ios,2)
            call CharModA1(Formeltext,nrec)
            ! write(55,*) 'Formeltext: nrec=',nrec,' ubound=',ubound(Formeltext,dim=1)
            if(consoleout_gtk) WRITE(0,*) 'PR: B3',' ios=',int(ios,2)
            if(index(ttext,'@FormeltextFit:') > 0) then
                nrec = 0
                do while (i_l < size(lines))
                    nrec = nrec + 1
                    i_l = i_l + 1
                    ttext = lines(i_l)%s
                    if(index(ttext,'@Symbole-GRID:') > 0) then
                        nrec = nrec - 1
                        exit
                    else
                        FormeltextFit(nrec)%s = trim(ttext)
                        ! write(55,'(a)') FormeltextFit(nrec)%s
                    end if
                end do
                call CharModA1(FormeltextFit,nrec)
                fit = .true.
                if(nrec == 0) then
                    deallocate(FormelTextFit)
                    fit = .false.
                end if
            else
                deallocate(FormeltextFit)
                fit = .false.
            end if
            if(consoleout_gtk) WRITE(0,*) 'PR: B4',' ios=',int(ios,2)
            ! write(55,*) 'fit=',fit,' SumEval_fit=',SumEval_fit,'FitDecay=',FitDecay

            ! write(log_str,*) 'ProRead: Titeltext ======================================'
            ! call logger(66, log_str)
            ! write(log_str,*) trim(titeltext)
            ! call logger(66, log_str)
            ! write(log_str,*) 'ProRead: Titeltext ======================================'
            ! call logger(66, log_str)

            goto 30
30          continue

            ! write(log_str,*) 'ProRead 30 : Titeltext ======================================'
            ! call logger(66, log_str)
            ! write(log_str,*) trim(titeltext)
            ! call logger(66, log_str)
            ! write(log_str,*) 'ProRead 30 : Titeltext ======================================'
            ! call logger(66, log_str)

            ! write(log_str,*) 'ProRead 30 : Formeltext ======================================'
            ! call logger(66, log_str)
            ! write(log_str,*) trim(Formeltext)
            ! call logger(66, log_str)
            ! write(log_str,*) 'ProRead 30 : Formeltext ======================================'
            ! call logger(66, log_str)

            if(.not.batest_user .and..not.open_project_parts) then
                write(log_str,*) 'Titeltext='
                call logger(55, log_str)
                do i=1,size(titeltext)
                    write(log_str,*) titeltext(i)%s
                    call logger(55, log_str)
                end do
                write(log_str,*) 'Formeltext='
                call logger(55, log_str)
                do i=1,size(Formeltext)
                    write(log_str,*) Formeltext(i)%s
                    call logger(55, log_str)
                end do
                if(fit .or. SumEval_fit) then
                    if(allocated(FormeltextFit)) then
                        if(fit) FitDecay = .true.
                        nmodf = size(FormeltextFit)        ! 29.1.2024
                        write(log_str,*) 'FormeltextFit='
                        call logger(55, log_str)
                        do i=1,nmodf                      ! 29.1.2024
                            write(log_str,*) FormeltextFit(i)%s
                            call logger(55, log_str)
                        end do
                    end if
                END if
            end if
            if(open_project_parts .and. copyEQ) goto 9000

        end if

        deallocate(ttext)
        if(consoleout_gtk) write(0,*) 'PR: C',' ios=',int(ios,2)

        if(.not.open_project_parts .or. (open_project_parts .and. modSymb)) then
            i_l = 0
            i_l = i_l + 1
            do while (i_l <= size(lines))
                text = lines(i_l)%s
                ! write(0,*) 'PR_226: text=',trim(text)
                i1 = INDEX(text,'@Symbole-')
                if(i1 > 0) EXIT
                i_l = i_l + 1
            end do
            if(i_l > size(lines)) then      ! ran past the end: marker not found
                i_l = size(lines)
                ios = -1
                text = ' '
            end if

            nchannels = 1
            ios = -1
            text = ' '
            if(i_l < size(lines)) then
                i_l = i_l + 1
                text = lines(i_l)%s
                ios = 0
            end if
            i1 = INDEX(text,'=')
            if(TRIM(text(1:i1-1)) == 'nchs') then
                read(text(i1+1:),*) nchannels
            else
                nchannels = 1
                i_l = i_l - 1     ! the line is not 'nchs=': re-read it as nEGr line
            end if

            knumEGr = 0
            ios = -1
            text = ' '
            if(i_l < size(lines)) then
                i_l = i_l + 1
                text = lines(i_l)%s
                ios = 0
            end if
            i1 = INDEX(text,'=')
            if(TRIM(text(1:i1-1)) == 'nEGr') then
                read(text(i1+1:),*) knumEGr
                kEGr = 1
            else
                knumEGr = 1
                kEGr = 1
                i_l = i_l - 1     ! the line is not 'nEGr=': re-read it as ngrs line
            end if

            ios = -1
            text = ' '
            if(i_l < size(lines)) then
                i_l = i_l + 1
                text = lines(i_l)%s
                ios = 0
            end if
            i1 = INDEX(text,'=')
            if(i1 > 0) then
                read(text(i1+1:),*) ngrs
            else
                read(text,*) ngrs
            END if

            ios = -1
            text = ' '
            if(i_l < size(lines)) then
                i_l = i_l + 1
                text = lines(i_l)%s
                ios = 0
            end if
            i1 = INDEX(text,'=')
            if(i1 > 0) then
                read(text(i1+1:),*) nab
            else
                read(text,*) nab
            END if

            ios = -1
            text = ' '
            if(i_l < size(lines)) then
                i_l = i_l + 1
                text = lines(i_l)%s
                ios = 0
            end if
            i1 = INDEX(text,'=')
            if(i1 > 0) then
                read(text(i1+1:),*) nmu
            else
                read(text,*) nmu
            END if

            if(nmu < ngrs-nab) nmu = ngrs - nab
        end if
        if(consoleout_gtk) WRITE(0,*) 'PR: D',' ios=',int(ios,2)

        if(.not.batest_user) then
            write(log_str,'(1x)')
            call logger(55, log_str)
            write(log_str,'(3(a,i0))') 'ngrs=',ngrs,'  nab=',nab,'  nmu=',nmu
            call logger(55, log_str)
        end if

        if(.not.open_project_parts) then
            nbb = ngrs
            allocate(Symbole(nbb),SymboleG(nbb),symtyp(nbb),einheit(nbb),Bedeutung(nbb))
            allocate(IVTL(nbb),Messwert(nbb),StdUnc(nbb),SDformel(nbb),SDwert(nbb),HBreite(nbb),IAR(nbb))
            allocate(SymboleA(nbb),SymboleB(nbb))
        else
            if(modSymb) then
                allocate(SymboleX(ngrs),SymtypX(ngrs))
                call CharModA1(SymboleX,ngrs)
                call CharModA1(SymtypX,ngrs)
            end if
        end if

        conda = .false.    ! 2025.02.23 GK

        if(.not.open_project_parts .or. (open_project_parts .and. modSymb)) then
            nvarsMD = 0
            do k=1,ngrs
                ios = -1
                text = ' '
                if(i_l < size(lines)) then
                    i_l = i_l + 1
                    text = lines(i_l)%s
                    ios = 0
                end if
                ! write(55,*) 'satz ',int(k,2),' text=',trim(text)
                i1 = INDEX(text,'#')
                read(text(1:i1-1),'(a)') subs
                if(.not.open_project_parts) then
                    Symbole(k)%s = trim(subs)
                    SymboleG(k)%s = ucase(Symbole(k)%s)
                else
                    SymboleX(k)%s = trim(subs)
                end if

                text = TRIM(text(i1+1:))
                i1 = INDEX(text,'#')
                read(text(1:i1-1),'(a)') subs
                if(.not.open_project_parts) then
                    symtyp(k)%s = trim(subs)
                    ! write(55,*) 'Symbol=',trim(symbole(k)),'  Symtyp(k)=',symtyp(k)
                else
                    symtypx(k)%s = trim(subs)
                end if
                if(.not.open_project_parts) conda = ucase(symtyp(k)%s) == 'M'
                if(open_project_parts .and. modSymb) conda = ucase(symtypX(k)%s) == 'M'
                ! if(ucase(symtyp(k)%s) == 'M') then
                if(conda) then
                    if(nvarsMD == 0) then
                        allocate(MDpoint(1)); MDpoint(1) = 0
                        allocate(MDpointrev(1)); MDpointrev(1) = 0; call IntModA1(MDpointrev,ngrs)
                        allocate(MDused(1)); MDused(1) = .false.
                    end if
                    nvarsMD = nvarsMD + 1
                    if(nvarsMD > 1) call IntModA1(MDpoint,nvarsMD)
                    ! if(nvarsMD > 1) IntModeA1(MDpointrev,nvarsMD,1)  ! s.oben
                    if(nvarsMD > 1) call LogModA1(MDused,nvarsMD)
                    MDpoint(nvarsMD) = k
                    MDpointrev(k) = nvarsMD
                    MDused(nvarsMD) = .true.
                    write(log_str,'(3(a,i0))') 'k=',k,' MDpoint(nvarsMD)=',MDpoint(nvarsMD),' MDpointrev(k)=', &
                        MDpointrev(k)
                    call logger(55, log_str)
                end if
                if(.not.open_project_parts) then
                    text = TRIM(text(i1+1:))
                    i1 = INDEX(text,'#')
                    read(text(1:i1-1),'(a)') subs
                    Einheit(k)%s = trim(subs)

                    text = TRIM(text(i1+1:))
                    i1 = INDEX(text,'#')
                    read(text(1:i1-1),'(a)') subs
                    Bedeutung(k)%s = subs

                    if(.not.batest_user) then
                        WRITE(log_str,'(a,i2,10a)') 'k=',k,' ',Symbole(k)%s,' ',symtyp(k)%s, &
                        ' ',einheit(k)%s, ' ',bedeutung(k)%s
                        call logger(55, log_str)
                    end if
                end if

            end do
            if(consoleout_gtk) WRITE(0,*) 'PR: E',' ios=',int(ios,2),' next=@menu1'

            ! the '@Menu1' scan below starts right after the symbol grid; a
            ! re-scan of the symbol lines cannot find the marker (pattern b)
            i_l = i_l + 1
            do while (i_l <= size(lines))
                text = lines(i_l)%s
                i1 = INDEX(text,'@Menu1')
                if(i1 > 0) EXIT
                i_l = i_l + 1
            end do
            if(i_l > size(lines)) then      ! ran past the end: marker not found
                i_l = size(lines)
                ios = -1
                text = ' '
            end if

            ios = -1
            text = ' '
            if(i_l < size(lines)) then
                i_l = i_l + 1
                text = lines(i_l)%s
                ios = 0
            end if
            i1 = INDEX(text,'=')
            if(i1 > 0) then
                do j=3,1,-1
                    read(text(i1+1:),*,IOSTAT=ios) knetto(1:j)
                    if(ios == 0) exit
                end do
            else
                do j=3,1,-1
                    read(text,*,IOSTAT=ios) knetto(1:j)
                    if(ios == 0) exit
                end do
            END if

            ios = -1
            text = ' '
            if(i_l < size(lines)) then
                i_l = i_l + 1
                text = lines(i_l)%s
                ios = 0
            end if
            i1 = INDEX(text,'=')
            if(i1 > 0) then
                do j=3,1,-1
                    read(text(i1+1:),*,IOSTAT=ios) kbrutto(1:j)
                    if(ios == 0) exit
                end do
            else
                do j=3,1,-1
                    read(text,*,IOSTAT=ios) kbrutto(1:j)
                    if(ios == 0) exit
                end do
            END if
            !  write(log_str,'(a,3i3)') 'ProRead: knetto: ',knetto
            !  call logger(66, log_str)
            !  write(log_str,'(a,3i3)') 'ProRead: kbrutto: ',kbrutto
            !  call logger(66, log_str)

            if(allocated(kbrutto_name)) deallocate(kbrutto_name,knetto_name)
            allocate(kbrutto_name(knumEGr),knetto_name(knumEGr))
            do i=1,knumEGr
                if(kbrutto(i) > 0 .and. kbrutto(i) <= ngrs) kbrutto_name(i)%s = Symbole(kbrutto(i))%s
                if(knetto(i) > 0) knetto_name(i)%s = Symbole(knetto(i))%s
            end do

        end if

! if(open_project_parts .and. modSymb) goto 120

        i_l = i_l + 1
        do while (i_l <= size(lines))
            text = lines(i_l)%s
            i1 = INDEX(text,'@Unc-Grid')
            if(i1 > 0) EXIT
            i_l = i_l + 1
        end do
        if(i_l > size(lines)) then      ! ran past the end: marker not found
            i_l = size(lines)
            ios = -1
            text = ' '
        end if

! ngrs_new = ngrs
        ugr = .TRUE.
        do k=1,ngrs
            ios = -1
            text = ' '
            if(i_l < size(lines)) then
                i_l = i_l + 1
                text = lines(i_l)%s
                ios = 0
            end if
            if(INDEX(text,'@') == 1) then
                i_l = i_l - 1     ! leave the '@' line unconsumed for the scans below
                ugr = .FALSE.
                GOTO 50
            END if

            i1 = INDEX(text,'#')

            if(k > ubound(messwert,dim=1)) then   ! 21.9.2023 first time
                call CharModA1(SDformel,k)
                call IntModA1(IAR,k)
                call IntModA1(IVTL,k)
                call RealModA1(Messwert,k)
                call RealModA1(StdUnc,k)
                call RealModA1(SDWert,k)
                call RealModA1(HBreite,k)
                write(0,*) 'k=',int(k,2),' ngrs=',int(ngrs,2)
            end if


            read(text(1:i1-1),'(a)') Csymbol
            do jv = 2,8
                text = TRIM(text(i1+1:))
                i1 = INDEX(text,'#')
                !  if(jv == 2) write(55,*,decimal='point') 'Messwert-Feld: ',text(1:i1-1)
                if(jv == 2) read(text(1:i1-1),*,decimal='point') Messwert(k)
                !  write(55,*) real(Messwert(k),rn)

                if(jv == 3) read(text(1:i1-1),*) IVTL(k)
                if(IVTL(k) == 6) then
                    mm1 = index(text(1:i1), '6  #')
                    if(mm1 > 0) then
                        ! the case of an old txp-format of UR1:
                        IVTL(k) = 4     !(N+1)-rule
                    end if
                end if

                ! if(jv == 4) read(text(1:i1-1),'(a)') SDformel(k)
                if(jv == 4) SDformel(k)%s = text(1:i1-1)
                if(jv == 5) read(text(1:i1-1),*) SDWert(k)
                if(jv == 6) read(text(1:i1-1),*) HBreite(k)
                if(jv == 7) then
                    read(text(1:i1-1),*) IAR(k)
                    if(IAR(k) == 0) IAR(k) = 1        ! NLWKN-Kalfit enthält beim 18. Wert eine Null: darf nicht sein
                end if
                if(jv == 8) read(text(1:i1-1),*,decimal='point') StdUnc(k)

            end do
            if(.not.batest_user) then
                WRITE(log_str,'(a,i3,a,es12.5,a,i2,2a,2(a,es12.5),a,i0,a,es12.5)',decimal='point')  &
                'k=',k,' ',real(Messwert(k),8),' ',IVTL(k),' ',sdformel(k)%s, &
                ' ',real(sdwert(k),8),' ',real(HBreite(k),8),' ',IAR(k),' ',  &
                real(StdUnc(k),8)
                call logger(55, log_str)
            end if
        end do

50      CONTINUE

        if(open_project_parts .and. modSymb) then
            call WDListstoreFill_table('liststore_valunc',2, .true.)
            goto 120
        endif

        i_l = i_l + 1
        do while (i_l <= size(lines))
            text = lines(i_l)%s
            i1 = INDEX(text,'@')
            if(i1 == 1) EXIT
            i_l = i_l + 1
        end do
        if(i_l > size(lines)) then      ! ran past the end: marker not found
            i_l = size(lines)
            ios = -1
            text = ' '
        end if

        if(INDEX(text,'@Covar-Grid') == 0) then
            ! if(INDEX(text,'@Covar-Grid') > 0) then
            if(open_project_parts .and. covTB) goto 50
        else

            ! peek: only consume a genuine 'ncov=' line (former read + backspace)
            i1 = 0
            if(i_l < size(lines)) then
                i1 = index(lines(i_l+1)%s,'ncov=')
                if(i1 > 0) i_l = i_l + 1
            end if

            if(allocated(IsymbA)) deallocate(IsymbA,IsymbB,icovtyp,cvformel,covarval,corrval,covarvalSV)

            ! count the grid lines up to the next '@' without consuming them,
            ! so the consuming loop below re-reads them from the start
            k22 = 0
            k = i_l
            do while (k < size(lines))
                if(index(lines(k+1)%s,'@') > 0) exit   ! leave it for the loop below
                k22 = k22 + 1
                k = k + 1
            end do

            ! k22 = ncovmx
            rmode = 2
            ncov = k22

52          continue
            iz0 = 0
            cvgr = .TRUE.

            if(rmode == 2) then
                allocate(IsymbA(ncov),IsymbB(ncov),icovtyp(ncov),cvformel(ncov),covarval(ncov), &
                    corrval(ncov),covarvalSV(ncov))
                ISymbA = 0       ! 27.6.2023
                ISymbB = 0       !
                icovtyp = 1
            end if
            do k=1,ncov
                ios = -1
                text = ' '
                if(i_l < size(lines)) then
                    i_l = i_l + 1
                    text = lines(i_l)%s
                    ios = 0
                end if
                if(INDEX(text,'@') == 1) then
                    i_l = i_l - 1     ! leave the '@' line unconsumed for the scan below
                    if(k == 1) cvgr = .FALSE.
                    GOTO 55
                END if
                iz0 = iz0 + 1
                if(rmode == 1) cycle

                ! ncov = ncov + 1
                i1 = INDEX(text,'#')
                read(text(1:i1-1),*) ISymbA(k)
                ISymbA(k) = ISymbA(k) - 1

                text = TRIM(text(i1+1:))
                i1 = INDEX(text,'#')
                read(text(1:i1-1),*) ISymbB(k)
                ISymbB(k) = ISymbB(k) - 1

                text = TRIM(text(i1+1:))
                i1 = INDEX(text,'#')
                read(text(1:i1-1),*) icovtyp(k)

                text = TRIM(text(i1+1:))
                i1 = INDEX(text,'#')
                ! read(text(1:i1-1),'(a)') CVformel(k)%s
                CVformel(k)%s = trim(ucase(text(1:i1-1)))
                !  write(55,*) 'text=',trim(text),'  CVFormel(k)=',CVFormel(k)%s
                if(len_trim(CVFormel(k)%s) == 0) CVFormel(k)%s = '  '

                text = TRIM(text(i1+1:))
                i1 = INDEX(text,'#')
                read(text(1:i1-1),*,iostat=ios) CovarVal(k)
                if(ios /= 0) CovarVal(k) = missingval

                if(.not.batest_user) then
                    WRITE(log_str,'(a,i2,3(a,i3),a,a,a,es12.5)') 'k=',k,' ',ISymbA(k),' ',ISymbB(k),' ',icovtyp(k), &
                    ' ',CVformel(k)%s,' ',real(CovarVal(k),8)
                    call logger(55, log_str)
                end if

                if(icovtyp(k) == 2 .and. abs(covarval(k)-missingval) > EPS1MIN) then
                    CorrVal(k) = covarval(k)
                else
                    CorrVal(k) = 0.0_rn
                end if
                if(.false. .and. IsymbA(k) == IsymbB(k) .and. abs(Covarval(k) - missingval) < EPS1MIN) then
                    do i=k,k-1
                        SymboleA(i) = SymboleA(i+1)
                        SymboleB(i) = SymboleB(i+1)
                    end do
                    ncov = ncov - 1
                end if
            end do

            if(.not.batest_user) then
                write(log_str,*) 'ncov=',int(ncov,2)
                call logger(55, log_str)
            end if
            if(.false. .and. rmode == 1) then
                rmode = 2
                do i=1,iz0
                    i_l = i_l - 1
                end do
                goto 52
            end if
55          CONTINUE
            if(open_project_parts .and. covTB) then
                ! close (25)
                ! goto 9000
            end if

        END if

1030    continue
        ! write(0,*) '1030:   FDecM=',FDecm,' modSymb',modSymb

! if(.not.batest_user) WRITE(55,*) 'Zeile @Abkling-Grid:= ',TRIM(text)

        if(.not.open_project_parts .or. (open_project_parts .and. (modSymb .or. FDecM))) then
            if(ncov > 0) i_l = max(0, i_l - 1)   ! re-read the last line, as the old scan did
            kc = 0          ! added 12.7.2025 GK
1035        continue
            i_l = i_l + 1
            do while (i_l <= size(lines))
                text = lines(i_l)%s
                i1 = INDEX(text,'@')
                if(i1 == 1) EXIT
                i_l = i_l + 1
            end do
            if(i_l > size(lines)) then    ! ran past the end: marker not found
                i_l = size(lines)
                ios = -1
                text = ' '
            end if

            !--- 19.12.2024 GK
            if(INDEX(text,'@DChain:') > 0) then
            ! .
            ! .
            ! @Covar-Grid:
            ! @DChain:
            ! CHName=Chaincode=Pb-210-3N
            ! Pars= 3 1 1 1 0 0 3
            ! 1 #Pb-210 #lamPb210 #epsPb210 #  #  #etaPb #
            ! 2 #Bi-210 #lamBi210 #epsBi210 #  #  #etaBi #
            ! 3 #Po-210 #lamPo210 #epsPo210 #  #  #etaPo #
            ! @Sonstige:
            ! .
            ! .
            !        "DC": Decay chain
            !     CHName    : name of decay chain
            !     Pars=3 1 1 1 0 0 3
            !          3 : kc        index of selected chain
            !          1 : ksep      =1: apply separation                             logical apply_separation
            !          1 : iv        =1: use lambda instead of half-live              logical use_Lambda
            !          1 : nnch      number of counting channels (energy windows)     integer nnch
            !          0 : kim       =1: common measurement of radionuclides          logical DCcommMeasmt
            !          0 : DCBuildupAtSepar    =1: buildup after chemical separation  logical DCBuildupAtSepar
            !          3 : N_nuclides  number of elements of the decay chain          integer N_nuclides
            !
            !         1 #Pb-210 #lamPb210 #epsPb210 #  #  #etaPb #
            !         DC member i; DCnuclide(i); DCsymbLambda(i) or DCsymbT12(i); DCsymbEffiA(i);
            !                            DCsymbEffiB(i); DCsymbEffiC(i); DCsymbYield(i)

              DChain = .true.
              ios = -1
              text2 = ' '
              if(i_l < size(lines)) then
                  i_l = i_l + 1
                  text2 = lines(i_l)%s
                  ios = 0
              end if
              if(len(text2) >= 7) then
                  Chaincode%s = adjustl(trim(text2(8:)))
              else
                  Chaincode%s = ''    ! short record: blank field, as the old padding gave
              end if
                     write(log_str,*) 'Chaincode=',chaincode%s
                     call logger(55, log_str)
              ios = -1
              text2 = ' '
              if(i_l < size(lines)) then
                  i_l = i_l + 1
                  text2 = lines(i_l)%s
                  ios = 0
              end if      !     vertauscht
                if(len(text2) >= 5) then
                    read(text2(6:),*,IOSTAT=ios) kc,ksep,iv,nnch,kim,DCBuildupAtSepar,N_nuclides
                else
                    ios = 1    ! blank padded record: the old read gave a positive iostat
                end if
                    write(log_str,'(6(a,i3),a,L1)') 'DChain: kc=',kc,' ksep=',ksep,' iv=',iv,' nnch=',nnch,' kim=',kim, &
                              ' N_Nuclides=',N_nuclides,' DCbuildupAtSepar=',DCBuildupAtSepar
                    call logger(55, log_str)
              call WDSetComboboxAct('ComboboxDCchains',kc)
                ChainSelected = kc
                          call WDGetComboboxAct('ComboboxDCchains',kc)
                write(log_str,*) 'chainSelected=',kc
                call logger(55, log_str)
                 write(log_str,*) 'chainSelected=',kc
                 call logger(66, log_str)
              apply_separation = .false.
              if(ksep == 1) apply_separation = .true.
              call WDSetComboboxAct('DCcheckSepar', ksep)
              call WDSetCheckButton('DCcheckVorLam',iv)
              call WDSetComboboxAct('comboboxtextDCNCH', nnch)
              DCcommMeasmt = .false.
              if(kim == 1) DCcommMeasmt = .true.
              call WDSetCheckButton('DCcheckCommMeasmt',kim)
              call WDPutEntryInt('entryDCZBuildupNuk',DCBuildupAtSepar)

              i = N_Nuclides
              if(allocated(DCnuclide)) deallocate(DCnuclide,DCsymbT12,DCsymbLambda,DCsymbEffiA, &
                                         DCsymbEffiB,DCsymbEffiC,DCsymbYield,DCindx)
              if(allocated(DCsymbT12)) deallocate(DCsymbT12)
              if(allocated(DCsymbLambda)) deallocate(DCsymbLambda)
              allocate(DCnuclide(i+5),DCsymbT12(i+5),DCsymbLambda(i+5),DCsymbEffiA(i+5), &
                                         DCsymbEffiB(i+5),DCsymbEffiC(i+5),DCsymbYield(i+5), &
                                         DCindx(i+5))

              do i=1,N_nuclides
                ios = -1
                text = ' '
                if(i_l < size(lines)) then
                    i_l = i_l + 1
                    text = lines(i_l)%s
                    ios = 0
                end if
                i1 = INDEX(text,'#')

                text = trim(text(i1+1:));  i1 = INDEX(text,'#')
                DCNuclide(i)%s = trim(adjustL(text(1:i1-1)))
                text = trim(text(i1+1:)); i1 = INDEX(text,'#')
                if(iv == 0) DCsymbT12(i)%s = trim(adjustL(text(1:i1-1)))
                if(iv == 1) DCsymbLambda(i)%s = trim(adjustL(text(1:i1-1)))
                text = trim(text(i1+1:)); i1 = INDEX(text,'#')
                DCsymbeffiA(i)%s = trim(adjustL(text(1:i1-1)))
                text = trim(text(i1+1:)); i1 = INDEX(text,'#')
                DCsymbeffiB(i)%s = trim(adjustL(text(1:i1-1)))
                text = trim(text(i1+1:)); i1 = INDEX(text,'#')
                DCsymbeffiC(i)%s = trim(adjustL(text(1:i1-1)))
                text = trim(text(i1+1:)); i1 = INDEX(text,'#')
                DCsymbYield(i)%s = trim(adjustL(text(1:i1-1)))
                  write(log_str,*) 'i=',int(i,2),' ',DCnuclide(i)%s,' ',DCsymbLambda(i)%s,DCsymbYield(i)%s
                  call logger(55, log_str)
              end do
              DChain_read_data = .true.
              DCHain = .true.

            else
              !
            END if
            !---
            ! start the scan at the current position: the '@' section header consumed
            ! by the scan above is examined here again (old code did a backspace first)
            do while (i_l <= size(lines))
                text = lines(i_l)%s
                i1 = INDEX(text,'@')
                if(i1 == 1) EXIT
                i_l = i_l + 1
            end do
            if(i_l > size(lines)) then    ! ran past the end: marker not found
                i_l = size(lines)
                ios = -1
                text = ' '
            end if
            !..............................................................

            ! write(0,*) 'Before reading decay grid,  Text=',trim(text)
            abgr = .FALSE.
            if(INDEX(text,'@Abkling-Grid:') == 0) then
                if(open_project_parts .and. (modSymb .or. FDecM)) goto 1035
            END if
            if(INDEX(text,'@Abkling-Grid:') > 0) then
                if(.not.batest_user) then
                    WRITE(log_str,*) 'Zeile @Abkling-Grid:= ',TRIM(text)
                    call logger(55, log_str)
                end if
                abgr = .TRUE.
                numd = 0
                FitDecay = .true.
                ios = -1
                text2 = ' '
                if(i_l < size(lines)) then
                    i_l = i_l + 1
                    text2 = lines(i_l)%s
                    ios = 0
                end if      !     vertauscht
                if(len(text2) >= 7) then
                    read(text2(8:),*,IOSTAT=ios) (ifit(i),i=1,3), nwei,nkovzr,kfitmeth,ndefall
                else
                    ios = 1    ! short record: the old blank padded read gave a positive iostat
                end if
                kWTLS = 0
                defineallxt = .false.
                if(ndefall == 1) defineallxt = .true.
                if(kfitmeth == 0) kpearson = 0
                if(kfitmeth == 1) kpearson = 1
                kPMLE = 0
                if(kfitmeth == 2) kPMLE = 1
                if(kfitmeth == 3) kWTLS = 1
                fitmeth = 'WLS'
                if(kpearson == 1) fitmeth = 'PLSQ'
                if(kPMLE == 1) fitmeth = 'PMLE'
                if(kWTLS == 1) fitmeth = 'WTLS'
                !---cc 29.1.2024
                mfitfix = 0
                do i=1,3
                    if(ifit(i) <= 2) mfitfix = mfitfix + 1
                    if(i == 3 .and. mfitfix > knumEGr .and. mfitfix == nmodf/nchannels) then
                        if(ifit(i) < 3) ifit(i) = 3
                    end if
                end do
                !---cc

                ! if(.not.open_project_parts) then
                if(ios /= 0) then
                    ! reading old txp files, when nwei, nkovzr, kpearson were not saved
                    if(len(text2) >= 7) then
                        read(text2(8:),*,IOSTAT=ios) (ifit(i),i=1,3)
                    else
                        ios = 1    ! short record, see above
                    end if
                    nwei = 0
                    nkovzr = 0
                    !! kpearson = 0
                    kPMLE = 0

                    mfitfix = 0
                    do i=1,3
                        if(ifit(i) <= 2) mfitfix = mfitfix + 1
                    end do
                end if

                if(max(ifit(1),ifit(2),ifit(3)) == 1) then
                    do i=1,3
                        if(ifit(i) == 0) ifit(i) = 3
                    end do
                end if
                use_WTLS = .FALSE.
                if(kWTLS == 1) use_WTLS = .TRUE.
                ! CFaelldatum is fixed length: the assignment pads with blanks,
                ! exactly as the former fixed-length line reader did
                if(i_l < size(lines)) then
                    i_l = i_l + 1
                    CFaelldatum = lines(i_l)%s
                    ios = 0
                else
                    ios = -1
                    CFaelldatum = ' '
                end if
                use_absTimeStart = .true.          ! 24.7.2023
                if(len_trim(CFaelldatum) == 0) use_absTimeStart = .false.
                if(ios /= 0) use_absTimeStart = .false.
                if(cfaelldatum(1:1) == '@') then
                    project_loadw = .false.
                    loadingpro = .false.
                    use_absTimeStart = .false.
                    cfaelldatum = ''
                    goto 57
                end if
                ios = -1
                text2 = ' '
                if(i_l < size(lines)) then
                    i_l = i_l + 1
                    text2 = lines(i_l)%s
                    ios = 0
                end if
                if(INDEX(text2,'@') == 1) then
                    project_loadw = .false.
                    loadingpro = .false.
                    goto 57
                end if
                read(text2,*,IOSTAT=ios) imenu1
                linfzbase = imenu1

                !if(.not.open_project_parts) then
                if(.not.batest_user) then
                    if(FitDecay) then
                        write(log_str,*) 'Faelldatum=',CFaelldatum
                        call logger(55, log_str)
                    end if
                    write(log_str,*) 'imenu1=',imenu1
                    call logger(55, log_str)
                end if

                if(allocated(dmesszeit)) &
                    deallocate(dmesszeit,dbimpulse,dbzrate,sdbzrate,d0messzeit,d0impulse,d0zrate,sd0zrate, &
                    dnetrate,sdnetrate,CStartzeit)
                if(allocated(varadd_rn)) deallocate(varadd_rn)

                do k=1,ndatmax
                    ios = -1
                    text = ' '
                    if(i_l < size(lines)) then
                        i_l = i_l + 1
                        text = lines(i_l)%s
                        ios = 0
                    end if
                    !  write(log_str,*) 'text=',trim(text)
                    !  call logger(66, log_str)
                    if(INDEX(text,'@') == 1) then
                        i_l = i_l - 1     ! leave the '@' line (with the line before it, see 1033)
                                          ! for the scans below, as the old double backspace did
                        if(k == 1) abgr = .FALSE.
                        if(numd > 50) export_r = .false.

                        GOTO 57
                    END if

                    if(len_trim(text) == 0) then
                        project_loadw = .false.
                        loadingpro = .false.
                        cycle
                    end if

                    numd = numd + 1
                    if(numd == 1) then
                        allocate(dmesszeit(1),dbimpulse(1),dbzrate(1),sdbzrate(1),d0messzeit(1),d0impulse(1),   &
                            d0zrate(1),sd0zrate(1),dnetrate(1),sdnetrate(1),CStartzeit(1),varadd_rn(1) )
                    end if

                    call realModA1(dmesszeit,numd)
                    call realModA1(dbimpulse,numd)
                    call realModA1(dbzrate,numd)
                    call realModA1(sdbzrate,numd)
                    call realModA1(d0messzeit,numd)
                    call realModA1(d0impulse,numd)
                    call realModA1(d0zrate,numd)
                    call realModA1(sd0zrate,numd)
                    call realModA1(dnetrate,numd)
                    call realModA1(sdnetrate,numd)
                    call CharModA1(CStartzeit,numd)
                    call realModA1(varadd_rn,numd)

                    i1 = INDEX(text,'#')
                    read(text(1:i1-1),'(a)') cdummy
                    CStartzeit(numd)%s = trim(cdummy)
                    do jv = 2,11
                        text = TRIM(text(i1+1:))
                        i1 = INDEX(text,'#')
                        if(jv == 2) read(text(1:i1-1),*) dmesszeit(numd)
                        if(jv == 3) read(text(1:i1-1),*) dbimpulse(numd)
                        if(jv == 4) read(text(1:i1-1),*) dbzrate(numd)
                        if(jv == 5) read(text(1:i1-1),*) sdbzrate(numd)
                        if(jv == 6) read(text(1:i1-1),*) d0messzeit(numd)
                        if(jv == 7) read(text(1:i1-1),*) d0impulse(numd)
                        if(jv == 8) read(text(1:i1-1),*) d0zrate(numd)
                        if(jv == 9) read(text(1:i1-1),*) sd0zrate(numd)
                        if(jv == 10) read(text(1:i1-1),*) dnetrate(numd)
                        if(jv == 11) read(text(1:i1-1),*) sdnetrate(numd)
                    end do
                    if(.not.batest_user) then
                        WRITE(log_str,*) 'numd=',numd,' ',CStartzeit(numd)%s,' ',real(dmesszeit(numd),8),' ',real(dbimpulse(numd),8),   &
                        ' ',real(dbzrate(numd),8),' ',real(sdbzrate(numd),8),' ',real(d0messzeit(numd),8),' ',   &
                        real(d0impulse(numd),8), ' ',real(d0zrate(numd),8),' ',real(sd0zrate(numd),8),' ',      &
                        real(dnetrate(numd),8),' ',real(sdnetrate(numd))
                        call logger(55, log_str)
                    end if
                end do
            END if

57          CONTINUE
            if(FitDecay) then
                nbb = ngrs+ncov+numd
                call ModVarsTV2(nbb)
                call CharModA1(SymboleG,nbb)
                if(.not.batest_user) then
                    write(log_str,*) 'size(SymboleG)=',size(SymboleG),' FitDecay=',FitDecay
                    call logger(55, log_str)
                end if
            end if
            !---------------------------------------
            if(open_project_parts .and. (modSymb .or. FDecM)) then
                ! write(55,*) 'numd=',int(numd,2)
                goto 9000
            end if

        end if

        i_l = max(0, i_l - 1)   ! re-expose the last line: the scans below may re-read it

1050    continue
        i_l = i_l + 1
        do while (i_l <= size(lines))
            text = lines(i_l)%s
            i1 = INDEX(text,'@')
            if(i1 == 1) EXIT
            i_l = i_l + 1
        end do
        if(i_l > size(lines)) then    ! ran past the end: marker not found
            i_l = size(lines)
            ios = -1
            text = ' '
        end if

        gsp1gr = .FALSE.
        Gamspk1_Fit = .false.
        if(INDEX(text,'@Gamspk1-Grid:') == 0) then
            if(open_project_parts .and. GspkDT) goto 1050

! if(INDEX(text,'@Gamspk1-Grid:') > 0) then
        else
            write(log_str,*) 'Gamspk1-Grid:'
            call logger(55, log_str)
            gsp1gr = .TRUE.
            numd = 0
            Gamspk1_Fit = .true.

            if(.true.) then
                ! must stiil be read, because of older txp files, otherwise, the old txp cannot be read correctly.
                ! peek: only consume a genuine 'CurveUse=' line (former read + backspace)
                i22 = 0
                if(i_l < size(lines)) then
                    i22 = INDEX(lines(i_l+1)%s,'CurveUse=')
                    if(i22 > 0) i_l = i_l + 1
                end if
            end if

            ios = -1
            text = ' '
            if(i_l < size(lines)) then
                i_l = i_l + 1
                text = lines(i_l)%s
                ios = 0
            end if
            i22 = INDEX(text,'UnitRadio=')
            if(i22 > 0) then
                ! read(text(i22+10:),*) (UnitRadio(i),i=1,7)
                kkL = len_trim(text(i22+10:))
                UnitR_effi_old = 0
                UnitR_pgamm_old = 0
                if(kkL == 13 .or. kkL == 14) then
                    read(text(i22+10:),*) UnitRadio(1),UnitR_effi_old,UnitRadio(2),UnitR_pgamm_old,UnitRadio(3:5)
                    WRITE(log_str,*) 'Gamspk1-Grid: legacy UnitRadio form, %-flags effi/pgamm_old:', &
                        UnitR_effi_old, UnitR_pgamm_old, '- flags NOT applied, values must be absolute!'
                    call logger(55, log_str)
                else
                    read(text(i22+10:),*) (UnitRadio(i),i=1,5)
                end if
                ! if(.not.batest_user) write(55,*) 'Gamspk1-Grid:   UnitRadio read: ',(Unitradio(i),i=1,7)
                if(.not.batest_user) then
                    write(log_str,*) 'Gamspk1-Grid:   UnitRadio read: ',(Unitradio(i),i=1,5)
                    call logger(55, log_str)
                end if
            END if

            ios = -1
            text = ' '
            if(i_l < size(lines)) then
                i_l = i_l + 1
                text = lines(i_l)%s
                ios = 0
            end if
            i1 = INDEX(text,'MeanTyp=')
            if(i1 > 0) then
                read(text(i1+8:),*) kmwtyp
            else
                i_l = i_l - 1     ! no 'MeanTyp=' line: it is the 'FBT=' line, re-read it
            end if

            ios = -1
            text = ' '
            if(i_l < size(lines)) then
                i_l = i_l + 1
                text = lines(i_l)%s
                ios = 0
            end if

            i1 = INDEX(text,'FBT=')
            if(i1 > 0) then
                read(text(i1+4:),*) FBT
            end if
            EcorrUse = 0

            ios = -1
            text = ' '
            if(i_l < size(lines)) then
                i_l = i_l + 1
                text = lines(i_l)%s
                ios = 0
            end if
            i1 = INDEX(text,'EcorrUse=')
            if(i1 > 0) then
                read(text(i1+9:),*) ecorrUse
            end if

            WMextSD = 0
            ios = -1
            text = ' '
            if(i_l < size(lines)) then
                i_l = i_l + 1
                text = lines(i_l)%s
                ios = 0
            end if
            i1 = INDEX(text,'WMextSD=')
            if(i1 > 0) then
                read(text(i1+8:),*) WMextSD
                WMextSD = 0    ! since 27.7.2022: shall no longer be used
            else
                i_l = i_l - 1     ! no 'WMextSD=' line: it is the first data line, re-read it
            end if

            numd = 0
            call InitVarsTV6(kdatmax)

            do k=1,kdatmax
                ios = -1
                text = ' '
                if(i_l < size(lines)) then
                    i_l = i_l + 1
                    text = lines(i_l)%s
                    ios = 0
                end if
                if(INDEX(text,'@') == 1) then
                    i_l = i_l - 1     ! leave the '@' line for the Kalfit probe below
                    !!!!        if(k == 1) gsp1gr = .FALSE.
                    write(log_str,*) 'ProRead: goto 62: no numd value!'
                    call logger(55, log_str)
                    GOTO 62
                END if


                numd = numd + 1
                write(log_str,*) 'PRD: numd=',numd, ' k=',int(k,2)
                call logger(55, log_str)
                !write(0,*) 'numd=',numd,' ubound(erg,dim=1)=',ubound(erg,dim=1)
                read(text,*) guse(numd)

                i1 = INDEX(text,'#')
                do jv = 2,14
                    text = TRIM(text(i1+1:))
                    i1 = INDEX(text,'#')
                    if(jv == 2) read(text(1:i1-1),*) erg(numd)
                    if(jv == 3) read(text(1:i1-1),*) GNetRate(numd)
                    if(jv == 4) read(text(1:i1-1),*) RateCB(numd)
                    if(jv == 5) read(text(1:i1-1),*) RateBG(numd)
                    if(jv == 6) read(text(1:i1-1),*) SDRateBG(numd)
                    if(jv == 7) read(text(1:i1-1),*) effi(numd)
                    if(jv == 8) read(text(1:i1-1),*) SDeffi(numd)
                    if(jv == 9) read(text(1:i1-1),*) pgamm(numd)
                    if(jv == 10) read(text(1:i1-1),*) SDpgamm(numd)
                    if(jv == 11) read(text(1:i1-1),*) fatt(numd)
                    if(jv == 12) read(text(1:i1-1),*) SDfatt(numd)
                    if(jv == 13) read(text(1:i1-1),*) fcoinsu(numd)
                    if(jv == 14) read(text(1:i1-1),*) SDfcoinsu(numd)
                end do

                ! write(0,*) '1 Satz gamma-Werte eingelesen'
                if(abs(SDfcoinsu(numd) - missingval) < EPS1MIN) SDfcoinsu(numd)= 0.0_rn
                if(abs(RateBG(numd) - missingval) < EPS1MIN) RateBG(numd)= 0.0_rn
                if(abs(SDRateBG(numd) - missingval) < EPS1MIN) SDRateBG(numd)= 0.0_rn
                ! if(UnitR_effi_old == 1) effi(numd) = effi(numd)/100._rn           !  überflüssig geworden
                ! if(UnitR_pgamm_old == 1) pgamm(numd) = pgamm(numd)/100._rn        !  überflüssig geworden

                if(UnitRadio(2) == 1) SDeffi(numd) = SDeffi(numd)*effi(numd)           ! 7.12.2026 GK
                if(UnitRadio(3) == 1) SDpgamm(numd) = SDpgamm(numd)*pgamm(numd)        !        
                if(UnitRadio(4) == 1) SDfatt(numd) = SDfatt(numd)*fatt(numd)           !     
                if(UnitRadio(5) == 1) SDfcoinsu(numd) = SDfcoinsu(numd)*fcoinsu(numd)  !

                if(.not.batest_user) then
                    WRITE(log_str,*) 'numd=',numd,' ',real(erg(numd),8),' ',real(GNetRate(numd),8),     &
                    ' ',real(RateCB(numd),8),' ',real(RateBG(numd),8),' ',real(SDRAteBG(numd),8), &
                    ' ',real(effi(numd),8),' ',real(SDeffi(numd),8),' ',real(pgamm(numd),8),' ',  &
                    real(SDpgamm(numd),8),' ',real(fatt(numd),8),' ',real(SDfatt(numd),8),' ',    &
                    real(fcoinsu(numd),8),' ',real(SDfcoinsu(numd),8)
                    call logger(55, log_str)
                end if
            end do

62          CONTINUE
            if(open_project_parts .and. GspkDT) then
                goto 9000
            end if

        END if

        i_l = max(0, i_l - 3)   ! legacy re-read window: the 5-line Kalfit probe below
                                ! must be able to re-read the lines around the last position
65      continue
        text = ' '
        do k=1,5
            if(open_project_parts .and. FcalDT) then
                do while (INDEX(text,'@Kalfit-Grid:') == 0 .and. i_l < size(lines))
                    i_l = i_l + 1
                    text = lines(i_l)%s
                end do
            else
                ios = -1
                text = ' '
                if(i_l < size(lines)) then
                    i_l = i_l + 1
                    text = lines(i_l)%s
                    ios = 0
                end if
            end if
            i1 = INDEX(text,'@Kalfit-Grid:')
            if(i1 > 0) then
                if(INDEX(text,'@Kalfit-Grid:') > 0) then
                    FitCalCurve = .true.
                    nkalpts = 0
                    ios = -1
                    text = ' '
                    if(i_l < size(lines)) then
                        i_l = i_l + 1
                        text = lines(i_l)%s
                        ios = 0
                    end if
                    i22 = INDEX(text,'=')
                    !----------------   17.3.2026
                    read(text(i22+1:),*,iostat=ios) nkalpts,kal_polgrad,  kuseUfit, kal_fixp1
                    if(ios /= 0) then
                      kal_fixp1 = 0
                      read(text(i22+1:),*,iostat=ios) nkalpts,kal_polgrad,  kuseUfit
                    end if
                    if(ios /= 0) then
                      kuseUfit = 1
                      read(text(i22+1:),*,iostat=ios) nkalpts,kal_polgrad
                    end if
                    !----------------

                    !kuseUfit = 1
                    !read(text(i22+1:),*,iostat=ios) nkalpts,kal_polgrad,  kuseUfit
                    !if(ios /= 0) then
                    !    kuseUfit = 1
                    !    read(text(i22+1:),*,iostat=ios) nkalpts,kal_polgrad
                    !end if

                    use_UfitKal = .true.
                    if(kuseUfit == 0) use_UfitKal = .false.

                    if(.not.batest_user) then
                        write(log_str,*) '  nkalpts=',nkalpts, ' kal_polgrad=',kal_polgrad, &
                                          ' kuseUfit=',kuseUfit,' kal_fixp1=',int(kal_fixp1,2)   ! 26.3.2026 GK
                        call logger(55, log_str)
                    end if

                    ios = -1
                    text = ' '
                    if(i_l < size(lines)) then
                        i_l = i_l + 1
                        text = lines(i_l)%s
                        ios = 0
                    end if
                    i22 = INDEX(text,'=')
                    read(text(i22+1:),'(a)') CCTitle
                    ! write(55,*) 'Titel=',CCtitle
                    ! read(25,'(a)') text
                    ! i22 = INDEX(text,'=')
                    ! read(text(i22+1:),'(a)') unit_ykalib

                    if(allocated(xkalib)) deallocate(xkalib,uxkalib,ykalib,uykalib)
                    allocate(xkalib(nkalpts),uxkalib(nkalpts),ykalib(nkalpts),uykalib(nkalpts))

                    do i=1,nkalpts
                        ios = -1
                        text = ' '
                        if(i_l < size(lines)) then
                            i_l = i_l + 1
                            text = lines(i_l)%s
                            ios = 0
                        end if

                        i1 = INDEX(text,'#')
                        read(text(1:i1-1),*) xkalib(i)
                        text = TRIM(text(i1+1:))

                        i1 = INDEX(text,'#')
                        read(text(1:i1-1),*) uxkalib(i)
                        text = TRIM(text(i1+1:))

                        i1 = INDEX(text,'#')
                        read(text(1:i1-1),*) ykalib(i)

                        read(text(i1+1:),*) uykalib(i)

                    end do
                end if
                EXIT
            end if
        end do
        if(open_project_parts .and. FcalDT) then
            goto 9000
        end if

        i_l = max(0, i_l - 4)   ! legacy re-read window: the 5-line Kalfit probe above may
                                ! have consumed the '@Sonstige:' line itself; re-expose it
        i_l = i_l + 1
        do while (i_l <= size(lines))
            text = lines(i_l)%s
            i1 = INDEX(text,'@Sonstige')
            if(i1 > 0) EXIT
            i_l = i_l + 1
        end do
        if(i_l > size(lines)) then    ! ran past the end: marker not found
            i_l = size(lines)
            ios = -1
            text = ' '
        end if

        ios = -1
        text = ' '
        if(i_l < size(lines)) then
            i_l = i_l + 1
            text = lines(i_l)%s
            ios = 0
        end if

        i1 = INDEX(text,'=')
        i2 = index(text,'kalpha')
        if(i1 > 0) then
            read(text(i1+1:),*) kalpha
        else
            read(text,*) kalpha
        END if

        ios = -1
        text = ' '
        if(i_l < size(lines)) then
            i_l = i_l + 1
            text = lines(i_l)%s
            ios = 0
        end if

        i1 = INDEX(text,'=')
        i2 = index(text,'kbeta')
        if(i1 > 0) then
            read(text(i1+1:),*) kbeta
        else
            read(text,*) kbeta
        END if

        ios = -1
        text = ' '
        if(i_l < size(lines)) then
            i_l = i_l + 1
            text = lines(i_l)%s
            ios = 0
        end if

        i1 = INDEX(text,'=')
        if(i1 > 0) then
            read(text(i1+1:),*) coverf
        else
            read(text,*) coverf
        END if

        alpha =  1.0_rn - pnorm(kalpha)
        beta =  1.0_rn - pnorm(kbeta)
         write(log_str,'(a,2f9.5,2f8.5)') 'ProRead:  kalpha,kbeta,alpha,beta=',  &
                kalpha,kbeta,alpha,beta
         call logger(66, log_str)

        ios = -1
        text = ' '
        if(i_l < size(lines)) then
            i_l = i_l + 1
            text = lines(i_l)%s
            ios = 0
        end if

        i1 = INDEX(text,'=')
        if(i1 > 0 .and. index(text,'NWGTyp') > 0) then
            ! do nothing
            ! (the old code had a commented-out line read here)

        elseif(i1 > 0 .and. index(text,'coverin') > 0) then
            read(text(i1+1:),*) coverin
        else
            i_l = i_l - 1     ! neither NWGTyp nor coverin: it is the 'W1minusG=' line
        END if

        ios = -1
        text = ' '
        if(i_l < size(lines)) then
            i_l = i_l + 1
            text = lines(i_l)%s
            ios = 0
        end if
        if(ios /= 0) goto 120

        i1 = INDEX(text,'=')
        if(i1 > 0) then
            read(text(i1+1:),*) W1minusG
        else
            read(text,*) W1minusG
        END if

        ios = -1
        text = ' '
        if(i_l < size(lines)) then
            i_l = i_l + 1
            text = lines(i_l)%s
            ios = 0
        end if
        if(ios /= 0) goto 120

        i1 = INDEX(text,'=')
        if(i1 > 0) then
            read(text(i1+1:),*,iostat=ios) GamDistAdd
        else
            read(text,*,iostat=ios) GamDistAdd
        END if
        if(ios /= 0) then
            GamDistAdd = 0.0_rn
            i_l = i_l - 1     ! no 'GamDistAdd=' line: it is the 'Gum_restricted' line
        end if

        Gum_restricted = .false.

        ios = -1
        text = ' '
        if(i_l < size(lines)) then
            i_l = i_l + 1
            text = lines(i_l)%s
            ios = 0
        end if
        if(ios /= 0) goto 120
        if(.not.batest_user) then
            write(log_str,*) 'ProRead: Gum_res textzeile : ',trim(text)
            call logger(55, log_str)
        end if
        i1 = INDEX(text,'=')
        Gum_restricted = .false.
        if(i1 > 0) then
            if(index(text,'GUM_restricted=') > 0) then
                if(i1 + 1 <= len(text)) then
                    read(text(i1+1:i1+1),'(L1)') Gum_restricted
                end if    ! a missing character after '=' was a blank field, i.e. .false.
                if(.not.batest_user)  write(log_str,*) 'Gum_restricted=',Gum_restricted
                if(.not.batest_user)  call logger(66, log_str)
                kModelType = 1
                gross_negative = .false.
                if(Gum_restricted) kModelType = 2
            elseif(index(text,'ModelType=') > 0) then
                i1 = index(text,'ModelType=')
                Gum_restricted = .false.
                gross_negative = .false.
                ModelType = text(i1+10:)
                if(.not.batest_user)  then
                    write(log_str,*) 'String ModelType: ',ModelType
                    call logger(55, log_str)
                end if
                if(trim(Modeltype) == 'PosLin') then
                    Gum_restricted = .false.
                    gross_negative = .false.
                    kModelType = 1
                end if
                if(trim(ModelType) == 'GUM_restricted') then
                    Gum_restricted = .true.
                    gross_negative = .false.
                    kModelType = 2
                end if
                if(trim(ModelType) == 'NegLin') then
                    Gum_restricted = .false.
                    gross_negative = .true.
                    kModelType = 3
                end if
            end if
        else
            i_l = i_l - 1     ! no '=' in this line: re-read it in the sections below
        end if

1115    continue

        if(nvarsMD == 0) goto 120
        if(.not. allocated(fbayMD)) then
            allocate(fbayMD(nvarsMD))
            allocate(umeanMD(nvarsmd),nvMD(nvarsMD),smeanMD(nvarsMD),meanMD(nvarsMD))
        endif

        nv = 0
        ios = 0
        i1 = 0
        do while (i_l < size(lines))
            i_l = i_l + 1
            text = lines(i_l)%s
            i1 = INDEX(text,'@means:')
            if(i1 > 0) then
                ios = 0
                EXIT
            end if
        end do
        if(ios == 0 .and. i1 == 0) then    ! ran past the end: marker not found
            ios = -1
            text = ' '
            goto 120
        end if

        ios = -1
        text = ' '
        if(i_l < size(lines)) then
            i_l = i_l + 1
            text = lines(i_l)%s
            ios = 0
        end if
        if(.not.allocated(k_MDtyp)) allocate(k_MDtyp(15))          ! 21.9.2023
        k_mdtyp(1) = 0; call IntModA1(k_MDtyp,15)
        if(index(ucase(text),'MEANTYP=') > 0) then
            do jj=15,1,-1
                read(text(9:),*,iostat=ios) (k_MDtyp(j),j=1,jj)
                if(ios == 0) then
                    if(.not.batest_user) then
                        write(log_str,*) 'Anzahl MDtyp: jj=',jj
                        call logger(55, log_str)
                    end if
                    exit
                else
                    call IntModA1(k_MDtyp,jj-1)
                end if
            end do

            ios = -1
            text = ' '
            if(i_l < size(lines)) then
                i_l = i_l + 1
                text = lines(i_l)%s
                ios = 0
            end if
            if(len(text) >= 8) then
                read(text(9:),*,iostat=ios) kk
            else
                ios = 1    ! short record: the old blank padded read gave a positive iostat
            end if
            write(log_str,*) '   test:  kk=',int(kk,2),' ios=',int(ios,2),' text=',trim(text)
            call logger(55, log_str)
            refdataMD = 0
            if(ios == 0 .and. index(text,'refmean=') > 0) then
                refdataMD = kk
            else
                i_l = i_l - 1     ! not a 'refmean=' line: it belongs to the means data scan
                refdataMD = 0
            end if
        else
            ! (dead code below: the old code did not step back here)
            if(.false. .and. i1 > 0) then
                write(log_str,*) 'means: entry "meantyp=" not found! Or, it is misspelled: '    ,trim(text)
                call logger(55, log_str)
                write(log_str,*) 'means: entry "meantyp=" not found! Or, it is misspelled: '    ,trim(text)
                call logger(66, log_str)
                call WrStatusbar(3,'Stopped: means: entry "meantyp=" not found!')
                ifehl = 1
                return
            end if

        end if
        !  if(nvarsMD > 0) write(55,*) 'Anzahl MDtyp: jj=',jj
! allocate(nvalsMD(1),meanID(1),xdataMD(1), ixdanf(1))
        if(.not.allocated(nvalsMD)) allocate(nvalsMD(1))
        if(.not.allocated(meanID)) allocate(meanID(1))
        if(.not.allocated(xdataMD)) allocate(xdataMD(1))
        if(.not.allocated(ixdanf)) allocate(ixdanf(1))
        nvalsMD(1) = 0; meanID(1)%s = ' '; xdataMD = 0.0_rn; ixdanf(1)= 0
        do j=1,jj
            write(log_str,*) 'j=',int(j,2),'  MDTyp(j)%s=',MDTyp(j)%s
            call logger(55, log_str)
        end do


         write(log_str,*) 'PR: H',' ios=',int(ios,2),' next= _data'
         call logger(66, log_str)

        i1 = 1
        nddanf = 0
        do while (i1 > 0 .and. i_l < size(lines))    ! the old loop ran to the end of file
            i_l = i_l + 1
            text = lines(i_l)%s

            i2 = index(text,': ')
            if(i2 == 0) i2 = index(text,':')
            i3 = index(ucase(text),'_DATA')
            if(i2 > 1 .and. i3 > 0) then
                nv = nv  + 1
                if(nv > 1) then
                    call IntModA1(nvalsMD,nv)
                    call CharModA1(meanID,nv)
                    call IntModA1(ixdanf,nv)
                end if
                nvalsMD(nv) = 0
                tmeanid = text(1:i2-1)
                meanID(nv)%s = tmeanID
                write(log_str,*) '  meanID(',int(nv,2),')=',trim(meanID(nv)%s),' i2=',int(i2,2)
                call logger(55, log_str)
                if(i2 + 1 <= len(text)) then
                    text = text(i2+2:)
                else
                    text = ' '   ! ':' at the line end: the old padded record gave blanks
                end if
                do while (len_trim(text) > 1 .and. ios == 0)    ! 12.8.2023
                    nvalsMD(nv) = nvalsMD(nv) + 1
                    nddanf = nddanf + 1
                    call RealModA1(xdataMD,nddanf)
                    ! write(55,*) 'nv=',nv, ' nvals=',nvalsMD(nv)
                    ! read(text,*) xdataMD(nvalsMD(nv),nv)
                    if(nv == 1) then
                        read(text,*) xdataMD(nddanf)
                        if(nvalsMD(nv)== 1) ixdanf(nv) = nddanf
                    elseif(nv > 1) then
                        read(text,*) xdataMD(nddanf)
                        if(nvalsMD(nv)== 1) ixdanf(nv) = nddanf
                    end if
                    text = adjustL(text)
                    i2 = index(text,' ')
                    !     if(i2 > 5) then
                    if(i2 > 1) then
                        text = text(i2+1:)
                    else
                        exit
                    end if
                end do
                ! write(55,*) (sngl(xdataMD(i,nv)),i=1,nvalsMD(nv))
                if(.not.batest_user)   then
                    write(log_str,*) 'nv=',int(nv,2),' nvalsMD(nv)=',nvalsMD(nv)
                    call logger(55, log_str)
                    write(log_str,*) sngl(xdataMD(ixdanf(nv): ixdanf(nv)+nvalsMD(nv)-1))
                    call logger(55, log_str)
                end if
            end if
        end do
        ios = -1        ! the old loop always ended at end of file, see 'goto 120' there


120     CONTINUE
        if(open_project_parts .and. MDDT) then
            goto 9000
        end if

        if(ios == -1) goto 127      ! 12.8.2023

        if(.not.open_project_parts .or. (open_project_parts .and. modSymb)) then
            if(nvarsMD > 0)  write(log_str,*) 'ixdanf=',ixdanf
            if(nvarsMD > 0)  call logger(66, log_str)

            ! no re-scan of the already read parameter lines is needed: none of
            ! them can contain the unique 'BinPoi=' entry (pattern b)

            ip_binom = 0
            kbgv_binom = 0
            itm_binom = 0
            ilam_binom = 0

            do while (i_l < size(lines))
                i_l = i_l + 1
                text = lines(i_l)%s
                i1 = index(text,'BinPoi=')
                if(i1 > 0) then
                    read(text(i1+7:),*,iostat=ios) ip_binom,kbgv_binom,itm_binom,ilam_binom
                    if(ios /= 0) then
                         write(log_str,*) 'ProRead: Error when reading the BinPoi parameter values'
                         call logger(66, log_str)
                        ifehl = 1
                        call WrStatusBar(3,'Errors with BinPoi parms...' )
                        ifehl = 1
                        goto 9000     !return
                    end if
                    if(.not.batest_user) then
                     write(log_str,'(a,4i4)') 'ip_binom,kbgv_binom,itm_binom,ilam_binom=',ip_binom,kbgv_binom, &
                            itm_binom,ilam_binom
                     call logger(55, log_str)
                    end if
                    exit
                end if
            end do

            if(modSymb) then
                goto 9000
            end if
        end if
127     continue

        if(.not.batest_user) then
            write(log_str,*) 'ProRead: kModelType=',kModelType,' gross_negative=',gross_negative, &
                '  GamDistAdd=',sngl(GamDistAdd)
            call logger(55, log_str)
        end if

        if(Gamspk1_Fit) numd = numd*5

        !-----------------------------------------------------------------------------
        if(coverin > 0.0_rn) then
            do i=nab+1,ngrs
                if(abs(Stdunc(i) - missingval) > EPS1MIN) Stdunc(i) = StdUnc(i)/coverin
                if(abs(SDwert(i) - missingval) > EPS1MIN) SDwert(i) = SDwert(i)/coverin
                if(abs(HBreite(i) - missingval) > EPS1MIN) HBreite(i) = HBreite(i)/coverin

                if(abs(Stdunc(i) - missingval) > EPS1MIN) &
                    call WTreeViewPutDoubleCell('treeview2', 11, i, StdUnc(i))
                if(abs(SDwert(i) - missingval) > EPS1MIN) &
                    call WTreeViewPutDoubleCell('treeview2', 8, i, SDwert(i))
                if(abs(HBreite(i) - missingval) > EPS1MIN) &
                    call WTreeViewPutDoubleCell('treeview2', 9, i, HBreite(i))

            end do
        end if

        if(.not.batest_user)  then
            write(log_str,'(a,4f7.3)') 'coverf, coverin, gamdistadd, W1minusG=',coverf, coverin, gamdistadd, W1minusG
            call logger(55, log_str)
        end if

    !call WDGetComboboxAct('ComboboxDCchains',kc)
    !    write(log_str,*) 'End Proread, vor TrToGTK: Chainselected=',kc
    !    call logger(66, log_str)
        if(.not.open_project_parts) &
            call TransferToGTK(ugr,cvgr,fit,abgr,gsp1gr,imenu1,kmwtyp)

    !call WDGetComboboxAct('ComboboxDCchains',kc)
    !    write(log_str,*) 'End Proread, vor 9000: Chainselected=',kc
    !    call logger(66, log_str)


9000    continue

    call WDSetComboboxAct('ComboboxDCchains',kc)
    call WDGetComboboxAct('ComboboxDCchains',kc)
       !  write(log_str,*) 'End Proread, nach 9000: Chainselected=',kc
       !  call logger(66, log_str)

        item_setintern = .false.

         write(log_str,*) '########## End of ProRead  ##############################'
         call logger(66, log_str)
        if(consoleout_gtk) WRITE(0,*) '##### End of ProRead  ##############################'

        if(.not.batest_user) then
            write(log_str,*) 'End of ProRead: ngrs,ncov,numd,nvarsMD=',ngrs,ncov,numd,nvarsMD
            call logger(55, log_str)
        end if

    end subroutine ProRead


!#######################################################################

    SUBROUTINE ProRead_CSV()

        ! reads in a project file of CSV format.
        ! See chapter 3.6 "Structure of the project file" of the UncertRadio
        !    CHM Help file for more information.
        ! It finally calls TransferToGTK to transfer the data into the GTK GUI.
        !
        ! called by ProRead

        !     Copyright (C) 2014-2026  Günter Kanisch

        use, intrinsic :: iso_c_binding

        use UR_params,               only: ZERO, ONE
        use gtk,                     only: gtk_window_set_title,gtk_buttons_ok, &
                                           gtk_widget_set_sensitive,GTK_MESSAGE_ERROR
        USE ur_general_globals,      only: fname,Gum_restricted,sListSeparator, &
                                           gross_negative,kModelType
        use UR_gtk_globals,          only: item_setintern
        USE UR_Gleich_globals
        USE UR_DLIM
        USE UR_Linft
        USE UR_Gspk1Fit

        use CHF,                     only: FindlocT, ucase, flfu
        use file_io,                 only: charv, read_text_file
        use Rout,                    only: updateproname,MessageShow,WDPutTextviewString, &
                                           WDPutSelRadio,WDSetComboboxAct,WDPutEntryDouble, &
                                           WDSetCheckButton,WTreeViewPutDoubleCell,WDPutEntryInt
        use top,                     only: idpt
        use Brandt,                  only: pnorm
        use RdSubs,                  only: TransferToGTK, WandelDPkt
        use UR_params,               only: EPS1MIN
        use top,                     only: InitVarsTV2,InitVarsTV3,InitVarsTV5,InitVarsTV6, &
                                           InitVarsTV7,IntModA1,CharModA1,RealModA1,LogModA1, &
                                           GetCells
        use translation_module,      only: T => get_translation

        use UR_DecChain,             only: apply_separation,chaincode,ChainSelected,DCBuildupAtSepar, &
                                           DCcommMeasmt,DCnuclide,DCsymbT12,DCsymbLambda,DCsymbEffiA, &
                                           DCsymbEffiB,DCsymbEffiC,DCsymbYield,N_nuclides,DChain, &
                                           DChain_read_data,DChainEGr
        use file_io,                 only: logger

        implicit none
    character(len=4096) :: log_str   ! 16.10.2026: raw write(55) -> logger

        character(:),allocatable  :: ttext,text,str1 ! ,textG

        type(charv),allocatable  :: cell(:)
        type(charv),allocatable  :: cellk(:)
        character(len=50)      :: suchwort,word
        integer                :: k,ios,ios2,i,i1,i2,i3,imenu1,kk             ! ,kmwtyp
        integer                :: kWTLS,inum,m1,ift,nn,kk1,kk2,kkk,idummy,kkL,iv,kc,kim,ksep,nnch, resp
        integer                :: error_str_conv
        integer                :: enc_state
        type(charv), allocatable :: lines(:)
        integer                :: i_l          ! lines(1:i_l) are read, start at 0
        integer                :: i_s, i_find, i_c, iopt
        integer                :: ncell_last, nA, nB, nios      ! 12.2026 right-anchored Kalfit line
        integer                :: ii6, ii7, kkval, kkN          ! 10.12.2026 GK 7-cell UnitRadio form
        integer                :: utmp5(5), utmp7(7)            ! legacy single-cell UnitRadio read
        character(:),allocatable :: ctit
        logical                :: cfirst
        logical                :: ugr,cvgr,fit,abgr,gsp1gr,gkalf

        character(len=1)       :: ctr
        character(len=15)      :: ModelType

        real(rn)               :: zahl
        character(len=len(fname) + 32) :: fname_tmp

        !-----------------------------------------------------------------------
        item_setintern = .true.


        ctr = sListSeparator
        fit = .FALSE.
        DChain_read_data = .false.                ! 27.4.2025

        call UpdateProName(fname)

        allocate(character(len=800) :: text)
        allocate(character(len=1500) :: ttext)

        allocate(character(len=300) :: str1)     ! 20.8.2023

        fname_tmp = flfu(fname, error_str_conv)
        if (error_str_conv > 0) write(*,*) 'Warning, could not convert file_name ' // &
            'to local encoding: ' // trim(fname_tmp)

        ! the whole file is read in one go; text_files detects and corrects the
        ! encoding (doctrine: CSV files are UTF-8 in UR; files saved by other
        ! programs (e.g. Excel on Windows) may be CP1252 or carry a BOM)
        call read_text_file(trim(fname_tmp), lines, ios, enc_state)
        i_l = 0

        if(ios /= 0) then
            str1 = T('File cannot be opened') // ": " // trim(fname)
            call MessageShow(trim(str1), GTK_BUTTONS_OK, "ProRead_CSV:", &
                             resp, mtype=GTK_MESSAGE_ERROR)
            ifehl = 1
            return
        end if

        if (enc_state == 2) call logger(66, 'ProRead_CSV: file is not UTF-8, read as Windows (CP1252): ' // trim(fname))
        if (enc_state == 3) call logger(66, 'ProRead_CSV: file is UTF-16, not supported as such: ' // trim(fname))

        ! Test for readability (correct listSeparator character?):
        if (size(lines) >= 1) then
            ttext = lines(1)%s
            if(len_trim(ttext) > 0) then
                i1 = index(ttext,sListSeparator)
                if(i1 == 0) then
                    str1 = T("List separator (CSV files):") // " '" // sListSeparator //  "' " // &
                           T('does not fit to the CSV file') // "!" // T('Wrong language') // "?"
                    call MessageShow(trim(str1), GTK_BUTTONS_OK, "ProRead_CSV:", resp,mtype=GTK_MESSAGE_ERROR)
                    ifehl = 1
                    return
                end if
            end if
        end if

        item_setintern = .true.

        if(allocated(cell)) deallocate(cell)
        allocate(cell(60))
        if(allocated(cellk)) deallocate(cellk)
        allocate(cellk(200))
        if(allocated(FormeltextFit)) deallocate(FormeltextFit)
        allocate(FormeltextFit(10))

        do i=1,20
            cell(i)%s = '        '
        end do
        do i=1,200
            cellk(i)%s = '         '
        end do

        ! Suchwort = search word string; each pass searches the next lines and
        ! then reads the content block below the Suchwort line
        do ift=1,3
            if(ift == 1) Suchwort = 'TITELTEXT:'
            if(ift == 2) Suchwort = 'FORMELTEXT:'
            if(ift == 3) Suchwort = 'FORMELTEXTFIT:'
            m1 = 0
            i_find = 0
            do i_s=1,11
                if(i_l + i_s > size(lines)) cycle
                m1 = i_s
                if(INDEX(ucase(lines(i_l+i_s)%s),TRIM(suchwort)) > 0) then
                    i_find = i_l + i_s
                    exit
                end if
            end do
            ! the search always leaves these scanned lines behind, as before:
            i_l = min(i_l + 11, size(lines))
            if(i_find > 0) then
                if(ift == 3) fit = .TRUE.
                kkk = 0
                i_c = i_find
                do while (i_c < size(lines))
                    i_c = i_c + 1
                    ttext = lines(i_c)%s
                    call GetCells(ttext,cell,' ')
                    read(cell(1)%s,*,IOSTAT=ios2) inum
                    if(ios2 /= 0) exit
                    kkk = kkk + 1
                    if(ift == 1) call CharModA1(Titeltext,kkk)
                    if(ift == 2) call CharModA1(Formeltext,kkk)
                    if(ift == 3) call CharModA1(FormeltextFit,kkk)
                    if(LEN_TRIM(cell(2)%s) > 0) then
                        do i=1,LEN_TRIM(cell(2)%s)
                            if(cell(2)%s(i:i) == '"') cell(2)%s(i:i) = ' '
                        end do
                        if(ift == 1) titeltext(kkk)%s = TRIM(cell(2)%s)
                        if(ift == 2) Formeltext(kkk)%s = TRIM(cell(2)%s)
                        if(ift == 2) then
                          if(index(ucase(Formeltext(kkk)%s),'GAMSPK1') > 0) Gamspk1_Fit = .true.  ! 18.11.2025
                        end if
                        if(ift == 3) FormeltextFit(kkk)%s = TRIM(cell(2)%s)
                        if(ift == 3) nmodf = kkk     ! 29.1.2024
                    else
                        if(ift == 1) titeltext(kkk)%s = ' '
                        if(ift == 2) Formeltext(kkk)%s = ' '
                        if(ift == 3) FormeltextFit(kkk)%s = ' '
                    end if
                end do
                i_l = i_c
            end if
            if(.not.fit .and. allocated(Formeltextfit)) deallocate(FormeltextFit)
            ! as the three BACKSPACE of the old code:
            i_l = max(i_l - 3, 0)
        end do

        if(.not.allocated(FormeltextFit)) then
            i_l = max(i_l - m1, 0)
        end if

        if(.false.) then
            do i=1,size(Titeltext)
                call logger(66, Titeltext(i)%s)
            end do
            call logger(66, ' ')
            call logger(66, ' ')
            do i=1,size(Formeltext)
                call logger(66, Formeltext(i)%s)
            end do
            if(allocated(FormeltextFit)) then
                 call logger(66, ' ')
                 call logger(66, ' ')
                do i=1,size(FormeltextFit)
                     call logger(66, FormeltextFit(i)%s)
                end do
            end if
        end if

        if(ubound(titeltext,dim=1) > 0) call WDPutTextviewString('textview1', titeltext)
        call WDPutTextviewString('textview2', Formeltext)
        if(allocated(FormeltextFit)) call WDPutTextviewString('textviewModelEQ', FormeltextFit)

        ! as the 15 BACKSPACE of the old code:
        i_l = max(i_l - 15, 0)

        write(log_str, *) 'Search for Options:'
        call logger(55, log_str)
        m1 = 0
        suchwort = 'OPTIONEN:'
        i_find = 0
        do i_s=1,51
            if(i_l + i_s > size(lines)) cycle
            m1 = i_s
            if(INDEX(ucase(lines(i_l+i_s)%s),TRIM(suchwort)) > 0) then
                i_find = i_l + i_s
                exit
            end if
        end do
        ! the old loop also ran to the end of the file when the section was missing
        i_l = min(i_l + 51, size(lines))
        if(i_find == 0) then
            write(log_str, *) 'Options not found'
            call logger(55, log_str)
            ifehl = 1
        else
            i_l = i_find
            iopt = 0   ! 0 = the block is still complete, 1 = file ended before
            if(iopt == 0 .and. i_l < size(lines)) then
                i_l = i_l + 1
                text = lines(i_l)%s
                call GetCells(text,cell,'u')
                call WandelDPkt(cell(3)%s,1)
                if(INDEX(ucase(cell(2)%s),'KALPHA') > 0) read(cell(3)%s,*,IOSTAT=ios2) kalpha
                write(log_str, *) 'kalpha=',sngl(kalpha)
                call logger(55, log_str)
            else
                iopt = 1
            end if
            if(iopt == 0 .and. i_l < size(lines)) then
                i_l = i_l + 1
                text = lines(i_l)%s
                call GetCells(text,cell,'u')
                call WandelDPkt(cell(3)%s,1)
                if(INDEX(ucase(cell(2)%s),'KBETA') > 0) read(cell(3)%s,*,IOSTAT=ios2) kbeta
            else
                iopt = 1
            end if
            if(iopt == 0 .and. i_l < size(lines)) then
                i_l = i_l + 1
                text = lines(i_l)%s
                call GetCells(text,cell,'u')
                call WandelDPkt(cell(3)%s,1)
                if(INDEX(ucase(cell(2)%s),'COVERF') > 0) then
                    read(cell(3)%s,*,IOSTAT=ios2) coverf
                    write(log_str, *) 'coverf=',sngl(coverf)
                    call logger(55, log_str)
                end if
            else
                iopt = 1
            end if
            ! optional NWGTyp line: looked at before it is consumed
            if(iopt == 0 .and. i_l < size(lines)) then
                text = lines(i_l+1)%s
                call GetCells(text,cell,'u')
                call WandelDPkt(cell(3)%s,1)
                if(index(ucase(cell(2)%s),'NWGTyp') > 0) then
                    i_l = i_l + 1
                    ! nothing
                end if
            else
                iopt = 1
            end if
            ! optional COVERIN line: looked at before it is consumed
            if(iopt == 0 .and. i_l < size(lines)) then
                text = lines(i_l+1)%s
                call GetCells(text,cell,'u')
                call WandelDPkt(cell(3)%s,1)
                if(index(ucase(cell(2)%s),'COVERIN') > 0) then
                    i_l = i_l + 1
                    read(cell(3)%s,*,IOSTAT=ios2) coverin
                    write(log_str, *) 'coverin=',sngl(coverin)
                    call logger(55, log_str)
                else
                    coverin = 0._rn
                end if
            else
                iopt = 1
            end if
            if(iopt == 0 .and. i_l < size(lines)) then
                i_l = i_l + 1
                text = lines(i_l)%s
                call GetCells(text,cell,'u')
                call WandelDPkt(cell(3)%s,1)
                if(INDEX(ucase(cell(2)%s),'1-GAMMA') > 0) read(cell(3)%s,*,IOSTAT=ios2) W1minusG
                write(log_str, *) 'W1minusG=',sngl(W1minusG)
                call logger(55, log_str)
            else
                iopt = 1
            end if
            GamDistAdd = ZERO      ! since 30.11.2019,  according to ISO 11929:2019
            ! optional GAMDISTADD line: looked at before it is consumed
            if(iopt == 0 .and. i_l < size(lines)) then
                text = lines(i_l+1)%s
                call GetCells(text,cell,'u')
                call WandelDPkt(cell(3)%s,1)
                if(INDEX(ucase(cell(2)%s),'GAMDISTADD') > 0) then
                    i_l = i_l + 1
                    read(cell(3)%s,*,IOSTAT=ios2) GamDistAdd
                    write(log_str, *) 'GamDistAdd=',sngl(GamDistAdd)
                    call logger(55, log_str)
                end if
            else
                iopt = 1
            end if
            ! Variable GUM_restricted:
            GUM_restricted = .false.
            gross_negative = .false.
            kModelType = 1
            ! optional GUM_RESTRICTED/MODELTYPE line: looked at before it is consumed
            if(iopt == 0 .and. i_l < size(lines)) then
                text = lines(i_l+1)%s
                call GetCells(text,cell,'u')
                if(INDEX(ucase(cell(2)%s),'GUM_RESTRICTED') > 0 .or. &
                   index(ucase(cell(2)%s),'MODELTYPE') > 0) then
                    i_l = i_l + 1
                    text = lines(i_l)%s
                    call GetCells(text,cell,'u')
                    Gum_restricted = .false.
                    gross_negative = .false.
                    if(INDEX(ucase(cell(2)%s),'GUM_RESTRICTED') > 0) then
                        read(cell(3)%s,'(L1)',IOSTAT=ios2) Gum_restricted
                        kModelType = 1                             !
                        if(Gum_restricted) kModelType = 2
                    elseif(index(ucase(cell(2)%s),'MODELTYPE') > 0) then
                        read(cell(3)%s,'(a)',IOSTAT=ios2) ModelType
                        if(trim(ucase(Modeltype)) == 'POSLIN') then
                            Gum_restricted = .false.
                            gross_negative = .false.
                            kModelType = 1
                        end if
                        if(trim(ucase(ModelType)) == 'GUM_RESTRICTED') then
                            Gum_restricted = .true.
                            gross_negative = .false.
                            kModelType = 2
                        end if
                        if(trim(ucase(ModelType)) == 'NEGLIN') then
                            Gum_restricted = .false.
                            gross_negative = .true.
                            kModelType = 3
                        end if
                        write(log_str, *) 'kModelType=',kModelType,'  gross_negative=',gross_negative
                        call logger(55, log_str)
                    end if
                end if
            end if
        end if
        ! as the three BACKSPACE of the old code:
        i_l = max(i_l - 3, 0)

        alpha =  ONE - pnorm(kalpha)                       ! , zero, one)
        beta =  ONE - pnorm(kbeta)                         ! , zero, one)

        !write(55,*) 'Options: kalpha,kbeta,w1minusg: ',kalpha,kbeta,w1minusg
        !write(55,*) 'Search for project parameters:'

        m1 = 0
        suchwort = 'PROJEKTPARAMETER:'
        i_find = 0
        do i_s=1,26
            if(i_l + i_s > size(lines)) cycle
            m1 = i_s
            if(INDEX(ucase(lines(i_l+i_s)%s),TRIM(suchwort)) > 0) then
                i_find = i_l + i_s
                exit
            end if
        end do
        i_l = min(i_l + 26, size(lines))
        if(i_find == 0) then
            write(log_str, *) 'Projektparameter nicht gefunden'
            call logger(55, log_str)
        else
            i_l = i_find

            if(i_l < size(lines)) then
                i_l = i_l + 1
                text = lines(i_l)%s
            else
                text = ' '
            end if
            call GetCells(text,cell,'u')

            call WandelDPkt(cell(3)%s,1)
            read(cell(3)%s,*) nchannels

            if(i_l < size(lines)) then
                i_l = i_l + 1
                text = lines(i_l)%s
            else
                text = ' '
            end if
            call GetCells(text,cell,'u')
            call WandelDPkt(cell(3)%s,1)
            read(cell(3)%s,*) knumEGr
            if(knumEGr > 0) kEGr = 1
            call gtk_widget_set_sensitive(idpt('QFirst'), 1_c_int)
            call gtk_widget_set_sensitive(idpt('QThird'), 0_c_int)
            call gtk_widget_set_sensitive(idpt('QSecond'), 0_c_int)
            if(knumEGr > 1) call gtk_widget_set_sensitive(idpt('QSecond'), 1_c_int)
            if(knumEGr > 2) call gtk_widget_set_sensitive(idpt('QThird'), 1_c_int)

            if(i_l < size(lines)) then
                i_l = i_l + 1
                text = lines(i_l)%s
            else
                text = ' '
            end if
            call GetCells(text,cell,'u')
            call WandelDPkt(cell(3)%s,1)
            read(cell(3)%s,*) ngrs

            if(i_l < size(lines)) then
                i_l = i_l + 1
                text = lines(i_l)%s
            else
                text = ' '
            end if
            call GetCells(text,cell,'u')
            call WandelDPkt(cell(3)%s,1)
            read(cell(3)%s,*) nab

            if(i_l < size(lines)) then
                i_l = i_l + 1
                text = lines(i_l)%s
            else
                text = ' '
            end if
            call GetCells(text,cell,'u')
            call WandelDPkt(cell(3)%s,1)
            read(cell(3)%s,*) nmu

            if(i_l < size(lines)) then
                i_l = i_l + 1
                text = lines(i_l)%s
            else
                text = ' '
            end if
            call GetCells(text,cell,'u')
            call WandelDPkt(cell(3)%s,1)
            call WandelDPkt(cell(4)%s,1)
            call WandelDPkt(cell(5)%s,1)
            knetto = 0
            read(cell(3)%s,*,IOSTAT=ios) knetto(1)
            read(cell(4)%s,*,IOSTAT=ios) knetto(2)
            read(cell(5)%s,*,IOSTAT=ios) knetto(3)

            if(i_l < size(lines)) then
                i_l = i_l + 1
                text = lines(i_l)%s
            else
                text = ' '
            end if
            call GetCells(text,cell,'u')
            call WandelDPkt(cell(3)%s,1)
            kbrutto = 0
            read(cell(3)%s,*,IOSTAT=ios) kbrutto(1)
            read(cell(4)%s,*,IOSTAT=ios) kbrutto(2)
            read(cell(5)%s,*,IOSTAT=ios) kbrutto(3)

            ip_binom = 0
            kbgv_binom = 0
            itm_binom = 0
            ilam_binom = 0
            ! optional BINPOI line: looked at before it is consumed
            if(i_l < size(lines)) then
                text = lines(i_l+1)%s
                call GetCells(text,cell,'u')
                if(INDEX(ucase(cell(2)%s),'BINPOI') > 0) then
                    i_l = i_l + 1
                    ip_binom = 0
                    kbgv_binom = 0
                    itm_binom = 0
                    ilam_binom = 0
                    read(cell(3)%s,*,IOSTAT=ios) ip_binom
                    read(cell(4)%s,*,IOSTAT=ios) kbgv_binom
                    read(cell(5)%s,*,IOSTAT=ios) itm_binom
                    read(cell(6)%s,*,IOSTAT=ios) ilam_binom
                    write(log_str, *) 'ipoi-params:',ip_binom,kbgv_binom,itm_binom,ilam_binom
                    call logger(55, log_str)
                end if
            end if
        end if
        ! as the three BACKSPACE of the old code:
        i_l = max(i_l - 3, 0)

        if(allocated(kbrutto_name)) deallocate(kbrutto_name)
        allocate(kbrutto_name(knumEGr))
        if(allocated(knetto_name)) deallocate(knetto_name)
        allocate(knetto_name(knumEGr))

        !write(55,'(1x)')
        !write(55,*) ' nchannels, knumEGr, ngrs, nab, nmu, knetto, kbrutto=', nchannels, knumEGr, ngrs, nab, nmu, knetto, kbrutto

        call InitVarsTV2(ngrs)
        allocate(SymboleA(ngrs),SymboleB(ngrs))
        do i=1,ngrs
            SymboleA(i)%s = ' '
            SymboleB(i)%s = ' '
        end do

        m1 = 0
        suchwort = 'SYMBOLE:'
        i_find = 0
        do i_s=1,16
            if(i_l + i_s > size(lines)) exit     ! former ios /= 0
            if(i_s > 15) exit                    ! Suchwort not found
            m1 = i_s
            if(INDEX(ucase(lines(i_l+i_s)%s),TRIM(suchwort)) > 0) then
                i_find = i_l + i_s
                exit
            end if
        end do
        if(i_find == 0) then
            i_l = min(i_l + 16, size(lines))
        else
            i_l = i_find
            do k=1,ngrs
                if(i_l >= size(lines)) exit      ! former ios /= 0
                i_l = i_l + 1
                text = lines(i_l)%s
                call GetCells(text,cell,' ')
                read(cell(1)%s,*) inum
                if(inum /= k) exit
                Symbole(k)%s = TRIM(cell(2)%s)
                Symtyp(k)%s  = TRIM(cell(3)%s)
                Einheit(k)%s = TRIM(cell(4)%s)
                Bedeutung(k)%s = TRIM(cell(5)%s)

                write(log_str, *) 'k=',k,' ',TRIM(Symbole(k)%s),' ',TRIM(symtyp(k)%s),' ',TRIM(einheit(k)%s),  ' ',TRIM(bedeutung(k)%s)
                call logger(55, log_str)
                if(ucase(symtyp(k)%s) == 'M') then
                    nvarsMD = nvarsMD + 1
                    if(nvarsMD == 1) then
                        if(.not.allocated(MDpoint)) then
                            allocate(MDpoint(1))
                            allocate(MDpointrev(ngrs))
                            allocate(MDused(1))
                        end if
                    else
                        call IntModA1(MDpoint,nvarsMD)
                        call LogModA1(MDused,nvarsMD)
                    end if
                    MDpoint(nvarsMD) = k
                    MDpointrev(k) = nvarsMD
                    MDused(nvarsMD) = .true.
                end if
            end do
        end if
        ! as the three BACKSPACE of the old code:
        i_l = max(i_l - 3, 0)

        allocate(SymboleG, source=Symbole)
        do i=1,ngrs
            SymboleG(i)%s = ucase(symbole(i)%s)
        end do

        ugr = .TRUE.
        m1 = 0
        suchwort = 'WERTE, UNSICHERHEITEN:'
        i_find = 0
        do i_s=1,16
            if(i_l + i_s > size(lines)) cycle
            if(i_s > 15) exit                    ! Suchwort not found
            m1 = i_s
            if(INDEX(ucase(lines(i_l+i_s)%s),TRIM(suchwort)) > 0) then
                i_find = i_l + i_s
                exit
            end if
        end do
        if(i_find == 0) then
            i_l = min(i_l + 16, size(lines))
            ugr = .FALSE.
            write(log_str, *) 'Werte, Unsicherheiten NOT found'
            call logger(55, log_str)
        else
            i_l = i_find
            write(log_str, *) 'Werte, Unsicherheiten found'
            call logger(55, log_str)
            do k=1,ngrs
                if(i_l >= size(lines)) exit      ! former ios /= 0
                i_l = i_l + 1
                text = trim(lines(i_l)%s) // ctr//ctr
                write(log_str, *) 'ProRead_CSV: k=',k,' text=',TRIM(text)
                call logger(55, log_str)
                call GetCells(text,cell,' ')
                read(cell(1)%s,*) inum
                if(inum /= k) exit
                do i=3,9
                    call WandelDPkt(cell(i)%s,1)
                end do
                sdformel(k)%s = '  '
                read(cell(3)%s,*) Messwert(k)
                read(cell(4)%s,*) IVTL(k)
                if(len_trim(cell(5)%s) > 0)  sdformel(k)%s = cell(5)%s
                if(.false. .and. len_trim(cell(5)%s) > 0) then
                    sdformel(k)%s = cell(5)%s
                    do i=1,len_trim(sdformel(k)%s)
                        if(sdformel(k)%s(i:i) == ',') sdformel(k)%s(i:i) = '.'
                    end do
                end if
                read(cell(6)%s,*) SDwert(k)
                read(cell(7)%s,*) HBreite(k)
                read(cell(8)%s,*) IAR(k)
                read(cell(9)%s,*) StdUnc(k)
                IAR(k) = max(1,IAR(k))   ! Precautionary
            end do
        end if

        ! as the three BACKSPACE of the old code:
        i_l = max(i_l - 3, 0)

        cvgr = .TRUE.
        call InitVarsTV3(100)
        m1 = 0

        ISymbA = 0        ! 27.6.2023
        ISymbB = 0        !

        icovtyp = 1
        suchwort = 'COVARGRID:'
        i_find = 0
        do i_s=1,11
            if(i_l + i_s > size(lines)) exit     ! former ios /= 0
            if(i_s > 10) exit                    ! Suchwort not found
            if(INDEX(ucase(lines(i_l+i_s)%s),TRIM(suchwort)) > 0) then
                i_find = i_l + i_s
                exit
            end if
        end do
        if(i_find == 0) then
            i_l = min(i_l + 11, size(lines))
            cvgr = .FALSE.
        else
            i_l = i_find
            ncov = 0
            do while (i_l < size(lines))
                i_l = i_l + 1
                text = lines(i_l)%s
                text = trim(text)//ctr
                call GetCells(text,cell,' ')
                read(cell(1)%s,*,IOSTAT=ios) inum
                if(ios /= 0) exit
                ncov = ncov + 1
                if(inum /= ncov) exit
                do i=2,6
                    call WandelDPkt(cell(i)%s,1)
                end do
                read(cell(2)%s,*) ISymbA(ncov)
                read(cell(3)%s,*) ISymbB(ncov)
                read(cell(4)%s,*) icovtyp(ncov)
                CVformel(ncov)%s = cell(5)%s
                if(ios /= 0) cvformel(ncov)%s = ' '
                read(cell(6)%s,*) CovarVal(ncov)
                ISymbA(ncov) = ISymbA(ncov) - 1
                ISymbB(ncov) = ISymbB(ncov) - 1

                write(log_str, *) ncov,' ',ISymbA(ncov),' ',ISymbB(ncov),' ',icovtyp(ncov),  ' ',TRIM(CVformel(ncov)%s),' ',CovarVal(ncov)
                call logger(55, log_str)
            end do
        end if

        write(log_str, *) 'ncov=',ncov
        call logger(55, log_str)
        call IntmodA1(IsymbA,ncov)
        call IntmodA1(IsymbB,ncov)
        call IntmodA1(Icovtyp,ncov)
        call CharmodA1(CVFormel,ncov)
        call RealmodA1(Covarval,ncov)

        ! as the three BACKSPACE of the old code:
        i_l = max(i_l - 3, 0)

        suchwort = 'DCHAIN:'
        ! like the old code m1 is NOT reset here: with a large leftover m1
        ! the section ends immediately, the number of scanned lines depends on m1
        dchain_search: do
            m1 = m1 + 1
            if (m1 > 4) then
                ! as the three BACKSPACE of the old code:
                i_l = max(i_l - 3, 0)
                exit dchain_search
            end if
            if(i_l >= size(lines)) exit          ! former ios /= 0
            i_l = i_l + 1
            text = lines(i_l)%s
            if(INDEX(ucase(text),TRIM(suchwort)) > 0) then
                DChain = .true.
                if(i_l < size(lines)) then
                    i_l = i_l + 1
                    text = lines(i_l)%s
                else
                    exit dchain_search
                end if
                text = trim(text)//ctr
                !  call GetCells(text,cell,' ',enloc)
                call GetCells(text,cell,' ')
                read(cell(2)%s,*,IOSTAT=ios) kc
                if(ios /= 0) exit dchain_search
                read(cell(3)%s,*) ksep
                read(cell(4)%s,*,IOSTAT=ios) iv
                read(cell(5)%s,*,IOSTAT=ios) nnch
                read(cell(6)%s,*,IOSTAT=ios) kim
                read(cell(7)%s,*,IOSTAT=ios) DCBuildupAtSepar
                read(cell(8)%s,*,IOSTAT=ios) N_nuclides
                ! this line is only consumed; cell(2) is still the one of the
                ! line above, like in the old code
                if(i_l < size(lines)) then
                    i_l = i_l + 1
                end if
                Chaincode%s = adjustL(cell(2)%s)

                call WDSetComboboxAct('ComboboxDCchains',kc)
                ChainSelected = kc
                apply_separation = .false.
                if(ksep == 1) apply_separation = .true.
                call WDSetComboboxAct('DCcheckSepar', ksep)
                call WDSetCheckButton('DCcheckVorLam',iv)
                call WDSetComboboxAct('comboboxtextDCNCH', nnch)
                DCcommMeasmt = .false.
                if(kim == 1) DCcommMeasmt = .true.
                call WDSetCheckButton('DCcheckCommMeasmt',kim)
                call WDPutEntryInt('entryDCZBuildupNuk',DCBuildupAtSepar)

                i = N_Nuclides
                if(allocated(DCnuclide)) deallocate(DCnuclide,DCsymbT12,DCsymbLambda,DCsymbEffiA, &
                                           DCsymbEffiB,DCsymbEffiC,DCsymbYield)
                allocate(DCnuclide(i+5),DCsymbT12(i+5),DCsymbLambda(i+5),DCsymbEffiA(i+5), &
                                           DCsymbEffiB(i+5),DCsymbEffiC(i+5),DCsymbYield(i+5))

                do i=1,N_nuclides
                    if(i_l >= size(lines)) exit  ! former ios /= 0
                    i_l = i_l + 1
                    text = lines(i_l)%s
                    text = trim(text)//ctr
                    call GetCells(text,cell,' ')           !  ,enloc)
                    DCnuclide(i)%s = cell(2)%s
                    if(iv == 0) DCsymbT12(i)%s = cell(3)%s
                    if(iv == 1) DCsymbLambda(i)%s = cell(3)%s
                    DCsymbEffiA(i)%s = cell(4)%s
                    DCsymbEffiB(i)%s = cell(5)%s
                    DCsymbEffiC(i)%s = cell(6)%s
                    DCsymbYield(i)%s = cell(7)%s
                end do
                DChain_read_data = .true.
                exit dchain_search
            end if
        end do dchain_search
        ! as the three BACKSPACE of the old code:
        i_l = max(i_l - 3, 0)


        suchwort = 'ABKLINGGRID:'

        abgr = .FALSE.
        nwei = 0
        nkovzr = 0
        kpearson = 0
        kPMLE = 0
        kWTLS = 0
        use_WTLS = .FALSE.
        linfzbase = 1
        numd = 0
        m1 = 0
        i_find = 0
        do i_s=1,16
            if(i_l + i_s > size(lines)) exit     ! former ios /= 0
            if(i_s > 15) exit                    ! Suchwort not found
            m1 = i_s
            if(INDEX(ucase(lines(i_l+i_s)%s),TRIM(suchwort)) > 0) then
                i_find = i_l + i_s
                exit
            end if
        end do
        if(i_find == 0) then
            i_l = min(i_l + 16, size(lines))
            cvgr = .FALSE.
        else
            i_l = i_find
            abgr = .TRUE.
            FitDecay = .true.
            call InitVarsTV5(ndatmax)
            ablk: block
                if(i_l < size(lines)) then
                    i_l = i_l + 1
                    text = lines(i_l)%s
                else
                    exit ablk
                end if
                call GetCells(text,cell,'u')
                if(INDEX(ucase(cell(1)%s),'MODPAR') > 0) then
                    do i=1,3
                        read(cell(1+i)%s,*) ifit(i)
                    end do
                    read(cell(5)%s,*) nwei
                    read(cell(6)%s,*) nkovzr

                    if(max(ifit(1),ifit(2),ifit(3)) == 1) then
                        do i=1,3
                            if(ifit(i) == 0) ifit(i) = 3
                        end do
                    end if
                    mfitfix = 0
                    do i=1,3
                        if(ifit(i) <= 2) mfitfix = mfitfix + 1
                        !---cc  29.1.2024
                        if(mfitfix == i .and. knumEGr < i .and. nmodf/nchannels == knumEGr) then
                            ifit(i) = 3
                            mfitfix = mfitfix - 1
                        end if
                        !---cc
                    end do

                    read(cell(7)%s,*) kfitmeth
                    if(kfitmeth == 0) kpearson = 0
                    if(kfitmeth == 1) kpearson = 1
                    kPMLE = 0
                    if(kfitmeth == 2) kPMLE = 1
                    if(kfitmeth == 3) kWTLS = 1
                    fitmeth = 'WLS'
                    if(kpearson == 1) fitmeth = 'PLSQ'
                    if(kPMLE == 1) fitmeth = 'PMLE'
                    if(kWTLS == 1) fitmeth = 'WTLS'
                    if(kWTLS == 1) use_WTLS = .TRUE.

                    read(cell(8)%s,*) imenu1
                    linfzbase = imenu1

                    read(cell(9)%s,*,iostat=ios) ndefall
                    defineallxt = .false.
                    if(ios == 0 .and. ndefall == 1) defineallxt = .true.
                end if

                if(i_l < size(lines)) then
                    i_l = i_l + 1
                    text = lines(i_l)%s
                else
                    exit ablk
                end if
                call GetCells(text,cell,'u')
                if(INDEX(ucase(cell(1)%s),'TRENN-DATUM') > 0) then
                    read(cell(2)%s,'(a)') CFaelldatum
                end if
                use_absTimeStart = .false.                                 ! 24.7.2023
                if(len_trim(CFaelldatum) > 10) use_absTimeStart = .true.   !

                write(log_str, *) 'Faelldatum=',CFaelldatum
                call logger(55, log_str)

                do k=1,ndatmax
                    if(i_l >= size(lines)) exit  ! former ios /= 0
                    i_l = i_l + 1
                    text = trim(lines(i_l)%s)//ctr
                    call GetCells(text,cell,' ')
                    if(LEN_TRIM(cell(1)%s) == 0) exit

                    read(cell(1)%s,*) inum
                    numd = numd + 1
                    do i=3,15
                        call WandelDPkt(cell(i)%s,1)
                    end do
                    CStartzeit(numd)%s = TRIM(cell(2)%s)
                    i3 = 0       ! number of decimal points
                    i2 = 1
25                  i1 = INDEX(Cstartzeit(numd)%s(i2:),'.')
                    ! write(55,*) 'k=',k,'   i1,i2,i3=',i1,i2,i3,'   CStartzeit=',TRIM(CStartzeit(numd)),' -- ',cstartzeit(numd)(i2:)
                    if(i1 > 0) then
                        i3 = i3 + 1
                        i2 = i2 + i1
                        GOTO 25
                    end if
                    if(i3 == 1) call WandelDPkt(cell(2)%s,1)
                    read(cell(3)%s,*) dmesszeit(numd)
                    read(cell(4)%s,*) dbimpulse(numd)
                    read(cell(5)%s,*) dbzrate(numd)
                    read(cell(6)%s,*) sdbzrate(numd)
                    read(cell(7)%s,*) d0messzeit(numd)
                    read(cell(8)%s,*) d0impulse(numd)
                    read(cell(9)%s,*) d0zrate(numd)
                    read(cell(10)%s,*) sd0zrate(numd)
                    read(cell(11)%s,*) dnetrate(numd)
                    read(cell(12)%s,*) sdnetrate(numd)

                    !write(55,*) 'numd=',numd,' ',CStartzeit(numd)%s,' ',dmesszeit(numd),' ',dbimpulse(numd),   &
                    !        ' ',dbzrate(numd),' ',sdbzrate(numd),' ',d0messzeit(numd),' ',d0impulse(numd), &
                    !        ' ',d0zrate(numd),' ',sd0zrate(numd),' ',dnetrate(numd),' ',sdnetrate(numd)
                end do
                if(numd > 50) export_r = .false.
            end block ablk
        end if

        call CharmodA1(CStartzeit,numd)
        call RealmodA1(dmesszeit,numd)
        call RealmodA1(dbimpulse,numd)
        call RealmodA1(dbzrate,numd)
        call RealmodA1(sdbzrate,numd)
        call RealmodA1(d0messzeit,numd)
        call RealmodA1(d0impulse,numd)
        call RealmodA1(d0zrate,numd)
        call RealmodA1(sd0zrate,numd)
        call RealmodA1(dnetrate,numd)
        call RealmodA1(sdnetrate,numd)

        ! as the three BACKSPACE of the old code:
        i_l = max(i_l - 3, 0)

        if(.not.abgr) then
            i_l = max(i_l - m1, 0)
        end if

        suchwort = 'GAMSPK1-GRID:'
        gsp1gr = .FALSE.
        ! as one BACKSPACE of the old code:
        i_l = max(i_l - 1, 0)

        m1 = 0
        g1_search: do
            m1 = m1 + 1
            if(m1 > 200) exit
            if(gsp1gr) exit

            if(i_l >= size(lines)) exit          ! former ios /= 0
            i_l = i_l + 1
            text = lines(i_l)%s
            if(m1 > 25) then
                gsp1gr = .FALSE.
                exit  ! Suchwort not found
            end if
            if(INDEX(ucase(text),TRIM(suchwort)) > 0) then
                gsp1gr = .TRUE.

                call InitVarsTV6(kdatmax)
                Gamspk1_Fit = .true.

                if(i_l >= size(lines)) exit g1_search   ! former ios /= 0
                i_l = i_l + 1
                text = lines(i_l)%s
                call GetCells(text,cell,'u')
                if(INDEX(ucase(cell(1)%s),'UNITRADIO') > 0) then
                    UnitR_effi_old = 0
                    UnitR_pgamm_old = 0
                    UnitRadio = 1              ! defaults, keep valid values on unreadable input
                    ! since 10.12.2026 GK (csv): one value per cell, cell(2..6); very old
                    ! files give 7 values with obsolete %-flags at positions 3 and 5
                    ! (10.12.2026 GK). No %-flag semantics anywhere anymore.
                    kkN = 0
                    ii6 = 1
                    ii7 = 1
                    if(len_trim(cell(3)%s) == 0) then
                        ! legacy single-cell candidate from the old csv writer,
                        ! e.g. '1 1 1 1 1' (5 values) or '1 1 1 2 1 1 1' (7 old values)
                        utmp5 = 1
                        read(cell(2)%s,*,iostat=ios) utmp5
                        if(ios < 0) then
                            UnitRadio = utmp5   ! fewer than 5 items: parsed + defaults
                        elseif(ios == 0) then
                            UnitRadio = utmp5   ! exactly 5 values
                        else
                            ! more than 5 items: expect the old 7-value form with
                            ! obsolete %-flags at positions 3 and 5 -> reorder, no % logic
                            utmp7 = 1
                            read(cell(2)%s,*,iostat=ios) utmp7
                            if(ios == 0) then
                                UnitRadio = [ utmp7(1), utmp7(3), utmp7(5), utmp7(6), utmp7(7) ]
                                WRITE(log_str,*) 'Gamspk1 csv: legacy single-cell 7-value UnitRadio, %-flags ignored'
                                call logger(55, log_str)
                            else
                                WRITE(log_str,*) 'Gamspk1 csv: unreadable legacy UnitRadio line, defaults 1 used:', &
                                    TRIM(cell(2)%s)
                                call logger(55, log_str)
                                UnitRadio = 1
                            end if
                        end if
                    else
                        do k=1,7
                            if(len_trim(cell(1+k)%s) == 0) exit
                            read(cell(1+k)%s,*,iostat=ios) kkval
                            if(ios > 0) then
                                WRITE(log_str,*) 'Gamspk1 csv: unreadable UnitRadio cell', k+1, &
                                    TRIM(cell(1+k)%s), '- value 1 used, parsing stopped'
                                call logger(55, log_str)
                                exit
                            end if
                            if(k <= 5) then
                                unitRadio(k) = kkval
                            elseif(k == 6) then
                                ii6 = kkval
                            else
                                ii7 = kkval
                            end if
                            kkN = kkN + 1
                        end do
                        if(kkN == 7) then
                            ! old 7-value form: positions 3 and 5 held the obsolete %-flags
                            unitRadio(1:5) = [ unitRadio(1), unitRadio(3), unitRadio(5), ii6, ii7 ]
                            WRITE(log_str,*) 'Gamspk1 csv: legacy 7-cell UnitRadio form, %-flags ignored'
                            call logger(55, log_str)
                        end if
                    end if
                end if

                if(i_l >= size(lines)) exit g1_search   ! former ios /= 0
                i_l = i_l + 1
                text = lines(i_l)%s
                call GetCells(text,cell,'u')
                if(INDEX(ucase(cell(1)%s),'MEANTYP') > 0) then
                    read(cell(2)%s,*) kmwtyp
                end if

                if(i_l >= size(lines)) exit g1_search   ! former ios /= 0
                i_l = i_l + 1
                text = lines(i_l)%s
                call GetCells(text,cell,'u')
                if(INDEX(ucase(cell(1)%s),'FBT') > 0) then
                    call WandelDPkt(cell(2)%s,1)
                    read(cell(2)%s,*) FBT
                end if

                if(i_l >= size(lines)) exit g1_search   ! former ios /= 0
                i_l = i_l + 1
                text = lines(i_l)%s
                call GetCells(text,cell,'u')
                if(INDEX(ucase(cell(1)%s),'ECORRUSE') > 0) then
                    read(cell(2)%s,*) ecorrUse
                end if

                if(i_l >= size(lines)) exit g1_search   ! former ios /= 0
                text = lines(i_l+1)%s
                call GetCells(text,cell,'u')
                if(INDEX(ucase(cell(1)%s),'WMEXTSD') > 0) then
                    i_l = i_l + 1
                    read(cell(2)%s,*) WMextSD
                    WMextSD = 0         ! since 27.7.2022   shall no longer be used
                end if
                ! no 'WMEXTSD' line: current writers omit it, the data loop below re-reads
            else
                CYCLE
            end if

            call WDPutSelRadio('radiobuttonG1', unitRadio(1))
            call WDPutSelRadio('radiobuttonG5', unitRadio(2))
            call WDPutSelRadio('radiobuttonG9', unitRadio(3))
            call WDPutSelRadio('radiobuttonG11', unitRadio(4))
            call WDPutSelRadio('radiobuttonG13', unitRadio(5))

            if(kmwtyp > 0) then
                call WDSetComboboxAct('comboboxGMWtyp', kmwtyp)
            else
                call WDSetComboboxAct('comboboxGMWtyp', 1)
            end if
            call WDPutEntryDouble('entry_b2LFactor', FBT,'(f6.3)')
            call WDSetCheckButton('checkbuttonGspk1EffiCov', ecorruse)
            call WDSetCheckButton('checkbuttonMeanOpt', WMextSD)

            numd = 0
            do k=1,kdatmax

                if(i_l >= size(lines)) exit      ! former ios /= 0
                i_l = i_l + 1
                text = trim(lines(i_l)%s)//ctr
                call WandelDPkt(text,1)
                call GetCells(text,cell,' ')
                if(LEN_TRIM(cell(1)%s) > 0) then
                    read(cell(1)%s,*,iostat=ios) idummy
                    if(ios /= 0 .or. idummy /= k) exit
                    numd = numd + 1

                    call IntmodA1(guse,numd)
                    call RealmodA1(erg,numd)
                    call RealmodA1(GNetRate,numd)
                    call RealmodA1(RateCB,numd)
                    call RealmodA1(RateBG,numd)
                    call RealmodA1(SDRateBG,numd)
                    call RealmodA1(effi,numd)
                    call RealmodA1(SDeffi,numd)
                    call RealmodA1(pgamm,numd)
                    call RealmodA1(SDpgamm,numd)
                    call RealmodA1(fatt,numd)
                    call RealmodA1(SDfatt,numd)
                    call RealmodA1(fcoinsu,numd)
                    call RealmodA1(SDfcoinsu,numd)

                    call RealmodA1(SDGNetRate,numd)

                    read(cell(2)%s,*) guse(numd)
                    read(cell(3)%s,*) erg(numd)
                    read(cell(4)%s,*) GNetRate(numd)
                    read(cell(5)%s,*) RateCB(numd)
                    read(cell(6)%s,*) RateBG(numd)
                    read(cell(7)%s,*) SDRateBG(numd)
                    read(cell(8)%s,*) effi(numd)
                    read(cell(9)%s,*) SDeffi(numd)
                    read(cell(10)%s,*) pgamm(numd)
                    read(cell(11)%s,*) SDpgamm(numd)
                    read(cell(12)%s,*) fatt(numd)
                    read(cell(13)%s,*) SDfatt(numd)
                    read(cell(14)%s,*) fcoinsu(numd)
                    read(cell(15)%s,*) SDfcoinsu(numd)

                    if(abs(SDfcoinsu(numd) - missingval) < EPS1MIN) SDfcoinsu(numd)= ZERO
                    if(abs(RateBG(numd) - missingval) < EPS1MIN) RateBG(numd)= ZERO
                    if(abs(SDRateBG(numd) - missingval) < EPS1MIN) SDRateBG(numd)= ZERO
                    ! if(UnitR_effi_old == 1) effi(numd) = effi(numd)/100._rn
                    ! if(UnitR_pgamm_old == 1) pgamm(numd) = pgamm(numd)/100._rn
                    
                    if(UnitRadio(2) == 1) SDeffi(numd) = SDeffi(numd)*effi(numd)           ! 7.12.2026 GK
                    if(UnitRadio(3) == 1) SDpgamm(numd) = SDpgamm(numd)*pgamm(numd)        !        
                    if(UnitRadio(4) == 1) SDfatt(numd) = SDfatt(numd)*fatt(numd)           !     
                    if(UnitRadio(5) == 1) SDfcoinsu(numd) = SDfcoinsu(numd)*fcoinsu(numd)  !
                else
                    exit
                end if
                !write(55,*) 'numd=',numd,' ',erg(numd),' ',GNetRate(numd),                      &
                !          ' ',RateCB(numd),' ',RateBG(numd),' ',SDRAteBG(numd),                 &
                !          ' ',effi(numd),' ',SDeffi(numd),' ',pgamm(numd),' ',SDpgamm(numd),    &
                !          ' ',fatt(numd),' ',SDfatt(numd),' ',fcoinsu(numd),' ',SDfcoinsu(numd)
            end do

        end do g1_search

        ! as the three BACKSPACE of the old code:
        i_l = max(i_l - 3, 0)

        if(.not.abgr) then
            i_l = max(i_l - m1, 0)
        end if

        suchwort = 'KALFIT-GRID:'
        gkalf = .FALSE.
        ! as one BACKSPACE of the old code:
        i_l = max(i_l - 1, 0)

        m1 = 0
        do
            m1 = m1 + 1
            if(m1 > 200) exit
            if(i_l >= size(lines)) exit          ! former ios /= 0
            i_l = i_l + 1
            text = lines(i_l)%s
            if(m1 > 30) then
                gkalf = .FALSE.
                exit  ! Suchwort not found
            end if
            if(INDEX(ucase(text),TRIM(suchwort)) > 0) then
                gkalf = .TRUE.
                write(log_str, *) 'Kalfit-Grid: gefunden!'
                call logger(55, log_str)
                FitCalCurve = .true.

                if(i_l >= size(lines)) exit      ! former ios /= 0
                i_l = i_l + 1
                text = lines(i_l)%s
                call GetCells(text,cell,'n')
                read(cell(1+1)%s,*) nkalpts
                read(cell(1+2)%s,*) kal_polgrad

                ! CCtitle may itself contain the list separator (e.g. 'Brutto-
                ! zaehlraten (y; in 1/s), ... (x; in g/L)'). Those extra cells
                ! shift all columns behind the title ('Bad integer' crash).
                ! Read right-anchored instead: kUseUfit and Kal_fixp1 are the
                ! last two non-blank cells (if both hold integers), CCtitle is
                ! rebuilt from the cells in between, joined by the separator.
                i = len_trim(text)
                ncell_last = 0
                do k = 1, i
                    if (text(k:k) == ctr) ncell_last = ncell_last + 1
                end do
                if (i > 0) then
                    if (text(i:i) /= ctr) ncell_last = ncell_last + 1
                    ncell_last = min(ncell_last, 60)          ! size of cell(:)
                end if
                nA = 0                       ! last non-blank cell (Kal_fixp1?)
                nB = 0                       ! second last one (kUseUfit?)
                do k = ncell_last, 4, -1
                    if (len_trim(cell(k)%s) > 0) then
                        if (nA == 0) then
                            nA = k
                        else
                            nB = k
                            exit
                        end if
                    end if
                end do
                kk = 1
                Kal_fixp1 = 0
                nios = 1
                if (nB >= 4) then
                    read(cell(nB)%s,*,iostat=ios2) kk
                    if (ios2 == 0) read(cell(nA)%s,*,iostat=nios) Kal_fixp1
                end if
                if (nios /= 0) then              ! former record layout (no
                    kk = 1                       ! kUseUfit/Kal_fixp1 columns)
                    Kal_fixp1 = 0
                    nB = nA + 1                  ! title runs up to cell nA
                end if
                ctit = ' '
                cfirst = .true.
                do k = 4, nB - 1
                    if (cfirst) then
                        ctit = cell(k)%s
                        cfirst = .false.
                    else
                        ctit = ctit // ctr // cell(k)%s
                    end if
                end do
                CCtitle = ctit
                write(log_str,*) '  cctitle rebuilt=', trim(CCtitle)
                call logger(55, log_str)
                use_UfitKal = .true.
                if(kk == 0) use_UfitKal = .false.
                call InitVarsTV7(nkalpts)            ! 17.3.2026 GK

                do k=1,nkalpts
                    if(i_l >= size(lines)) exit  ! former ios /= 0
                    i_l = i_l + 1
                    text = lines(i_l)%s
                    call GetCells(text,cell,' ')
                    if(LEN_TRIM(cell(1)%s) == 0) exit
                    if(INDEX(cell(1)%s,'Titeltext') > 0) exit
                    read(cell(1)%s,*) inum
                    do i=2,5
                        call WandelDPkt(cell(i)%s,1)
                    end do
                    read(cell(2)%s,*) xkalib(k)
                    read(cell(3)%s,*) uxkalib(k)
                    read(cell(4)%s,*) ykalib(k)
                    read(cell(5)%s,*) uykalib(k)

                end do

                FitCalCurve = .true.
                exit
            end if
        end do

        suchwort = 'MEANS:'
        ! as the seven BACKSPACE of the old code:
        i_l = max(i_l - 7, 0)

        m1 = 0
        do
            m1 = m1 + 1
            if(m1 > 200) exit
            if(i_l >= size(lines)) exit          ! former ios /= 0
            i_l = i_l + 1
            text = lines(i_l)%s
            if(len_trim(text) == 0) exit
            call GetCells(text,cell,'n')

            if(m1 > 30) then
                exit  ! Suchwort not found
            end if
            if(INDEX(ucase(cell(1)%s),TRIM(suchwort)) > 0) then
                write(log_str, *) 'Means: gefunden!'
                call logger(55, log_str)
                if(i_l >= size(lines)) exit      ! former ios /= 0
                i_l = i_l + 1
                text = lines(i_l)%s
                call GetCells(text,cell,'n')
                read(cell(1)%s,'(a)') word
                if(trim(ucase(word)) /= 'MEANTYP') then
                    ifehl = 1
                    exit
                end if
                if(allocated(k_MDtyp)) deallocate(k_MDtyp)
                allocate(k_MDtyp(nvarsMD))
                allocate(fbayMD(nvarsMD))
                allocate(umeanMD(nvarsmd),nvMD(nvarsMD),smeanMD(nvarsMD),meanMD(nvarsMD))

                do i=1,nvarsMD
                    read(cell(1+i)%s,*) k_MDtyp(i)
                end do

                if(i_l >= size(lines)) exit      ! former ios /= 0
                i_l = i_l + 1
                text = lines(i_l)%s
                call WandelDPkt(text,1)
                call GetCells(text,cell,'n')
                word = cell(1)%s
                if(trim(ucase(word)) /= 'REFMEAN') then
                    ifehl = 1
                    ! exit
                end if
                read(cell(1+1)%s,*,iostat=ios) refdataMD
                write(log_str, *) 'readcsv: refdataMD=',refdataMD
                call logger(55, log_str)

                if(allocated(nvalsMD)) deallocate(nvalsMD)
                allocate(nvalsMD(nvarsMD))
                if(allocated(meanID)) deallocate(meanID)
                allocate(meanID(nvarsMD))
                nn = 0
                allocate(ixdanf(nvarsMD))
                ixdanf(1) = 0
                allocate(xdataMD(1))
                xdataMD(1)= 0._rn

                do k=1,nvarsMD

                    nvalsMD(k) = 0
                    if(i_l >= size(lines)) exit  ! former ios /= 0
                    i_l = i_l + 1
                    text = lines(i_l)%s

                    call GetCells(text,cellk,'n')
                    word = trim(cellk(1)%s)
                    i1 = index(ucase(word),'_DATA')
                    if(i1 > 0) then
                        kk1 = FindlocT(SymboleG,ucase(word(1:i1-1)))
                        write(log_str, *) 'kk1=',kk1
                        call logger(55, log_str)
                        kk2 = 0
                        if(kk1 > 0) kk2 = Findloc(MDpoint,kk1,dim=1)
                        if(kk2 /= k) then
                            write(log_str, *) '-------Problem: kk2 /= k!'
                            call logger(55, log_str)
                        end if
                        if(kk2 > 0) then
                            meanID(k)%s = trim(word)
                        end if
                    end if

                    nvalsMD(k) = 0
                    do i=1,100
                        read(cellk(1+i)%s,*,iostat=ios) zahl
                        if(ios /= 0) then
                            write(log_str, *) 'Lesefehler "zahl" in cellk: ',trim(cellk(1+i)%s)
                            call logger(55, log_str)
                            exit
                        end if
                        nvalsMD(k) = nvalsMD(k) + 1
                        nn = nn + 1
                        if(nvalsMD(k) == 1) ixdanf(k) = nn
                        if(nn == 1) then
                            xdataMD(nn) = zahl
                            ixdanf(1)= nn
                        else
                            call RealModA1(xdataMD,nn)
                            xdataMD(nn) = zahl
                            if(nvalsMD(k) == 1) ixdanf(k) = nn
                        end if
                    end do

                end do
                exit

            end if
        end do
        !------------------------------------------------------------------------

        alpha =  ONE - pnorm(kalpha)
        beta =  ONE - pnorm(kbeta)
        deallocate(cell,cellk)
        deallocate(ttext,text)

        if(Gamspk1_Fit) numd = numd*5

        !-----------------------------------------------------------------------------
        if(coverin > ZERO) then
            do i=nab+1,ngrs
                if(abs(Stdunc(i) - missingval) > EPS1MIN) Stdunc(i) = StdUnc(i)/coverin
                if(abs(SDwert(i) - missingval) > EPS1MIN) SDwert(i) = SDwert(i)/coverin
                if(abs(HBreite(i) - missingval) > EPS1MIN) HBreite(i) = HBreite(i)/coverin

                if(abs(Stdunc(i) - missingval) > EPS1MIN) &
                    call WTreeViewPutDoubleCell('treeview2', 11, i, StdUnc(i))
                if(abs(SDwert(i) - missingval) > EPS1MIN) &
                    call WTreeViewPutDoubleCell('treeview2', 8, i, SDwert(i))
                if(abs(HBreite(i) - missingval) > EPS1MIN) &
                    call WTreeViewPutDoubleCell('treeview2', 9, i, HBreite(i))
                write(log_str, *) 'Unsicherheiten / coverin dividert Symbol=',Symbole(i)%s,  ' StdUnc=',sngl(StdUnc(i)),' coverin=',int(coverin,2)
                call logger(55, log_str)
            end do
        end if

        do i=1,knumEGr    ! 27.12.2024  GK         27.4.2025
          if(index(ucase(Formeltext(i)%s),'SDECAY') > 0) DChainEGR = .true.
        end do

        call TransferToGTK(ugr,cvgr,fit,abgr,gsp1gr,imenu1,kmwtyp)

        item_setintern = .false.

    end subroutine ProRead_CSV
    !-----------------------------------------------------------------------

    !#######################################################################



!#######################################################################

    subroutine prosave

        ! Saves the project to a project file of format .TXP; it calls ProSave_CSV for the
        ! case of a CSV formatted project file.
        ! See chapter 3.6 "Structure of the project file" of the UncertRadio
        !    CHM Help file for more information.
        !
        ! For saving, all data values are to be read from the various dialog fields!

        !     Copyright (C) 2014-2023  Günter Kanisch
        use, intrinsic :: iso_c_binding,       only: c_ptr,c_null_ptr,c_null_char
        use ur_general_globals
        use UR_Gleich_globals
        use ur_dlim
        use ur_linft
        use ur_gspk1fit


        use Rout,                 only: WDGetTextviewString,WDGetComboboxAct,WDGetCheckButton, &
                                        WDGetSelRadio,WTreeViewGetStrArray,WTreeViewGetDoubleArray, &
                                        WTreeViewGetComboArray,WDGetEntryString,WDGetEntryDouble, &
                                        WTreeViewGetCheckArray,UpdateProName,WDGetSelRadioMenu, &
                                        FOpen
        use Top,                  only: WrStatusbar,CharModA1
        use RdSubs,               only: writeMDvec
        use CHF,                  only: ucase
        use UR_params,            only: EPS1MIN,ZERO
        use RG,                   only: modify_Formeltext
        use CHF,                  only: flfu

        use UR_DecChain,          only: DCList, DCBuildupAtSepar, &
                                        chaincode, DCcommMeasmt, &
                                        DCnuclide, DCsymbT12, &
                                        DCsymbLambda, &
                                        DCsymbEffiA, DCsymbEffiB, &
                                        DCsymbEffiC, DCsymbYield, &
                                        N_nuclides, DChain

    use file_io, only: logger   ! 16.10.2026: raw write(66) -> logger
        implicit none
    character(len=4096) :: log_str

        integer             :: k,i,imenu1,kxy,i1,m1,j,kk,nk,maxi                   ! ,kmwtyp
        integer             :: error_str_conv,iv,kc,kim,ksep,nnch
        character(len=2000) :: text                                   ! 12.8.2023
        character(len=len(fname)+ 32) :: fname_tmp

        character(len=2)    :: cdm
        character(len=20)   :: cheader
        logical             :: prot
!-----------------------------------------------------------------------
        prot = .false.
        ! prot = .true.

        text = ucase(fname)
        i1 = len_trim(text)
        if(project_format(fname) == 'CSV') then
            call ProSave_CSV()
            return
        end if

        cheader = 'Choose filename:'
        if(len_trim(fname)== 0) then
            call FOpen(ifehl, .true., cheader )
            if(ifehl == 1) return
        end if

        if(len_trim(fname) == 0) return

        call UpdateProName(fname)

        fname_tmp = flfu(fname, error_str_conv)
        if (error_str_conv > 0) write(*,*) 'Warning, could not convert file_name ' // &
            'to local encoding: ' // trim(fname_tmp)

        open (25, file=TRIM(fname_tmp), status='unknown')

        Call WDGetTextviewString('textview1',Titeltext)
        if(.true. .and. prot) then
            write(log_str, *) 'PS: GetTiteltext after reworking ====================================='
            call logger(66, log_str)
            do i=1,size(Titeltext)
                write(log_str, *) trim(Titeltext(i)%s)
                call logger(66, log_str)
            end do
            write(log_str, *) 'PS: GetTiteltext after reworking ====================================='
            call logger(66, log_str)
        end if

        Call WDGetTextviewString('textview2',Formeltext)
        ! remove empty equation lines at the end:
        do i=size(Formeltext),1,-1
            if(len_trim(Formeltext(i)%s) > 0) then
                call Charmoda1(Formeltext,i)
                exit
            end if
        end do

        if(FitDecay) then
            if(FitDecay) then
                Call WDGetTextviewString('textviewModelEQ',FormeltextFit)
                do i=size(FormeltextFit),1,-1
                    if(len_trim(FormeltextFit(i)%s) > 0) then
                        call Charmoda1(FormeltextFit,i)
                        exit
                    end if
                end do

                call WDGetComboboxAct('comboboxA1', ifit(1))
                call WDGetComboboxAct('comboboxA2', ifit(2))
                call WDGetComboboxAct('comboboxA3', ifit(3))

                call WDGetCheckButton('checkbuttonWFit', nwei)
                call WDGetCheckButton('checkbuttonCovZR', nkovzr)
                call WDGetCheckButton('checkbuttonAllm', ndefall)

                call WDGetSelRadio('radiobuttonNLSQ', kfitmeth)
                kfitmeth = kfitmeth - 1
                call WDGetComboboxAct('comboboxtextNCH', nchannels)

            end if
            !if(Gamspk1_Fit) then
            !end if
        end if

        maxi = 1
        do i=size(Titeltext),1,-1
            ! remove the last "empty" records of Titeltext:
            if(index(Titeltext(i)%s,char(32)//char(10)) == 1) cycle
            if(len_trim(Titeltext(i)%s) == 0) cycle
            maxi = i
            exit
        end do

        write(25,'(a)') '@Titeltext:'
        do i=1,maxi
            write(25,'(a)') Titeltext(i)%s
        end do
        write(25,'(a)') '@Formeltext:'

        do i=1,size(Formeltext)
            write(25,'(a)') Formeltext(i)%s
        end do

        if(allocated(FormeltextFit)) then
            if(FitDecay .OR. (Gamspk1_Fit .and. len_trim(Formeltextfit(1)%s) > 0) .or.   &
                SumEval_fit ) then
                write(25,'(a)') '@FormeltextFit:'
                do i=1,size(FormeltextFit)
                    write(25,'(a)') FormeltextFit(i)%s
                end do
            end if
        end if

        write(25,'(a)') '@Symbole-GRID:'
        write(25,'(a,i0)') 'nchs=',nchannels
        write(25,'(a,i0)') 'nEGr=',knumEGr
        write(25,'(a,i0)') 'ngrs=',ngrs
        write(25,'(a,i0)') 'nab=',nab
        write(25,'(a,i0)') 'nmu=',nmu

        call WTreeViewGetStrArray('treeview1', 2, ngrs, symbole)
        call WTreeViewGetStrArray('treeview1', 3, ngrs, symtyp)
        call WTreeViewGetStrArray('treeview1', 4, ngrs, einheit)
        call WTreeViewGetStrArray('treeview1', 5, ngrs, bedeutung)

        do i=1,ngrs
            symbole(i)%s   = ADJUSTL(symbole(i)%s)
            symtyp(i)%s    = ADJUSTL(symtyp(i)%s)
            einheit(i)%s   = ADJUSTL(einheit(i)%s)
            bedeutung(i)%s = ADJUSTL(bedeutung(i)%s)
        end do

        do k=1,ngrs
            write(25,'(10a)') Symbole(k)%s,' #',symtyp(k)%s,' #',einheit(k)%s, &
                ' #',bedeutung(k)%s,' #'
        end do

        write(25,'(a)') '@Menu1 und Menu2:'
        write(25,'(a,3i3)') 'knetto=',knetto(1),knetto(2),knetto(3)
        write(25,'(a,3i3)') 'kbrutto=',kbrutto(1),kbrutto(2),kbrutto(3)

        write(25,'(a)') '@Unc-Grid:'
        call WTreeViewGetDoubleArray('treeview2', 5, ngrs, Messwert)
        call WTreeViewGetComboArray('treeview2', 6, ngrs, IVTL)
        call WTreeViewGetStrArray('treeview2', 7, ngrs, SDFormel)
        call WTreeViewGetDoubleArray('treeview2', 8, ngrs, SDWert)
        call WTreeViewGetDoubleArray('treeview2', 9, ngrs, HBreite)
        call WTreeViewGetComboArray('treeview2', 10, ngrs, IAR)
        call WTreeViewGetDoubleArray('treeview2', 11, ngrs, StdUnc)
        do i=1,ngrs
            sdformel(i)%s   = ADJUSTL(sdformel(i)%s)
        end do

        do k=1,ngrs
            if(k > nab .and. coverin > ZERO) then   !
                if(abs(Stdunc(k) - missingval) > EPS1MIN) Stdunc(k) = StdUnc(k)*coverin
                if(abs(SDwert(k) - missingval) > EPS1MIN) SDwert(k) = SDwert(k)*coverin
                if(abs(HBreite(k) - missingval) > EPS1MIN) HBreite(k) = HBreite(k)*coverin
            end if
            if(k == 3) then
                write(log_str, *) 'len(sdformel(k)%s)=',len(sdformel(k)%s)
                call logger(66, log_str)
                write(log_str, *) 'len(text)=',len(text)
                call logger(66, log_str)
            end if

            write(text,'(a,1x,a2,es23.15e2,a2,i3,a2,a,a2,2(es23.15e2,a2),i2,a2,es23.15e2,a2)')    &
                Symbole(k)%s,' #', real(Messwert(k),8),' #',IVTL(k),' #',  &
                sdformel(k)%s,' #',real(sdwert(k),8),' #',real(HBreite(k),8),' #', &
                IAR(k),' #',real(StdUnc(k),8),' #'
            do j=1,20
                m1 = index(text, '  ')
                if(m1 == 0) exit
                text = text(1: m1-1) // trim(text(m1+2:))
            end do
            write(25,'(a)') ADJUSTL(TRIM(text))
        end do

        write(25,'(a)') '@Covar-Grid:'
        if(ncov > 0) then
            call WTreeViewGetComboArray('treeview3', 2, ncov, ISymbA)
            call WTreeViewGetComboArray('treeview3', 3, ncov, ISymbB)
            call WTreeViewGetComboArray('treeview3', 4, ncov, icovtyp)
            call WTreeViewGetStrArray('treeview3', 5, ncov, CVFormel)
            call WTreeViewGetDoubleArray('treeview3', 6, ncov, CovarVal)

            do i=1,ncov
                CVformel(i)%s   = ADJUSTL(CVformel(i)%s)
            end do
            do k=1,ncov
                ! For compatability with an old UR version, ISymbA andIsymbB
                ! are written here as number increased by +1 :
                write(text,'(3(i3,a2),a,a2,es23.15e2,a2)') ISymbA(k)+1,' #',ISymbB(k)+1,' #',icovtyp(k),' #',  &
                    CVformel(k)%s,' #',real(CovarVal(k),8),' #'
                write(25,'(a)') ADJUSTL(TRIM(text))
            end do
        end if

        IF(DChain) THEN
            ! 19.12.2024  GK         ! added 27.4.2025
            WRITE(25,'(a)') '@DChain:'
            call WDGetComboboxAct('ComboboxDCchains',kc)
                     write(log_str, *) 'ComboboxDCchains:  kc=',kc
                     call logger(66, log_str)
            i1 = index(DCList(kc)%s,':')
            chaincode%s = trim(adjustL(DCList(kc)%s(1:i1-1)))
            write(25,'(a,a)')'CHName=',chaincode%s

            call WDGetComboboxAct('comboboxtextDCNCH', nnch)
            call WDGetComboboxAct('DCcheckSepar', ksep)
            call WDGetCheckButton('DCcheckVorLam',iv)
            kim = 0
            if(DCcommMeasmt) kim = 1
            write(25,'(a,7i2)') 'Pars=',kc,ksep,iv,nnch,kim,DCBuildupAtSepar,N_nuclides

            i = N_Nuclides
            !if(allocated(nucname)) deallocate(nucname,T12Lam,effiA,effiB,effiC,eta)
            !allocate(nucname(i),T12Lam(i),effiA(i),effiB(i),effiC(i),eta(i))
            call WTreeViewGetStrArray('treeview9', 2, N_Nuclides, DCnuclide)
            if(iv == 0) call WTreeViewGetStrArray('treeview9', 3, N_nuclides, DCsymbT12)
            if(iv == 1) call WTreeViewGetStrArray('treeview9', 3, N_nuclides, DCsymbLambda)
            call WTreeViewGetStrArray('treeview9', 4, N_Nuclides, DCsymbEffiA)
            call WTreeViewGetStrArray('treeview9', 5, N_Nuclides, DCsymbEffiB)
            call WTreeViewGetStrArray('treeview9', 6, N_Nuclides, DCsymbEffiC)
            call WTreeViewGetStrArray('treeview9', 7, N_Nuclides, DCsymbYield)

            do i=1,N_nuclides
              if(iv == 0) then
                write(text,'(i0,a,6(a,a))') i,' #',DCnuclide(i)%s,' #',DCsymbT12(i)%s,' #', &
                                           DCsymbEffiA(i)%s,' #', DCsymbEffiB(i)%s,' #', &
                                           DCsymbEffiC(i)%s,' #',DCsymbYield(i)%s,' #'
              else
                write(text,'(i0,a,6(a,a))') i,' #',DCnuclide(i)%s,' #',DCsymbLambda(i)%s,' #', &
                                           DCsymbEffiA(i)%s,' #', DCsymbEffiB(i)%s,' #', &
                                           DCsymbEffiC(i)%s,' #',DCsymbYield(i)%s,' #'
              end if
              write(25,'(a)') trim(text)
            end do
        END IF

        if(FitDecay) then
            write(25,'(a)') '@Abkling-Grid:'
            call WDGetEntryString('entrySeparation', CFaelldatum)
            call WDGetComboboxAct('comboboxtextbase', imenu1)

            call WTreeViewGetStrArray('treeview5', 2, numd, CStartzeit)
            call WTreeViewGetDoubleArray('treeview5', 3, numd, dmesszeit)
            call WTreeViewGetDoubleArray('treeview5', 4, numd, dbimpulse)
            call WTreeViewGetDoubleArray('treeview5', 5, numd, dbzrate)
            call WTreeViewGetDoubleArray('treeview5', 6, numd, sdbzrate)
            call WTreeViewGetDoubleArray('treeview5', 7, numd, d0messzeit)
            call WTreeViewGetDoubleArray('treeview5', 8, numd, d0impulse)
            call WTreeViewGetDoubleArray('treeview5', 9, numd, d0zrate)
            call WTreeViewGetDoubleArray('treeview5', 10, numd, sd0zrate)
            call WTreeViewGetDoubleArray('treeview5', 11, numd, dnetrate)
            call WTreeViewGetDoubleArray('treeview5', 12, numd, sdnetrate)

            write(25,'(a,7i2)') 'ModPar=',(ifit(i),i=1,3),nwei,nkovzr,kfitmeth, ndefall
            write(25,'(a)') CFaelldatum
            write(25,*) imenu1

            do k=1,numd
                write(text,'(a,1x,a2,10(es23.15e2,a2))') trim(CStartzeit(k)%s),' #',real(dmesszeit(k),8),' #', &
                    real(dbimpulse(k),8),' #',  &
                    real(dbzrate(k),8),' #',real(sdbzrate(k),8),' #',real(d0messzeit(k),8),' #',     &
                    real(d0impulse(k),8),' #',real(d0zrate(k),8),' #',real(sd0zrate(k),8),' #',      &
                    real(dnetrate(k),8),' #',real(sdnetrate(k),8),' #'
                do j=1,20
                    m1 = index(text, '  ')
                    if(m1 == 0) exit
                    text = text(1: m1-1) //  trim(text(m1+2:))
                end do
                write(25,'(a)') ADJUSTL(TRIM(text))
            end do
        end if
        if(Gamspk1_Fit) then
            write(25,'(a)') '@Gamspk1-Grid:'
            call WDGetSelRadio('radiobuttonG1', unitRadio(1))
            call WDGetSelRadio('radiobuttonG5', unitRadio(2))
            call WDGetSelRadio('radiobuttonG9', unitRadio(3))
            call WDGetSelRadio('radiobuttonG11', unitRadio(4))
            call WDGetSelRadio('radiobuttonG13', unitRadio(5))

            write(25,'(a,5i2)') 'UnitRadio=',(UnitRadio(i),i=1,5)

            call WDGetComboboxAct('comboboxGMWtyp', kmwtyp)
            write(25,'(a,i2)') 'MeanTyp=',kmwtyp

            call WDGetEntryDouble('entry_b2LFactor', FBT)
            write(25,'(a,f7.4)') 'FBT=',real(FBT,8)

            call WDGetCheckButton('checkbuttonGspk1EffiCov', ecorruse)
            write(25,'(a,i1)') 'EcorrUse=',ecorrUse
            ! write(25,'(a,i1)') 'WMextSD=',WMextSD

            if(numd > 0) then
                kxy = numd/5
                call WTreeViewGetCheckArray('treeview6', 2, kxy, guse)
                call WTreeViewGetDoubleArray('treeview6', 3, kxy, erg)
                call WTreeViewGetDoubleArray('treeview6', 4, kxy, GNetRate)
                call WTreeViewGetDoubleArray('treeview6', 5, kxy, RateCB)
                call WTreeViewGetDoubleArray('treeview6', 6, kxy, RateBG)
                call WTreeViewGetDoubleArray('treeview6', 7, kxy, SDRateBG)
                call WTreeViewGetDoubleArray('treeview6', 8, kxy, effi)
                call WTreeViewGetDoubleArray('treeview6', 9, kxy, SDeffi)
                call WTreeViewGetDoubleArray('treeview6', 10, kxy, pgamm)
                call WTreeViewGetDoubleArray('treeview6', 11, kxy, SDpgamm)
                call WTreeViewGetDoubleArray('treeview6', 12, kxy, fatt)
                call WTreeViewGetDoubleArray('treeview6', 13, kxy, SDfatt)
                call WTreeViewGetDoubleArray('treeview6', 14, kxy, fcoinsu)
                call WTreeViewGetDoubleArray('treeview6', 15, kxy, SDfcoinsu)
                do k=1,kxy
                    write(text,'(i2,a2,13(es23.15e2,a2))') guse(k),' #',real(Erg(k),8),' #',real(GNetRate(k),8),' #', &
                        real(RateCB(k),8),' #', real(RateBG(k),8),' #',real(SDRateBG(k),8),' #',  &
                        real(effi(k),8),' #',real(SDeffi(k),8),' #',real(pgamm(k),8),' #',real(SDpgamm(k),8),' #',     &
                        real(fatt(k),8),' #',real(SDfatt(k),8),' #',real(fcoinsu(k),8),' #',real(SDfcoinsu(k),8),' #'
                    do j=1,20
                        m1 = index(text, '  ')
                        if(m1 == 0) exit
                        text = text(1: m1-1) //  trim(text(m1+2:))
                    end do
                    write(25,'(a)') ADJUSTL(TRIM(text))
                end do
            end if
        end if

        if(FitCalCurve) then
            write(25,'(a)') '@Kalfit-Grid:'
            kk = 0
            if(use_UfitKal) kk = 1
            write(25,'(a,i2,1x,i1,1x,i1,1x,i1)')  'KalPars=',nkalpts,kal_polgrad,kk,Kal_fixp1        ! 17.3.2026 GK
            write(25,'(a,a)') 'CCTitle=',trim(CCTitle)
            do i=1,nkalpts
                write(text,*) real(xkalib(i),8),' #',real(uxkalib(i),8),' #',real(ykalib(i),8),' #',real(uykalib(i),8)
                do j=1,20
                    m1 = index(text, '  ')
                    if(m1 == 0) exit
                    text = text(1: m1-1) //  trim(text(m1+2:))
                end do
                write(25,'(a)') ADJUSTL(TRIM(text))
            end do
        end if

        write(25,'(a)') '@Sonstige:'
        write(25,'(a,f8.6)') 'kalpha=',real(kalpha,8)
        write(25,'(a,f8.6)') 'kbeta=',real(kbeta,8)
        write(25,'(a,f5.3)') 'coverf=',real(coverf,8)
        if(coverin > ZERO) write(25,'(a,f5.3)') 'coverin=',real(coverin,8)
        write(25,'(a,f6.4)') '1-gamma=',real(W1minusG,8)
        write(25,'(a,f6.4)') 'GamDistAdd=',real(GamDistAdd,8)
        call WDGetSelRadioMenu('MT_NegLin',k)
        if(k == 1) write(25,'(a,a)') 'ModelType=','PosLin'
        if(k == 2) write(25,'(a,a)') 'ModelType=','GUM_restricted'
        if(k == 3) write(25,'(a,a)') 'ModelType=','NegLin'

        if(nvarsMD > 0) then
            write(25,'(a)') '@means:'
            if(ubound(k_MDtyp,dim=1) >= nvarsMD) write(25,'(a,20i2)') 'meantyp=',(k_MDtyp(i),i=1,nvarsMD)
            if(refdataMD > 0) then
                write(25,'(a,i3)') 'refmean=',refdataMD
            else
                write(25,'(a)') 'refmean=0'
            end if
            do nk=1,nvarsMD
                if(ubound(nvalsMD,dim=1) == 0 ) exit
                call writeMDvec(nk,.false.,25,cdm)
            end do
        end if
        if(kbgv_binom > 0) then
            write(25,'(a,i0,1x,i0,1x,i0,1x,i0)') 'BinPoi=',ip_binom,kbgv_binom,itm_binom,ilam_binom
        end if
        close (25)

        call WrStatusBar(3,' ')

    end subroutine ProSave



!#######################################################################

    SUBROUTINE ProSave_CSV

        ! Saves the project to a project file of format .CSV.
        ! See chapter 3.6 "Structure of the project file" of the UncertRadio
        ! documentation for more information.
        !
        ! For saving, all data values are to be read from the various dialog fields!
        ! Called by ProSave

        !     Copyright (C) 2014-2024  Günter Kanisch

        use, intrinsic :: iso_c_binding, only: c_ptr,c_null_ptr,c_null_char
        use UR_params, only: EPS1MIN, ZERO
        use ur_general_globals
        use UR_Gleich_globals
        use UR_DLIM
        use UR_Linft
        use UR_Gspk1Fit
        use Rout,               only: UpdateProName,WDGetTextviewString,WDGetEntryDouble,    &
                                      WTreeViewGetStrArray,WTreeViewGetDoubleArray,        &
                                      WTreeViewGetComboArray, WDGetEntryString, WDGetComboboxAct, &
                                      WDGetSelRadio, WDGetCheckButton, WTreeViewGetCheckArray,  &
                                      WDGetSelRadioMenu, wdgetentryint
        use Top,                only: WrStatusBar,CharModA1
        use file_io,              only: write_csv_bom
        use RdSubs,             only: WandelDPkt,writeMDvec
        use RG,                 only: modify_Formeltext
        use CHF,                only: flfu
        use translation_module, only: T => get_translation

        use UR_DecChain,        only: DCList,chaincode,DCBuildupAtSepar,DCcommMeasmt, &
                                      DCnuclide,DCsymbT12,DCsymbLambda,DCsymbEffiA,DCsymbEffiB, &
                                      DCsymbEffiC,DCsymbYield,N_nuclides,DChain

    use file_io, only: logger   ! 16.10.2026: raw write(66) -> logger
        implicit none
    character(len=4096) :: log_str

        integer              :: k, i, i2, imenu1, kxy, m1, kk, maxi, iv, kc, kim, ksep, nnch, i1
        integer              :: error_str_conv
        character(len=1024)  :: text
        character(len=2)     :: cdm
        character(32)        :: zahl

        character(len=1)     :: ctr
        character(len=len(fname)+ 32) :: fname_tmp

        !------------------------------------------------------------------------------------------
        ctr = sListSeparator

        if(len_trim(fname) == 0) return

        call UpdateProName(fname)

        fname_tmp = flfu(fname, error_str_conv)
        if (error_str_conv > 0) write(*,*) 'Warning, could not convert file_name ' // &
                                           'to local encoding: ' // trim(fname_tmp)

        open (25, file=trim(fname_tmp), status='unknown')

        ! UTF-8 BOM at the very first byte: content stays UTF-8 (doctrine), the
        ! BOM only tells Windows Excel that this csv file is UTF-8
        call write_csv_bom(25)

        call WDGetTextviewString('textview1', titeltext)
        do i=size(Titeltext),1,-1
            if(len_trim(Titeltext(i)%s) > 0) then
                call Charmoda1(Titeltext,i)
                exit
            end if
        end do

        call WDGetTextviewString('textview2', formeltext)
        ! remove empty equation lines at the end:
        do i=size(Formeltext),1,-1
            if(len_trim(Formeltext(i)%s) > 0) then
                call Charmoda1(Formeltext,i)
                exit
            end if
        end do

        if(FitDecay) then
            if(FitDecay) THEN
                call WDGetTextviewString('textviewModelEQ', FormeltextFit)
                do i=size(FormeltextFit),1,-1
                    if(len_trim(FormeltextFit(i)%s) > 0) then
                        call Charmoda1(FormeltextFit,i)
                        exit
                    end if
                end do

                call WDGetComboboxAct('comboboxA1', ifit(1))
                call WDGetComboboxAct('comboboxA2', ifit(2))
                call WDGetComboboxAct('comboboxA3', ifit(3))

                call WDGetCheckButton('checkbuttonWFit', nwei)
                call WDGetCheckButton('checkbuttonCovZR', nkovzr)
                call WDGetCheckButton('checkbuttonAllm', ndefall)

                call WDGetSelRadio('radiobuttonNLSQ', kfitmeth)
                kfitmeth = kfitmeth - 1
                call WDGetComboboxAct('comboboxtextNCH', nchannels)

            end if
        end if

        i2 = 1
        do i=LEN_TRIM(fname),1,-1
            if(fname(i:i) == dir_sep) then
                i2 = i + 1
                exit
            end if
        end do

        write(25,'(a,a1,a,15a1)') 'Project:',ctr,trim(fname(i2:)),(ctr,i=1,15)

        maxi = 1
        do i=size(Titeltext),1,-1
            ! remove the last "empty" records of Titeltext:
            if(index(Titeltext(i)%s,char(32)//char(10)) == 1) cycle
            if(len_trim(Titeltext(i)%s) == 0) cycle
            maxi = i
            exit
        end do

        write(25,'(a,15a1)') 'Titeltext:',(ctr,i=1,15)
        m1 = 0
        k = 0

        do k=1,maxi
            if(INDEX(titeltext(k)%s,ctr) > 0) THEN
                write(25,'(i3,a1,a1,a,a1,14a1)') k,ctr,'"',titeltext(k)%s,'"',(ctr,i=1,14)
            else
                write(25,'(i3,a1,a,14a1)') k,ctr,titeltext(k)%s,(ctr,i=1,14)
            end if
        end do

        write(25,'(a,14a1)') 'Formeltext:',(ctr,i=1,14)
        m1 = 0
        k = 0

        do k=1,size(Formeltext)
            if(k == size(Formeltext) .and. len_trim(Formeltext(k)%s) == 0) exit
            write(25,'(i3,a1,a,14a1)') k,ctr,Formeltext(k)%s,(ctr,i=1,14)
        end do

        if(FitDecay) then
            write(25,'(a,15a1)') 'FormeltextFit:',(ctr,i=1,15)

            do k=1,size(FormeltextFit)
                if(k == size(FormeltextFit) .and. len_trim(FormeltextFit(k)%s) == 0) exit
                write(25,'(i3,a1,a,14a1)') k,ctr,FormeltextFit(k)%s,(ctr,i=1,14)
            end do
        end if

        write(25,'(a,15a1)') 'Optionen:',(ctr,i=1,15)
        write(zahl,'(f8.6)') real(kalpha,8)
        call WandelDPkt(zahl,2)
        write(25,'(a1,a,a1,a,13a1)') ctr,'kalpha',ctr,trim(zahl),(ctr,i=1,13)
        write(zahl,'(f8.6)') real(kbeta,8)
        call WandelDPkt(zahl,2)
        write(25,'(a1,a,a1,a,13a1)') ctr,'kbeta',ctr,trim(zahl),(ctr,i=1,13)

        write(zahl,'(f8.2)') real(coverf,8)
        call WandelDPkt(zahl,2)
        write(25,'(a1,a,a1,a,a1,a,12a1)') ctr,'coverf',ctr,trim(zahl),ctr, &
                                          T("coverage factor for uncertainty (output)"), &
                                          (ctr,i=1,12)

        write(zahl,'(f8.2)') real(max(ZERO,coverin),8)
        call WandelDPkt(zahl,2)
        write(25,'(a1,a,a1,a,a1,a,12a1)') ctr,'coverin',ctr,trim(zahl),ctr, &
                                          T("coverage factor for uncertainty (input)"), &
                                          (ctr,i=1,12)

        write(zahl,'(f8.6)') real(W1minusG,8)
        call WandelDPkt(zahl,2)
        write(25,'(a1,a,a1,a,a1,a,12a1)') ctr,'1-gamma',ctr,trim(zahl),ctr, &
                                          T('Probability for confidence'),(ctr,i=1,12)

        call WDGetEntryDouble('entryOptGamDistAdd', GamDistAdd)
        write(zahl,'(f8.6)') real(GamDistAdd,8)
        call WandelDPkt(zahl,2)
        write(25,'(a1,a,a1,a,a1,a,12a1)') ctr,'GamDistAdd',ctr,trim(zahl),ctr, &
                                          T('Gamma-distribution parameter'),(ctr,i=1,12)


        call WDGetSelRadiomenu('MT_NegLin',k)
        if(k == 1) then
            write(zahl,'(a)') 'PosLin'
            write(25,'(a1,a,a1,a,a1,a,12a1)') ctr,'ModelType',ctr,trim(zahl),ctr, &
                                              T('posit. linear, with DL', .true.),(ctr,i=1,12)
        end if
        if(k == 2) then
            write(zahl,'(a)') 'GUM_restricted'

            write(25,'(a1,a,a1,a,a1,a,12a1)') ctr,'ModelType',ctr,trim(zahl),ctr, &
                                              T('only GUM, without DL', .true.),(ctr,i=1,12)
        end if
        if(k == 3) then
            write(zahl,'(a)') 'NegLin'
            write(25,'(a1,a,a1,a,a1,a,12a1)') ctr,'ModelType',ctr,trim(zahl),ctr, &
                                              T('negat. linear, with DL', .true.),(ctr,i=1,12)
        end if

        write(25,'(a,15a1)') 'Projektparameter:',(ctr,i=1,15)

        write(25,'(a1,a,a1,i1,a1,a,12a1)') ctr,'nchs',ctr,nchannels,ctr, T('number of counting channels'),(ctr,i=1,12)
        write(25,'(a1,a,a1,i1,a1,a,12a1)') ctr,'nEGr',ctr,knumEGr,ctr, T('number of output quantities'),(ctr,i=1,12)
        write(25,'(a1,a,a1,i3,a1,a,12a1)') ctr,'ngrs',ctr,ngrs,ctr, T('number of quantities'),(ctr,i=1,12)
        write(25,'(a1,a,a1,i3,a1,a,12a1)') ctr,'nab',ctr,nab,ctr, T('number of dependent quantities'),(ctr,i=1,12)
        write(25,'(a1,a,a1,i3,a1,a,12a1)') ctr,'nmu',ctr,nmu,ctr, T('number of independent quantities'),(ctr,i=1,12)
        write(25,'(a1,a,a1,3(i3,a1),a,9a1)') ctr,'knetto',ctr,(knetto(i),ctr,i=1,3), T('No of net countrate symbol'),(ctr,i=1,9)
        write(25,'(a1,a,a1,3(i3,a1),a,9a1)') ctr,'kbrutto',ctr,(kbrutto(i),ctr,i=1,3), T('No of gross countrate symbol'),(ctr,i=1,9)


        write(25,'(a1,a,a1,4(i3,a1),a,9a1)') ctr,'BinPoi:',ctr,ip_binom,ctr,kbgv_binom,ctr,itm_binom,ctr,ilam_binom,ctr, &
            'index of p, R0, tm, lam (ip_binom, kbgv_binom,itm_binom,ilam_binom)',(ctr,i=1,9)


        write(25,'(15a1)') (ctr,i=1,15)

        call WTreeViewGetStrArray('treeview1', 2, ngrs, symbole)
        call WTreeViewGetStrArray('treeview1', 3, ngrs, symtyp)
        call WTreeViewGetStrArray('treeview1', 4, ngrs, einheit)
        call WTreeViewGetStrArray('treeview1', 5, ngrs, bedeutung)

        do i=1,ngrs
            symbole(i)%s   = ADJUSTL(symbole(i)%s)
            symtyp(i)%s    = ADJUSTL(symtyp(i)%s)
            einheit(i)%s   = ADJUSTL(einheit(i)%s)
            bedeutung(i)%s = ADJUSTL(bedeutung(i)%s)
        end do

        write(25,'(a,15a1)') 'Symbole:',(ctr,i=1,15)
        do k=1,ngrs
            write(25,'(i3,a1,4(a,a1),10a1)') k,ctr,Symbole(k)%s,ctr,symtyp(k)%s,ctr,einheit(k)%s, &
                ctr,bedeutung(k)%s,(ctr,i=1,10)
        end do

        write(25,'(a,15a1)') 'Werte, Unsicherheiten:',(ctr,i=1,15)

        call WTreeViewGetDoubleArray('treeview2', 5, ngrs, Messwert)
        call WTreeViewGetComboArray('treeview2', 6, ngrs, IVTL)
        call WTreeViewGetStrArray('treeview2', 7, ngrs, SDFormel)
        call WTreeViewGetDoubleArray('treeview2', 8, ngrs, SDWert)
        call WTreeViewGetDoubleArray('treeview2', 9, ngrs, HBreite)
        call WTreeViewGetComboArray('treeview2', 10, ngrs, IAR)
        call WTreeViewGetDoubleArray('treeview2', 11, ngrs, StdUnc)

        do i=1,ngrs
            sdformel(i)%s   = ADJUSTL(sdformel(i)%s)
        end do

        do k=1,ngrs

            if(k > nab .and. coverin > ZERO) then
                if(abs(Stdunc(k) - missingval) > EPS1MIN) Stdunc(k) = StdUnc(k)*coverin
                if(abs(SDwert(k) - missingval) > EPS1MIN) SDwert(k) = SDwert(k)*coverin
                if(abs(HBreite(k) - missingval) > EPS1MIN) HBreite(k) = HBreite(k)*coverin
            end if

            write(text,'(i3,a1,a,a1,es23.15e2,a1,i1,a1,  a,a1,es23.15e2,a1,es23.15e2,a1,  i1,a1,es23.15e2,a1, 6a1)')  &
                k,ctr,Symbole(k)%s,ctr,real(Messwert(k),8),ctr,IVTL(k),ctr,  &
                sdformel(k)%s,ctr,real(sdwert(k),8),ctr,real(HBreite(k),8),ctr, IAR(k),ctr,real(StdUnc(k),8),ctr,(ctr,i=1,6)
            call WandelDPkt(text,2)
            write(25,'(a)') trim(text)
        end do

        write(25,'(a,15a1)') 'CovarGrid:',(ctr,i=1,15)

        if(ncov > 0) THEN
            call WTreeViewGetComboArray('treeview3', 2, ncov, ISymbA)
            call WTreeViewGetComboArray('treeview3', 3, ncov, ISymbB)
            call WTreeViewGetComboArray('treeview3', 4, ncov, icovtyp)
            call WTreeViewGetStrArray('treeview3', 5, ncov, CVFormel)
            call WTreeViewGetDoubleArray('treeview3', 6, ncov, Covarval)

            do i=1,ncov
                call WandelDPkt(CVFormel(i)%s,2)
                CVformel(i)%s   = ADJUSTL(CVformel(i)%s)
            end do
            do k=1,ncov
                write(zahl,*) real(CovarVal(k),8)
                call WandelDPkt(zahl,2)
                write(text,'(i2,a1,i3,a1,i3,a1,i1,a1,a,a1,a,a1,9a1)') k,ctr,ISymbA(k)+1,ctr,ISymbB(k)+1,ctr,icovtyp(k),ctr,  &
                    CVformel(k)%s,ctr,zahl,ctr,(ctr,i=1,9)
                write(25,'(a)') trim(text)
            end do
        END if

        IF(DChain) THEN
            ! December 2024  GK:              27.4.2025
            call WDGetComboboxAct('ComboboxDCchains',kc)
            i1 = index(DCList(kc)%s,':')
            chaincode%s = trim(adjustL(DCList(kc)%s(1:i1-1)))
            call WDGetComboboxAct('comboboxtextDCNCH', nnch)
            call WDGetComboboxAct('DCcheckSepar', ksep)
            call WDGetCheckButton('DCcheckVorLam',iv)
            call WDGetCheckButton('DCcheckCommMeasmt',kim)
            DCcommMeasmt = .false.
            if(kim == 1) DCcommMeasmt = .true.
            call WDGetEntryInt('entryDCZBuildupNuk',DCBuildupAtSepar)

            WRITE(25,'(a,a1,7(a,a1),6a1)') 'DCHAIN:',ctr,'chain#',ctr,'Separ?',ctr,'lambda?',ctr, &
                              'nnch',ctr,'commMsmt?',ctr,'buildup#',ctr,'nuclds #',ctr,(ctr,i=1,6)
            WRITE(25,'(a,a1,7(i0,a1),6a1)') 'Pars',ctr,kc,ctr,ksep,ctr,iv,ctr,nnch,ctr,kim,ctr,DCBuildupAtSepar,ctr, &
                                                                   N_nuclides,ctr,(ctr,i=1,6)
            write(25,'(a,a1,a,a1,10a1)') 'CHName',ctr,chaincode%s,ctr,(ctr,i=1,9)
            i = N_Nuclides
            call WTreeViewGetStrArray('treeview9', 2, N_nuclides, DCnuclide)
            if(iv == 0) call WTreeViewGetStrArray('treeview9', 3, N_Nuclides, DCsymbT12)
            if(iv == 1) call WTreeViewGetStrArray('treeview9', 3, N_Nuclides, DCsymbLambda)
            call WTreeViewGetStrArray('treeview9', 4, N_Nuclides, DCsymbEffiA)
            call WTreeViewGetStrArray('treeview9', 5, N_Nuclides, DCsymbEffiB)
            call WTreeViewGetStrArray('treeview9', 6, N_Nuclides, DCsymbEffiC)
            call WTreeViewGetStrArray('treeview9', 7, N_Nuclides, DCsymbYield)
            do i=1,N_nuclides
                if(iv == 0) then
                  write(25,'(i0,a1,6(a,a1))') i,ctr,DCnuclide(i)%s,ctr,DCsymbT12(i)%s,ctr,DCsymbEffiA(i)%s,ctr, &
                                             DCsymbEffiB(i)%s,ctr,DCsymbEffiC(i)%s,ctr,DCsymbYield(i)%s,ctr
                else
                  write(25,'(i0,a1,6(a,a1))') i,ctr,DCnuclide(i)%s,ctr,DCsymbLambda(i)%s,ctr,DCsymbEffiA(i)%s,ctr, &
                                             DCsymbEffiB(i)%s,ctr,DCsymbEffiC(i)%s,ctr,DCsymbYield(i)%s,ctr
                end if
            end do
        END IF


        if(FitDecay) THEN

            call WDGetEntryString('entrySeparation', CFaelldatum)
            call WDGetComboboxAct('comboboxtextbase', imenu1)

            call WTreeViewGetStrArray('treeview5', 2, numd, CStartzeit)
            call WTreeViewGetDoubleArray('treeview5', 3, numd, dmesszeit)
            call WTreeViewGetDoubleArray('treeview5', 4, numd, dbimpulse)
            call WTreeViewGetDoubleArray('treeview5', 5, numd, dbzrate)
            call WTreeViewGetDoubleArray('treeview5', 6, numd, sdbzrate)
            call WTreeViewGetDoubleArray('treeview5', 7, numd, d0messzeit)
            call WTreeViewGetDoubleArray('treeview5', 8, numd, d0impulse)
            call WTreeViewGetDoubleArray('treeview5', 9, numd, d0zrate)
            call WTreeViewGetDoubleArray('treeview5', 10, numd, sd0zrate)
            call WTreeViewGetDoubleArray('treeview5', 11, numd, dnetrate)
            call WTreeViewGetDoubleArray('treeview5', 12, numd, sdnetrate)

            write(25,'(8(a,a1),6a1)') 'AbklingGrid:',ctr,'fitp1?',ctr,'fitp2?',ctr,'fitp3?',ctr,'weighted f.',ctr, &
                'use covs?',ctr,'fitmeth?',ctr,'time base(s/m):',ctr,(ctr,i=1,6)

            write(25,'(a,a1,8(i1,a1),6a1)') 'ModPar',ctr,(ifit(i),ctr,i=1,3),nwei,ctr,nkovzr,ctr,kfitmeth,ctr,  &
                imenu1,ctr,ndefall,ctr,(ctr,i=1,6)
            write(25,'(a,a1,a,a1,13a1)') 'Trenn-Datum',ctr,trim(CFaelldatum),ctr,(ctr,i=1,13)

            do k=1,numd
                write(text,'(i3,a1,a20,a1,10(es23.15e2,a1),3a1)') k,ctr,trim(CStartzeit(k)%s),ctr,real(dmesszeit(k),8),ctr,  &
                    real(dbimpulse(k),8),ctr,  &
                    real(dbzrate(k),8),ctr,real(sdbzrate(k),8),ctr,real(d0messzeit(k),8),ctr,     &
                    real(d0impulse(k),8),ctr,real(d0zrate(k),8),ctr,real(sd0zrate(k),8),ctr,      &
                    real(dnetrate(k),8),ctr,real(sdnetrate(k),8),ctr,(ctr,i=1,3)
                call WandelDPkt(text,2)
                text(5:24) = CStartzeit(k)%s
                write(25,'(a)') trim(text)
            end do
        END if

        if(Gamspk1_Fit) THEN
            write(25,'(a,15a1)') 'Gamspk1-Grid:',(ctr,i=1,15)
            call WDGetSelRadio('radiobuttonG1', unitRadio(1))
            call WDGetSelRadio('radiobuttonG5', unitRadio(2))
            call WDGetSelRadio('radiobuttonG9', unitRadio(3))
            call WDGetSelRadio('radiobuttonG11', unitRadio(4))
            call WDGetSelRadio('radiobuttonG13', unitRadio(5))
            write(25,'(a,a1,5(i1,a1),5a1)') 'UnitRadio',ctr,(UnitRadio(i),ctr,i=1,5),(ctr,i=1,5)

            call WDGetComboboxAct('comboboxGMWtyp', kmwtyp)
            write(25,'(a,a1,i2,14a1)') 'MeanTyp',ctr,kmwtyp,(ctr,i=1,14)

            call WDGetEntryDouble('entry_b2LFactor', FBT)
            write(text,'(a,a1,f9.6,14a1)') 'FBT',ctr,real(FBT,8),(ctr,i=1,14)
            call WandelDPkt(text,2)
            write(25,'(a)') trim(text)
            call WDGetCheckButton('checkbuttonGspk1EffiCov', ecorruse)
            write(25,'(a,a1,i1,14a1)') 'EcorrUse',ctr,ecorrUse,(ctr,i=1,14)
            call WDGetCheckButton('checkbuttonMeanOpt', WMextSD)

            kxy = numd/5
            call WTreeViewGetCheckArray('treeview6', 2, kxy, guse)
            call WTreeViewGetDoubleArray('treeview6', 3, kxy, erg)
            call WTreeViewGetDoubleArray('treeview6', 4, kxy, GNetRate)
            call WTreeViewGetDoubleArray('treeview6', 5, kxy, RateCB)
            call WTreeViewGetDoubleArray('treeview6', 6, kxy, RateBG)
            call WTreeViewGetDoubleArray('treeview6', 7, kxy, SDRateBG)
            call WTreeViewGetDoubleArray('treeview6', 8, kxy, effi)
            call WTreeViewGetDoubleArray('treeview6', 9, kxy, SDeffi)
            call WTreeViewGetDoubleArray('treeview6', 10, kxy, pgamm)
            call WTreeViewGetDoubleArray('treeview6', 11, kxy, SDpgamm)
            call WTreeViewGetDoubleArray('treeview6', 12, kxy, fatt)
            call WTreeViewGetDoubleArray('treeview6', 13, kxy, SDfatt)
            call WTreeViewGetDoubleArray('treeview6', 14, kxy, fcoinsu)
            call WTreeViewGetDoubleArray('treeview6', 15, kxy, SDfcoinsu)

            do k=1,kxy
                write(text,'(i3,a1,i1,a1,f7.2,a1,12(es23.15e2,a1) )') k,ctr,guse(k),ctr,real(Erg(k),8),ctr,  &
                    real(GNetRate(k),8),ctr,real(RateCB(k),8),ctr,  &
                    real(RateBG(k),8),ctr,real(SDRateBG(k),8),ctr,  &
                    real(effi(k),8),ctr,real(SDeffi(k),8),ctr,real(pgamm(k),8),ctr,real(SDpgamm(k),8),ctr,     &
                    real(fatt(k),8),ctr,real(SDfatt(k),8),ctr,real(fcoinsu(k),8),ctr,real(SDfcoinsu(k),8),ctr
                call WandelDPkt(text,2)
                write(25,'(a)') trim(text)
            end do
        end if

        if(FitCalCurve) then
            call WDGetEntryString('entryDKTitel', cctitle)
            call WDGetComboboxAct('comboboxDKPgrad', kal_Polgrad)
            kal_polgrad = kal_polgrad - 1
            call WTreeViewGetDoubleArray('treeview7', 2, nkalpts, xkalib)
            call WTreeViewGetDoubleArray('treeview7', 3, nkalpts, uxkalib)
            call WTreeViewGetDoubleArray('treeview7', 4, nkalpts, ykalib)
            call WTreeViewGetDoubleArray('treeview7', 5, nkalpts, uykalib)

            write(log_str, *) ' kal_Polgrad=',kal_Polgrad,'    cctitle=',trim(cctitle)
            call logger(66, log_str)
            kk = 0
            if(use_UfitKal) kk = 1
            write(25,'(6(a,a1),10a1)') 'Kalfit-Grid:',ctr,'nkalpts',ctr,'GradPolynom',ctr,'CCTitle',ctr, &
                                            'kUseUfit',ctr,'Kal_fixp1', (ctr,i=1,9)        ! 17.3.2026 GK
            write(25,'(a1,2(i3,a1),a,a1,2(i2,a1),12a1)') ctr,nkalpts,ctr,kal_polgrad,ctr,trim(CCtitle),ctr, &
                                          kk,ctr,Kal_fixp1,(ctr,i=1,12)
            do k=1,nkalpts
                write(text,'(i3,a1,4(es23.15e2,a1),10a1)') k,ctr,real(xkalib(k),8),ctr,real(uxkalib(k),8),ctr,real(ykalib(k),8),ctr,  &
                    real(uykalib(k),8),ctr,(ctr,i=1,10)
                call WandelDPkt(text,2)
                write(25,'(a)') trim(text)
            end do

        end if

        if(nvarsMD > 0) then
            write(25,'(a,15a1)') 'Means:',(ctr,i=1,15)
            write(25,'(a,a1,100(i1,a1))')  'Meantyp',ctr,(k_MDtyp(i),ctr,i=1,nvarsMD)
            write(25,'(a,a1,i0,15a1)') 'refmean',ctr,refdataMD,(ctr,i=1,15)
            do k=1,nvarsMD
                call writeMDvec(k,.true.,25,cdm)
            end do
        end if

        close (25)

        call WrStatusBar(3,' ')

    end subroutine ProSave_CSV

!#######################################################################

end module Project_IO
