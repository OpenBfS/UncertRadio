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
module Results_IO

    use UR_types, only: rn

    ! AutoReportWrite, SaveResults
    ! csv_retry_dialog, csv_write_line, csv_open (private helpers)

contains

    logical function csv_retry_dialog(filename, msg_first) result(again)

        ! Asks the user what to do when a csv file could not be opened or
        ! written, e.g. because it is still open in another application.
        ! Returns true if the caller may retry, false to abort.
        ! In automode (batch operation) no dialog is shown, thus the caller
        ! aborts immediately instead of waiting forever for a user.

        use, intrinsic :: iso_c_binding,   only: c_int
        use ur_general_globals,            only: automode
        use gtk,                           only: GTK_BUTTONS_OK_CANCEL, GTK_RESPONSE_OK, &
                                                 GTK_MESSAGE_WARNING
        use Rout,                          only: MessageShow
        use translation_module,            only: T => get_translation

        implicit none

        character(len=*), intent(in) :: filename, msg_first

        integer(c_int)               :: resp
        character(len=600)           :: msg

        again = .false.
        if (automode) return

        msg = trim(msg_first) // ' ' // trim(filename) // new_line('A') // &
              T("If file is open: close it and then click OK, otherwise Cancel!")
        call MessageShow(msg, GTK_BUTTONS_OK_CANCEL, "UncertRadio:", resp, &
                         mtype=GTK_MESSAGE_WARNING)
        again = (resp == GTK_RESPONSE_OK)
    end function csv_retry_dialog

    logical function csv_write_line(kunit, text, filename) result(ok)

        ! Writes one text line to the csv file connected to unit kunit
        ! (opened by open_csv_file). If the file is blocked by another
        ! application, the user is asked via csv_retry_dialog and the line
        ! is written again.

        use file_io,                 only: write_csv_raw
        use translation_module,      only: T => get_translation

        implicit none

        integer,          intent(in) :: kunit
        character(len=*), intent(in) :: text, filename

        integer                      :: ios

        ok = .true.
        do
            ios = write_csv_raw(kunit, text)
            if (ios == 0) return
            ok = csv_retry_dialog(filename, T("Error when writing to"))
            if (.not. ok) return
        end do
    end function csv_write_line

    logical function csv_open(kunit, filename, create, what) result(ok)

        ! Opens a csv file via file_io open_csv_file; if the file cannot be
        ! opened (e.g. blocked by another application), the user is asked
        ! via csv_retry_dialog whether a further attempt should be made.

        use file_io,            only: open_csv_file
        use translation_module, only: T => get_translation

        implicit none

        integer,          intent(in) :: kunit
        character(len=*), intent(in) :: filename
        logical,          intent(in) :: create
        character(len=*), intent(in) :: what

        integer                      :: ios

        ok = .true.
        do
            call open_csv_file(kunit, filename, create, ios)
            if (ios == 0) return
            ok = csv_retry_dialog(filename, what)
            if (.not. ok) return
        end do
    end function csv_open

!#######################################################################

    subroutine autoreportwrite()

        ! uncertradio can be started from an excel application for evaluating
        ! a project the filename of which was transferred to uncertradio
        ! as part of the uncertradios command line arguments (which also
        ! contains an argument like 'auto' or 'autosep').
        ! in this mode of operation, ur executes the evaluation and finally
        ! saves the set of result values as a record per output quantity into
        ! a csv file, either 'AutoReport-Result.csv' in the results path or,
        ! in AUTOSEP mode, the '_res.csv' file belonging to the project.
        !
        ! see chapter 5. of the uncertradio chm help file for more details.

        !     copyright (c) 2014-2023  günter kanisch

        use, intrinsic :: iso_c_binding, only: c_int
        use ur_general_globals,      only: fname, project_loadw, fname_getarg, sample_id, &
                                           results_path, autoreport, slistseparator,      &
                                           dir_sep, sdecimalpoint, gum_restricted, cgetarg
        use UR_Gleich_globals,       only: nab, symbole, knumegr, kegr, messwert, stdunc, &
                                           ifehl, coverf
        use ur_linft,                only: chisqr, ifit, fitdecay, sumeval_fit
        use ur_dlim,                 only: kalpha, kbeta, w1minusg, kbgrenzush, kbgrenzoSH
        use ur_gspk1fit,             only: gamspk1_fit
        use file_io,                 only: read_text_file, charv, logger
        use gtk,                     only: gtk_widget_set_visible, &
                                           gtk_buttons_ok, gtk_message_warning
        use top,                     only: idpt, charmodstr
        use rout,                    only: messageshow, pending_events, wdgetentrydouble
        use urdate,                  only: get_formated_date_time
        use ur_interfaces,           only: processloadpro_new
        use chf,                     only: ucase, flfu
        use translation_module,      only: T => get_translation

        implicit none

        character(len=4096)           :: log_str
        integer                       :: i, i1, ios, ik, neg, ibc, kunit
        character(len=50)             :: smpid
        character(len=20)             :: tdatum
        character(len=1)              :: ctr
        character(len=22)             :: cnum
        character(len=2000)           :: head18
        logical                       :: outsepar, isnew
        character(:), allocatable     :: fncsv, str1, str2, fname_auto_sep
        character(:), allocatable     :: btext, textb, text18, text18b
        real(rn)                      :: pe, upe, be, ube, lq, uq, slq, suq, dt, dl
        type(charv), allocatable      :: lines(:)
        integer(c_int)                :: resp

        ctr = slistseparator          ! ';'

        autoreport = .true.
        ifehl = 0
        ibc = 0
        kunit = 21

        outsepar = .false.
        if (index(ucase(fname),'zzurpr.') == 0 .and. ucase(cgetarg(1)%s) == 'AUTOSEP') &
            outsepar = .true.

        allocate(character(len=800)  :: fncsv, str1, str2, fname_auto_sep)
        allocate(character(len=1500) :: text18, text18b, textb, btext)

        call gtk_widget_set_visible(idpt('box3'), 0_c_int)
        call gtk_widget_set_visible(idpt('box4'), 0_c_int)
        call gtk_widget_set_visible(idpt('box5'), 0_c_int)
        call gtk_widget_set_visible(idpt('grid5'), 0_c_int)
        call gtk_widget_set_visible(idpt('box7'), 0_c_int)

        tdatum = get_formated_date_time()

        if (.not.outsepar) then
            fncsv = results_path // 'AutoReport-Result.csv'
        else
            fname = fname_getarg
            i1 = index(ucase(fname),'.CSV')
            if (i1 > 0) then
                ! a bare file name (no path separators) is placed in the
                ! results path; a name given with a path is used as it is
                if (index(fname,'/') == 0 .and. index(fname,'\') == 0) then
                    fname_auto_sep = results_path // trim(fname(1:i1-1)) // '_res.csv'
                else
                    fname_auto_sep = trim(fname(1:i1-1)) // '_res.csv'
                end if
                write(log_str, *) 'fname_auto_sep=', trim(fname_auto_sep)
                call logger(66, log_str)
            end if
            kunit = 18
        end if
        smpid = trim(sample_id)

        ! open the csv file as a raw byte stream (UTF-8 unchanged); a new file
        ! gets the UTF-8 BOM, so Excel recognises the encoding
        if (outsepar) then
            inquire(file=flfu(fname_auto_sep), exist=isnew)
            isnew = .not.isnew
            if (.not.csv_open(kunit, fname_auto_sep, isnew, T("Error when opening"))) then
                ifehl = 1
                return
            end if
        else
            write(log_str, *) 'fncsv=', trim(fncsv)
            call logger(66, log_str)
            inquire(file=flfu(fncsv), exist=isnew)
            isnew = .not.isnew
            if (.not.isnew) then
                ! the existing file must use the separators of the actual UR language;
                ! checked with a single read against the first data line
                call read_text_file(fncsv, lines, ios)
                if (ios == 0 .and. size(lines) >= 2) then
                    ifehl = 0
                    i1 = index(lines(2)%s, slistseparator)
                    if (i1 == 0 .or. i1 > 50) then
                        ifehl = 1
                        write(log_str, *) 'A:   i1=', int(i1, 2), ' sListSeparator=', slistseparator
                        call logger(66, log_str)
                    end if
                    if (ifehl == 0) then
                        if (len(lines(2)%s) >= 120) then
                            if (index(lines(2)%s(120:), sdecimalpoint) == 0) ifehl = 1
                        else
                            ifehl = 1
                        end if
                        if (ifehl == 1) then
                            write(log_str, *) 'B:'
                            call logger(66, log_str)
                        end if
                    end if
                end if
                if (ifehl == 1) then
                    write(log_str, *) 'C:'
                    call logger(66, log_str)
                    call charmodstr(str1, 800)
                    write(str2, *) T("Error with"), ' "' // T("Save to CSV") // '" ' // &
                                  T("the list separator of UR2") // ': ', slistseparator, new_line('A'), &
                                  T("or the decimal point of UR2") // ': ', sdecimalpoint, new_line('A'), &
                                  T("was not found in the file") // ": ", trim(fncsv), " !", &
                                  new_line('A'), new_line('A'), &
                                  T("One reason, e.g., might be an incompatible language selected in UR2."), new_line('A'), &
                                  T("Please, check") // ". " // T("See also Options - Pre-settings.")
                    call messageshow(trim(str2), gtk_buttons_ok, "SaveResults:", resp, &
                                     mtype=gtk_message_warning)
                    return
                end if
            end if
            if (.not.csv_open(kunit, fncsv, isnew, T("Error when opening"))) then
                ifehl = 1
                return
            end if
            if (isnew) then
                write(head18,'(100a)') '"#"',ctr,'"File"',ctr,'"Sample_id"',ctr, '"Date"',ctr, &
                    '"quantity"',ctr, &
                    '"PE"',ctr, '"uPE"',ctr,'"BE"',ctr,'"uBE"',ctr,'"LQ"',ctr,'"UQ"',ctr, &
                    '"sLQ"',ctr,'"sUQ"',ctr, &
                    '"DT*"',ctr,'"DL#"',ctr,'"NT"',ctr,'"k"',ctr,'"kalpha"',ctr,'"kbeta"',ctr,  &
                    '"1-gamma"',ctr,'"Chisqr"'
                if (.not.csv_write_line(kunit, head18, fncsv)) then
                    ifehl = 1
                    close(kunit)
                    return
                end if
            end if

            fname = trim(fname_getarg)
            write(log_str, *) 'Datei=', trim(fname)
            call logger(66, log_str)
            ibc = 1
            do i = len_trim(fname_getarg), 1, -1
                if (fname(i:i) == dir_sep) then
                    ibc = i + 1
                    exit
                end if
            end do
        end if

        ! the first output quantity is always processed (knumegr is loaded
        ! with the first ProcessLoadPro_new call); afterwards the number of
        ! output quantities bounds the loop, as in the historic version
        neg = 1
        do
            if (neg > knumegr .and. neg > 1) exit
            if (.not.outsepar .and. neg > 1 .and. fitdecay .and. ifit(neg) > 1) then
                neg = neg + 1
                cycle
            end if
            call processloadpro_new(merge(0, 1, neg == 1), neg)   ! evaluation of quantity neg
            call charmodstr(str1, 500)
            if (ifehl == 1) exit
            call pending_events()
            write(log_str, *) 'behind call ProcessLoadPro B :   autoreport=', autoreport
            call logger(66, log_str)
            if (.not.fitdecay .and. .not.gamspk1_fit .and. .not.sumeval_fit) chisqr = -1._rn

            call wdgetentrydouble('TRentryValue', pe)
            call wdgetentrydouble('TRentryUnc', upe)
            call wdgetentrydouble('TRentryValueBy', be)
            call wdgetentrydouble('TRentryUncBy', ube)

            call wdgetentrydouble('TRentryLQBy', lq)
            call wdgetentrydouble('TRentryUQBy', uq)
            slq = kbgrenzush
            suq = kbgrenzosh

            write(cnum,'(es12.5)') slq
            read(cnum, *) slq
            write(cnum,'(es12.5)') suq
            read(cnum, *) suq

            if (.not.gum_restricted) then
                call wdgetentrydouble('TRentryDT', dt)
                call wdgetentrydouble('TRentryDL', dl)
            end if

            if (outsepar) then
                ! Write to CSV file:
                if (neg == 1) then
                    write(btext,'(a)') 'Filename; date_time;#EG; PE; uPE; BE; uBE; LQ; UQ; sLQ; sUQ; DT; DL; ;'
                    write(textb, *) (symbole(i)%s, ctr, 'u(' // symbole(i)%s // ')', ctr, i=knumegr+1, nab)
                    btext = trim(btext) // trim(textb)
                    if (ctr == ',') then
                        do i = 1, len_trim(btext)
                            if (btext(i:i) == ';') btext(i:i) = ctr
                        end do
                    end if
                    if (.not.csv_write_line(kunit, btext, fname_auto_sep)) then
                        ifehl = 1
                        exit
                    end if
                end if
                write(text18,'(4a,i2,a1,10(es17.10,a1))') fname_auto_sep, ctr, tdatum, ctr, &
                    int(kegr, 2), ctr, &
                    pe, ctr, upe, ctr, be, ctr, ube, ctr, lq, ctr, &
                    uq, ctr, slq, ctr, suq, ctr, dt, ctr, dl, ctr
                text18 = adjustl(text18)
                write(text18b,'(a1,100(es17.10,a1))') ctr, &
                    (messwert(i), ctr, stdunc(i)*coverf, ctr, i=knumegr+1, nab)
                text18 = trim(text18) // trim(text18b)
                if (sdecimalpoint /= '.') then
                    ik = index(ucase(text18),'.csv') + 4
                    do i = ik, len_trim(text18)
                        if (text18(i:i) == '.') text18(i:i) = sdecimalpoint
                    end do
                end if
                if (.not.csv_write_line(kunit, text18, fname_auto_sep)) then
                    ifehl = 1
                    exit
                end if
            else
                ! Write to CSV file:
                write(text18,'(i2,a1,4(a,a1),10(es17.10,a1),i1,a,4(f7.5,a1),es12.5,a1)') &
                    neg, ctr, '"' // trim(fname(ibc:)) // '"', ctr, &
                    '"' // trim(smpid) // '"', ctr, trim(tdatum), ctr, &
                    '"' // trim(symbole(kegr)%s) // '"', ctr, &
                    pe, ctr, upe, ctr, be, ctr, ube, ctr, &
                    lq, ctr, uq, ctr, slq, ctr, suq, ctr, dt, ctr, dl, ctr, &
                    1, ctr, coverf, ctr, kalpha, ctr, kbeta, ctr, w1minusg, ctr, chisqr, ctr
                ik = index(text18,':') + 2
                if (sdecimalpoint /= '.') then
                    do i = ik, len_trim(text18)
                        if (text18(i:i) == '.') text18(i:i) = sdecimalpoint
                    end do
                end if
                if (.not.csv_write_line(kunit, text18, fncsv)) then
                    ifehl = 1
                    exit
                end if
            end if
            project_loadw = .true.
            neg = neg + 1
        end do

        call pending_events()

        close(kunit)
        autoreport = .false.

    end subroutine AutoReportWrite

    !###############################################################################

    subroutine SaveResults()

        ! this routine reacts to the SaveCSV button and saves the set of characteristic
        ! values to a csv file named UR-Saved-Results.csv, in the form of one record per
        ! UR evaluation. If this file already exists, it opens the file appends a record
        ! and closes the file again, otherwise, it creates this file, writes a header
        ! record and then the record from the UR evaluation and closes the file.
        !
        !     Copyright (C) 2014-2024  Günter Kanisch

        use, intrinsic :: iso_c_binding,  only: c_int
        use gtk,                    only: GTK_BUTTONS_OK, GTK_MESSAGE_WARNING
        use ur_general_globals,     only: fname, results_path, sListSeparator, &
                                          dir_sep, sDecimalPoint
        use UR_Gleich_globals,      only: symbole, kEGr, Messwert, Ucomb,      &
                                          ifehl, coverf
        use UR_Linft,               only: FitDecay, UcombLinf,                &
                                          UcombLfit, fitmeth, ChisqrLfit,      &
                                          fpaLYT, sfpaLYT
        use UR_DLIM,                only: decthresh, detlim, kalpha, kbeta,    &
                                          WertBayes, UcombBayes, W1minusG,     &
                                          KBgrenzu, KBgrenzo, KBgrenzuSH,      &
                                          KBgrenzoSH
        use UR_Mcc,                 only: est1LQ_BCI, est1UQ_BCI, xxmit1,      &
                                          xxsdv, xLQ, xUQ, xDT, XDL,           &
                                          xmit1, xsdv,                        &
                                          xxmit1PE, xxsdvPE, kcrun, kcmx
        use Rout,             only: WDGetEntryInt, WDGetEntryDouble, MessageShow
        use top,              only: CharModStr
        use file_io,          only: charv, read_text_file
        use URdate,           only: get_formated_date_time
        use UR_params,        only: EPS1MIN
        use translation_module, only: T => get_translation

        use file_io, only: logger   ! 16.10.2026: raw write(66) -> logger
        implicit none
        character(len=4096) :: log_str

        integer                   :: i, i1, ios
        integer                   :: k, finfo(13), ik, ibc

        character(len=10)         :: fityp
        character(len=20)         :: tdatum
        character(len=1)          :: ctr
        integer                   :: nmctot
        integer(c_int)            :: resp
        logical                   :: lexist, isnew
        character(:),allocatable  :: str1, tpart, str2, text16, cfnam
        character(len=2500)       :: head16
        type(charv), allocatable :: lines(:)
        !---------------------------------------------------------------------------------------
        ctr = sListSeparator         ! ';'
        ifehl = 0

        allocate(character(len=1300) ::  text16)
        allocate(character(len=1100) ::  str2, tpart)
        allocate(character(len=300)  ::  str1, cfnam)

        tdatum = get_formated_date_time()

        cfnam = results_path // 'UR-Saved-Results.csv'    ! unit 16 is used for writing
        !  finfo(9): file size in kB
        !  finfo(1): file size in Byte, or -1, if not existing
        call STAT(cfnam,finfo)
        inquire(file=cfnam, exist=lexist)
        write(log_str, *) 'SaveResults:   cfnam=',trim(cfnam),'   lexist=',lexist,'  filesize(byte)=',finfo(8),  'P-file = ',trim(fname)
        call logger(66, log_str)
        ibc = 1
        do i=LEN_TRIM(fname),1,-1
            if(fname(i:i) == dir_sep) then
                ibc = i+1
                exit
            end if
        end do

        if(lexist .and. finfo(8) > 0) then
            ! the existing csv file is checked with a single read via file_io;
            ! as in the historic version the first DATA line carries the check
            ! (the headline contains no decimal point at all)
            call read_text_file(cfnam, lines, ios)
            if(ios == 0 .and. SIZE(lines) >= 2) then
                ! the check reads lines(2) directly: assigning it to the deferred-
                ! length text16 would reallocate that buffer to the old line's
                ! length and make every longer new line raise 'End of record'
                i1 = index(lines(2)%s,sListSeparator)
                if(i1 == 0 .or. i1 > 50) then
                    ifehl = 1
                end if
                if(ifehl == 0) then
                    if(len(lines(2)%s) >= 120) then
                        i1 = index(lines(2)%s(120:),sDecimalPoint)
                        if(i1 == 0) then
                            ifehl = 1
                        end if
                    else
                        ifehl = 1
                    end if
                end if
            else
                ! historic behaviour: a file to append to must offer a first
                ! data line for the check, otherwise saving is refused
                ifehl = 1
            end if
            if(ifehl == 1) then
                call CharModStr(str1,400)
                write(str2,*) T("Error with"), ' "' // T("Save to CSV") // '" ' // &
                              T("the list separator of UR2") // ': ', sListSeparator, new_line('A'), &
                              T("or the decimal point of UR2") // ': ', sDecimalPoint, new_line('A'), &
                              T("was not found in the file") // ": ", trim(cfnam), " !", &
                              new_line('A'), new_line('A'), &
                              T("One reason, e.g., might be an incompatible language selected in UR2."), new_line('A'), &
                              T("Please, check") //". " // T("See also Options - Pre-settings.")

                call MessageShow(trim(str2), GTK_BUTTONS_OK, "SaveResults:", resp,mtype=GTK_MESSAGE_WARNING)
                return
            end if
        end if

        isnew = .not.lexist .or. finfo(8) == 0

        ! open the csv file as a raw byte stream (UTF-8 unchanged); a new or
        ! emptied file gets the UTF-8 BOM, so Excel recognises the encoding
        if (.not. csv_open(16, cfnam, isnew, T("Error when opening"))) then
            write(log_str, *) 'Save to csv:  open failed'
            call logger(66, log_str)
            ifehl = 1
            return
        end if

        call WDGetEntryInt('TRentryMCanzM', kcmx)
        call WDGetEntryInt('TRentryMCanzR', kcrun)

        call WDGetEntryDouble('TRentryMCValue', xmit1)
        call WDGetEntryDouble('TRentryMCunc', xsdv)
        call WDGetEntryDouble('TRentryMClq', xLQ)
        call WDGetEntryDouble('TRentryMCuq', xUQ)

        call WDGetEntryDouble('TRentryMCdt', xDT)
        call WDGetEntryDouble('TRentryMCdl', xDL)

        nmctot = kcmx*kcrun

        fityp = ' '
        if(FitDecay) fityp = fitmeth

        if(isnew) then
            write(head16,'(100a)') 'Comment',ctr,'CalcType',ctr,' ',ctr,'"#"',ctr,'"File"',ctr, &
                '"Date"',ctr,'"FitMeth"',ctr,'"quantity"',ctr,'"PE"',ctr, &
                '"uPE"',ctr,'"BE"',ctr,'"uBE"',ctr,'"LQ"',ctr,'"UQ"',ctr, &
            !  '"uPE"',ctr,'"uPE/PE"',ctr,'"BE"',ctr,'"uBE"',ctr,'"uPE/PE"',ctr, '"LQ"',ctr,'"UQ"',ctr, &
                '"sLQ"',ctr,'"sUQ"',ctr, &
                '"DT*"',ctr,'"DL#"',ctr,'"NT"',ctr,'"k"',ctr,'"kalpha"',ctr,'"kbeta"',ctr,  &
                '"1-gamma"',ctr,'"Chisqr"',ctr,'u(Fitp)',ctr,'Up(Fitp)',ctr,  &
                '"a1(1)"',ctr,'"a2(1)"',ctr,'"a3(1)"',ctr,  &
                '"ua1(1)"',ctr,'"ua2(1)"',ctr,'"ua3(1)"',ctr,  &
                '"a1(2)"',ctr,'"a2(2)"',ctr,'"a3(2)"',ctr,  &
                '"ua1(2)"',ctr,'"ua2(2)"',ctr,'"ua3(2)"',ctr,  &
                '"a1(3)"',ctr,'"a2(3)"',ctr,'"a3(3)"',ctr,  &
                '"ua1(3)"',ctr,'"ua2(3)"',ctr,'"ua3(3)"',ctr
            if (.not. csv_write_line(16, head16, cfnam)) ifehl = 1
            if(ifehl == 1) return
        end if

        ! Write data to CSV file:

        write(tpart,'(3(a,a1),i2,a1,4(a,a1))') '',ctr,'Analyt',ctr,'',ctr,kEGr,ctr,  &
            '"'//TRIM(fname(ibc:))//'"',ctr,trim(tdatum),ctr,trim(fityp),ctr,  &
            '"'//Symbole(kEGr)%s//'"',ctr
        if(FitDecay) then
            write(text16,'(a,10(es15.8,a1),i1,a1,7(es15.8,a1),18(es15.8,a1))')   &
                trim(tpart),Messwert(kEGr),ctr,Ucomb,ctr,WertBayes,ctr, &
                UcombBayes,ctr,KBgrenzu,ctr,KBgrenzo,ctr,KBgrenzuSH,ctr,KBgrenzoSH,ctr,decthresh,ctr,  &
                detlim,ctr,1,ctr,Coverf,ctr,kalpha,ctr,kbeta,ctr,W1minusG,ctr,chisqrLfit,ctr,  &
                UcombLfit,ctr,Ucomblinf,ctr,  &
                ( (fpaLYT(k,i),ctr,i=1,3),(sfpaLYT(k,i),ctr,i=1,3), k=1,3)
        else
            write(text16,'(a,10(es15.8,a1),i1,a1,7(es15.8,a1))')  &
                trim(tpart), Messwert(kEGr),ctr,Ucomb,ctr,WertBayes,ctr, &
                UcombBayes,ctr,KBgrenzu,ctr,KBgrenzo,ctr,KBgrenzuSH,ctr,KBgrenzoSH,ctr,decthresh,ctr,  &
                detlim,ctr,1,ctr,Coverf,ctr,kalpha,ctr,kbeta,ctr,W1minusG,ctr,chisqrLfit,ctr,  &
                UcombLfit,ctr,Ucomblinf,ctr
        end if
        ik = len_trim(tpart)

        if(sDecimalPoint /= '.') then
            do i=ik,LEN_TRIM(text16)
                if(text16(i:i) == '.') text16(i:i) = sDecimalPoint
            end do
        end if

        if (.not. csv_write_line(16, text16, cfnam)) ifehl = 1
        if(ifehl == 1) return

        if(abs(xmit1) > EPS1MIN .and. abs(xsdv) > EPS1MIN) then
            ! Results of MC simulation:
            if(allocated(tpart)) deallocate(tpart)
            allocate(character(len=800) :: tpart)
            write(tpart,'(2(a,a1),i8,a1,i3,a1,4(a,a1))') &
                '',ctr,'MC',ctr,nmctot,ctr,kEGr,ctr,'"'//TRIM(fname(ibc:))//'"',ctr, &
                TRIM(tdatum),ctr,trim(fityp),ctr,  &
                '"'//Symbole(kEGr)%s//'"',ctr
            write(text16,'(a,10(es15.8,a1))')  &
                trim(tpart),xxmit1PE,ctr,xxsdvPE,ctr,xxmit1,ctr,xxsdv,ctr, &
                xLQ,ctr,xUQ,ctr,est1LQ_BCI,ctr,est1UQ_BCI,ctr, xDT,ctr,xDL,ctr

            ik = len_trim(tpart) - 3
            if(sDecimalPoint /= '.') then
                do i=ik,LEN_TRIM(text16)
                    if(text16(i:i) == '.') text16(i:i) = sDecimalPoint
                end do
            end if
            if (.not. csv_write_line(16, text16, cfnam)) ifehl = 1
            if(ifehl == 1) return
        end if

!---------------------------------------------------------------------------

        deallocate(text16, str2,tpart, str1, cfnam)

        close (16)

    end subroutine SaveResults
!#######################################################################

end module Results_IO
