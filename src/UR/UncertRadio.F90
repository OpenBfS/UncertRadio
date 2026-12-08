!------------------------------------------------------------------------------!
! UncertRadio - Software for calculation of characteristic threshold values    !
! Copyright (C) 2014 - 2026 Günter Karnisch                                    !
!                                                                              !
! This program is free software: you can redistribute it and/or modify         !
! it under the terms of the GNU General Public License as published by         !
! the Free Software Foundation, either version 3 of the License, or            !
! (at your option) any later version.                                          !
!                                                                              !
! This program is distributed in the hope that it will be useful,              !
! but WITHOUT ANY WARRANTY; without even the implied warranty of               !
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the                 !
! GNU General Public License for more details.                                 !
!                                                                              !
! You should have received a copy of the GNU General Public License            !
! along with this program. If not, see <https://www.gnu.org/licenses/>.        !
!------------------------------------------------------------------------------!

! contains:
! gui_main
! checkStart
! monitor_coordinates
! FindMonitorRect

! DefColors
! Glade_modify
! check_cargs

program UncertRadio

    ! the main program of UncertRadio:

    ! it gets and interprets the command line arguments; sets the work_path and
    ! other path variables; gets the current Windows language and sets it later to
    ! a different language, if requated;
    ! sets envirnonment variables for PLPLOT; opens a file fort66.txt and several
    ! other files with similar names;
    ! sets the filename of the Glade file containing the GUI, which is user later
    ! in create_window;
    ! reads the congfig file UR2_cfg.dat;
    ! reads the screen/monitor configuration;
    ! checks if another UR instance is already running to prevent from running two instances;
    ! set the colors of UR (DefColors); includes also a contrast mode;
    ! create the UR window (create_window);
    ! starts processes like processing batch files, if requested by command line arguments;
    ! if no such process is to be started: it then starts the main GTK loop running the
    ! UncertRadio GUI;
    ! if the GTK main loop was stopped by the user, it closes files and terminates the
    ! program;
    ! if UR was used from within Excel (runauto=.true.), it terminates with an exit
    ! status=3 if an error had occurred before the GTK loop was stopped.

    use, intrinsic :: iso_c_binding

    use gtk,              only: gtk_init, &
                                gtk_main, &
                                gtk_main_quit, &
                                gtk_widget_set_visible, &
                                gtk_buttons_OK, &
                                gtk_widget_get_allocation, &
                                gtk_window_resize, &
                                gtk_widget_set_size_request, &
                                gtk_widget_set_sensitive, &
                                gtk_window_move, &
                                FALSE, &
                                GTK_MESSAGE_WARNING, &
                                GTK_BUTTONS_NONE, &
                                GTK_RESPONSE_OK, &
                                gtk_dialog_add_button, &
                                gtk_dialog_run, &
                                gtk_widget_show_all, &
                                gtk_widget_destroy, &
                                gtk_bin_get_child, &
                                gtk_label_set_markup

    use gtk_hl,           only: hl_gtk_message_dialog_new

    use gdk,              only: gdk_screen_get_monitor_at_point
    use gtk_sup,          only: is_UNIX_OS, convert_c_string
    use UR_types,         only: rn
    use gui_functions,    only: create_window, show_window
    use UR_gtk_globals,   only: UR_widgets, &
                                item_setintern, winPL_shown, prout_gldsys,  &
                                scrwidth_min, scrwidth_max, scrheight_min, monitorUR, gscreen, &
                                monitor_at_point

    use ur_general_globals, only: automode, fname_getarg, runbatser, runauto, prefix_path, &
                                  data_path, log_path, results_path, docs_path, example_path, &
                                  wpunix, batest_on, actpath, Excel_langg, user_cfg_path, &
                                  autoreport, fname, Sample_ID, &
                                  Excel_sDecimalPoint,Excel_sListSeparator,sDecimalPoint,sListSeparator, &
                                  bat_serial, bat_mc, serial_csvinput, &
                                  base_project_SE, kfrom_SE, kto_SE,cgetarg, progstart_on, simul_ProSetup, &
                                  done_simul_ProSetup,open_project_parts, dir_sep, UR_git_hash, UR_version_tag, &
                                  fileToSimulate

    use g
    ! use g,                  only: g_get_current_dir, g_path_is_absolute, g_chdir, &
    !                               g_get_home_dir, g_get_user_config_dir, g_get_user_data_dir

    use Rout,               only: MessageShow, pending_events, WDNotebookSetCurrPage
    use Results_IO,           only: AutoReportWrite
    use UR_interfaces,      only: ProcessLoadPro_new
    use CHF,                only: ucase, StrReplace, fltu, flfu
    use gtk_draw_hl,        only: gtkallocation
    use UR_Loadsel,         only: NBcurrentPage
    use Top,                only: CharModA1, idpt
    use urInit,             only: READ_CFG
    use UR_Gleich_globals,  only: ifehl

    use UR_params,          only: UR2_CFG_FILE, LOCKFILENAME, GPL_HEADER, GLADEORG_FILE
    use translation_module, only: T => get_translation
    use file_io,            only: logger, read_config
    use UR_tests,           only: run_tests

    implicit none

    integer                    :: ncomargs, i, i1, error_str_conv, iostat, nio, nio_src, nl

    character(512)             :: tmp_str
    character(512)             :: cfg_lines(128)
    character(256)             :: log_str
    character(:), allocatable  :: message, title, userfile

    real(rn)                   :: start, finish
    integer(c_int)             :: resp, mposx, mposy
    integer(c_int), parameter  :: RESP_OWN_RISK = 99

    logical                    :: exist, ur_runs, dir_ok

    type(c_ptr)                :: dlg, junk, risk_btn, risk_lbl
    character(512)             :: rmessage(3)

    !--------------------------------------------------------------------------------------

    allocate(character(512) :: fname_getarg)
    ! Check the os; i think atm the convinient way to do this is to use
    ! the is_UNIX_OS function from gtk_sup
    wpunix = is_UNIX_OS()
    if (wpunix) then
        dir_sep = '/'
    else
        dir_sep = '\'
    end if

	! set all path variables. Ensure that they all have utf-8 encoding
    ! get the current directory using the GLib function
    allocate(character(len=len(tmp_str))  :: actpath)
    call convert_c_string(g_get_current_dir(), actpath)
    actpath = trim(actpath) // dir_sep

    ! find the UncertRadio prefix path from cl argument
    call get_command_argument(0, tmp_str)
	! convert to utf-8 if the local encoding is different
    tmp_str = fltu(tmp_str, error_str_conv)
    if (error_str_conv > 0) write(*,*) 'Warning, could not convert programm call string to utf-8'

    prefix_path = ''
    if (len_trim(tmp_str) > 0) then
        i1 = index(tmp_str, 'bin', back=.true.)
        if (i1 > 0) then
            prefix_path = tmp_str(1:i1-1)
            if (g_path_is_absolute(prefix_path) == 0) then
                prefix_path = actpath // prefix_path(3:)
            end if
        else
            i1 = index(actpath, 'bin', back=.true.)
            prefix_path = actpath(1:i1-1)
        end if
    else
        write(*,*) "CRITICAL ERROR: could not find UR binary"
        stop
    end if

    ! set data dir
    data_path = prefix_path // 'share' // dir_sep // 'UncertRadio' // dir_sep

    ! check if the user config file exists
    ! get the user config directory using the GLib function
    call convert_c_string(g_get_user_config_dir(), tmp_str)
    user_cfg_path = trim(tmp_str) // dir_sep // "UncertRadio" // dir_sep

    inquire(file=flfu(trim(user_cfg_path // UR2_CFG_FILE)), exist=exist)
    userfile = ''
    if ( .not. exist) then
        ! Ensure the target directory exists (already done by mkdir_if_missing, but safe)
        call mkdir_if_missing(user_cfg_path)

        open(newunit=nio_src, file=flfu(trim(data_path // UR2_CFG_FILE)), status='old', &
             action='read', iostat=iostat)
        nl = 0
        if (iostat == 0) then
            do
                read(nio_src, '(A)', iostat=iostat) tmp_str
                if (iostat /= 0) exit
                nl = nl + 1
                if (nl > size(cfg_lines)) then
                    iostat = 1
                    exit
                end if
                cfg_lines(nl) = trim(tmp_str)
            end do
            close(nio_src)
        end if
        if (iostat < 0 .and. nl > 0) then
            open(newunit=nio, file=flfu(trim(user_cfg_path // UR2_CFG_FILE)), status='new', &
                 iostat=iostat)
            if (iostat == 0) then
                do i = 1, nl
                    write(nio, '(A)', iostat=iostat) trim(cfg_lines(i))
                    if (iostat /= 0) exit
                end do
                if (iostat == 0) then
                    close(nio)
                    userfile = "Created missing config file from template: " &
                             // trim(user_cfg_path // UR2_CFG_FILE)
                else
                    close(nio, status='delete')
                end if
            end if
        end if
        if (len_trim(userfile) == 0) then
            write(*,*) "ERROR: Could not create the user config file from the template:"
            write(*,*) trim(data_path // UR2_CFG_FILE)
            stop
        end if
    end if

    ! set read/write log path
    ! check the UR config file:
    call read_config('log_path', log_path, user_cfg_path // UR2_CFG_FILE)
    if (log_path == 'current') then
        log_path = actpath // 'logs' // dir_sep

    else if (len_trim(log_path) == 0) then
        ! if the log path is not set in the config file,
        ! get the user state directory using the GLib function
        call convert_c_string(g_get_user_state_dir(), tmp_str)
        log_path = trim(tmp_str) // dir_sep // 'UncertRadio' // dir_sep // 'logs' // dir_sep

    end if
    if (log_path(len_trim(log_path):len_trim(log_path)) /= dir_sep) log_path = log_path // dir_sep
    call mkdir_if_missing(log_path, dir_ok)
    if (.not. dir_ok) then
        write(*,*) "ERROR: cannot create the log directory: " // trim(log_path)
        stop
    end if

    ! set read/write results path
    ! if the results path is not set in the config file,
    ! get the user share directory using the GLib function
    call read_config('results_path', results_path, user_cfg_path // UR2_CFG_FILE)
    if (results_path == 'current') then
        results_path = actpath // 'results' // dir_sep

    else if (len_trim(results_path) == 0) then
        ! if the log path is not set in the config file,
        ! get the user state directory using the GLib function
        call convert_c_string(g_get_user_data_dir(), tmp_str)
        results_path = trim(tmp_str) // dir_sep // 'UncertRadio' // dir_sep // 'results' // dir_sep

    end if
    if (results_path(len_trim(results_path):len_trim(results_path)) /= dir_sep) &
        results_path = results_path // dir_sep
    call mkdir_if_missing(results_path, dir_ok)
    if (.not. dir_ok) then
        write(*,*) "ERROR: cannot create the results directory: " // trim(results_path)
        stop
    end if

    ! from here on we are able to write to logfiles!
    call logger(66, GPL_HEADER, new=.true., stdout=.true.)
    call logger(66, "This program comes with ABSOLUTELY NO WARRANTY;", stdout=.true.)
    call logger(66, "This is free software, and you are welcome to redistribute it", stdout=.true.)
    call logger(66, "under certain conditions; see COPYING" // new_line('A'), stdout=.true.)

    if (wpunix) then
        call logger(66, "Operating System: Linux")
    else
        call logger(66, "Operating System: Windows")
    endif

    ! set the docs path
    docs_path = prefix_path // 'share' // dir_sep // 'doc' // dir_sep // 'UncertRadio' // dir_sep
    example_path = data_path // 'examples' // dir_sep

    ! log all created path
    call logger(66, "log_path = " // log_path)
    call logger(66, "results_path = " // results_path)
    call logger(66, "")
    call logger(66, "prefix_path = " // prefix_path)
    call logger(66, "data_path = " // data_path)
    call logger(66, "docs_path = " // docs_path)
    call logger(66, "example_path = " // example_path)
    call logger(66, "actpath = " // actpath)
    if (len_trim(userfile) > 0) then
        call logger(66, userfile)
    else
        call logger(66, "found user config file: " //  trim(user_cfg_path // UR2_CFG_FILE))
    end if
    call logger(66, "")

    ! initate log and result files
    call logger(30, GPL_HEADER, new=.true.)
    call logger(30, '')
    call logger(63, GPL_HEADER, new=.true.)
    call logger(63, '')

    ! get the UR Version and git hash
#ifdef GITVERSIONTAG
    UR_version_tag = GITVERSIONTAG
    call logger(66, text="Version: "// trim(UR_version_tag))
#endif
#ifdef GITHASH
    UR_git_hash = GITHASH
    call logger(66, "Git Hash: "// trim(UR_git_hash))
#endif
    call logger(66, "")
	! initiate gtk to show show gui error-messages
    call gtk_init()

    NBcurrentPage = 0

    runauto = .false.
    automode = .false.
    progstart_on = .true.

    ifehl = 0

    ! check Glade file:
    inquire(file=flfu(data_path // GLADEORG_FILE), exist=exist)
    call logger(66, "gladefile= " // data_path // GLADEORG_FILE)

    if (.not. exist) then
        call logger(66, "No Glade file found!")
        call quit_uncertradio(4)
    end if

    ! read the config file (UR2_cfg.dat)
    ! tbd: this routine should contain many of the path inits from above
    call Read_CFG()

    call monitor_coordinates()

    if(ifehl == 1) then
        call gtk_main_quit()
        call quit_uncertradio(3)
    end if

    prout_gldsys = .false.

    call cpu_time(start)

    call create_window(UR_widgets, ifehl)

    if(ifehl == 1) then
        call logger(66, "Create window NOT successful!")
        call quit_uncertradio(3)
    end if

    ! Test for an already running instance of UR2; if so, don't start a second one.
    ! and stop UR with errorcode 2
    call check_if_running(log_path // LOCKFILENAME, ur_runs)
    if (ur_runs) then
        call logger(66, "An UR2 instance is already running! A second one is not allowed!")
        tmp_str = T('An UR2 instance is already running! A second one is not allowed!') // c_new_line // &
                  T('If this is an error, please delete the file: ') // c_new_line // &
                    '"' // log_path // LOCKFILENAME // '"'
        ! dialog with an extra button: the user may continue at his own risk,
        ! leaving the (stale) lock file in place; it is removed again on exit
        rmessage(:) = " "
        rmessage(2) = trim(tmp_str)
        dlg = hl_gtk_message_dialog_new(rmessage, GTK_BUTTONS_NONE, &
                                        title=T("Warning")//c_null_char, &
                                        type=GTK_MESSAGE_WARNING, &
                                        parent=idpt('window1'))
        junk = gtk_dialog_add_button(dlg, "_OK"//c_null_char, GTK_RESPONSE_OK)
        risk_btn = gtk_dialog_add_button(dlg, T("Continue at your own risk")//c_null_char, RESP_OWN_RISK)
        ! signal color for the risk button, same mechanism as WDPutLabelColorF
        ! (no CSS): red bold label
        risk_lbl = gtk_bin_get_child(risk_btn)
        call gtk_label_set_markup(risk_lbl, &
             '<span foreground="#c0392b" weight="bold">' // T("Continue at your own risk") // '</span>'//c_null_char)
        call gtk_widget_show_all(dlg)
        resp = gtk_dialog_run(dlg)
        call gtk_widget_destroy(dlg)

        if (resp == RESP_OWN_RISK) then
            call logger(66, "User chose to continue at his own risk, lock file kept: " // log_path // LOCKFILENAME)
        else
            call quit_uncertradio(2)
        end if
    end if

    call get_command_argument(1, tmp_str)
    if (tmp_str == 'run_tests') then
        call run_tests()
        call quit_uncertradio(0)
    end if

    call cpu_time(finish)

    write(log_str, '(A, F0.2, A)') " Create window1 successful!  cpu-time: ", finish - start, " s"
    call logger(66, log_str)

    call gtk_widget_set_visible(idpt('dialog_LoadPro'), False)

    !------------------------------------------------------------
    ! get the number of given command arguments
    ncomargs = command_argument_count()
    allocate(cgetarg(ncomargs))
    call CharModA1(cgetarg, ncomargs)

    if(ncomargs > 0) then

        ! first read all arguments
        do i = 1, ncomargs
            call get_command_argument(i, tmp_str)
            ! convert to utf-8 if the local encoding is different
            cgetarg(i)%s = fltu(tmp_str, error_str_conv)
            if (error_str_conv > 0) call logger(66, "Warning, could not convert command " // &
                                                    "line argument string to utf-8: " // &
                                                    trim(tmp_str) )
            write(log_str, '(*(g0))') 'CmdLine-Argument ',i,' : ', cgetarg(i)%s
            call logger(66, log_str)

        end do

        ! now check the first argument for keywords
        call logger(66, "fname_getarg 1= " // ucase(cgetarg(1)%s) )
        if (ncomargs > 2 .and. any(ucase(cgetarg(1)%s) == ['AUTO   ', 'AUTOSEP', 'BATSER '])) then
            autoreport = .true.
            runauto = .true.
            automode = .true.
            fname_getarg = cgetarg(2)%s
            call StrReplace(fname_getarg, '/', dir_sep, .true., .false.)

            if (ucase(cgetarg(1)%s) == 'BATSER') then
                call StrReplace(cgetarg(3)%s, '/', dir_sep, .true., .false.)
                serial_csvinput = cgetarg(3)%s
                sample_ID = cgetarg(4)%s
                base_project_SE = fname_getarg
            else ! AUTO, AUTOSEP
                sample_ID = cgetarg(3)%s
            end if

            do i = 3, ncomargs
                ! nested if: .and. would not short-circuit the substring
                if (len(cgetarg(i)%s) >= 2) then
                  if (cgetarg(i)%s(1:2) == 'LC') then
                    if (len(cgetarg(i)%s) == 7) then
                        Excel_langg = cgetarg(i)%s(4:5)

                        Excel_sDecimalPoint = cgetarg(i)%s(6:6)
                        Excel_sListSeparator = cgetarg(i)%s(7:7)
                    else
                        ifehl = 1
                        call logger(66, "The command string argument  " // cgetarg(i)%s // &
                                        " is incomplete!")
                        call quit_uncertradio(3)
                    end if
                  end if
                end if
            end do

            if(automode .and. len_trim(Excel_langg) == 2) then
                sDecimalPoint = Excel_sDecimalPoint
                sListSeparator = Excel_sListSeparator
                call logger(66, 'UR2 called from Excel:  language=' // Excel_langg // &
                                '  sDecimalPoint=' // sDecimalPoint // &
                                '  sListSeparator=' // sListSeparator )
            end if

        else if (ncomargs == 1) then
            ! project to open given as first argument
            fname_getarg = cgetarg(1)%s

            ! check if the given project name indicates a correct project file
            if(index(fname_getarg,'.txp') == 0 .and. index(fname_getarg,'.csv') == 0) then

                message = T('The file is not a project file!')
                title = T("Open project")

                call messageshow(message=message, &
                                 button_set=gtk_buttons_ok, &
                                 title=title, &
                                 resp=resp, &
                                 mtype=gtk_message_warning)
                fname = ''
                fname_getarg = ''
            else
                fname = trim(fname_getarg)
                call logger(66, 'iosargument: ' // trim(fname_getarg))
                ifehl= 0
                call processloadpro_new(0, 1)       ! start calculations with the first output quantity
                call wdnotebooksetcurrpage('notebook1', 5)
                nbcurrentpage = 5
            end if
        end if
    end if

    !---------------------------------------------------------------------------------
    if ( .not. runauto) call show_window(UR_widgets)
    call cpu_time(finish)
    !---------------------------------------------------------------------------------

    if(monitorUR > 0) then
        ! don't use this setting for monitor 0 !
        ! mposx = scrwidth_min + int(real(scrwidth_max - scrwidth_min,rn)*0.05_rn)
        mposx = scrwidth_min + int(real(scrwidth_max - scrwidth_min,rn)*0.10_rn)

        mposy = scrheight_min + 50
        write(log_str, '(a,2I5)') '***  Main window: first Show:  upper-left pos: mposx,mposy=',mposx,mposy
        call logger(66, log_str)
        call gtk_window_move(UR_widgets%window1, mposx, mposy)

        monitor_at_point = gdk_screen_get_monitor_at_point(gscreen,mposx+10_c_int,mposy+10_c_int)+1_c_int
        write(log_str, '(a,I5)') '***  Main window: Monitor# at mposx+10,mposy+10= ',monitor_at_point
        call logger(66, log_str)

    end if

    call logger(66, '------------------------------------------------------------------------------')

    ! With simul_ProSetup = .true., it is tested to load that project file given
    ! under fileToSimulate in such a way, as if the user would proceed if he
    ! would set up the project for the first time.
    ! However, the user interaction is not necessary: the equations, e.g., are taken
    ! from the project file and transferred to the corresponding textview. Similarly,
    ! other data read from the project file are transferred to the treeviews. In this
    ! way, the proper functioning of the sequence of buttons is tested, which are
    ! to be "clicked internally" on the way to the final result table.
    !
    ! To start this test, set simul_ProSetup = .true., recompile the program; then start
    ! uncertRadio.exe and load any project file, which means that actually
    ! the file identified by fileToSimulate is loaded.
    !
    ! GK: this test with its example projects was repeated and updated on 21.-22.9.2023.

    simul_ProSetup = .false.
    !simul_ProSetup = .true.       ! set to .true. for testing

    done_simul_ProSetup = .false.
    open_project_parts = .false.

    if(simul_ProSetup) then
        open_project_parts = .true.
        ! fileToSimulate = example_path // 'de' // dir_sep // 'Ac228_binomial_V2_DE.txp'     ! R0 fehlt
        ! fileToSimulate = example_path // 'de' // dir_sep // 'DWD-LSC-3kanal-V2_DE.txp'        ! ok
        ! fileToSimulate = example_path // 'de' // dir_sep // 'DWD-LSC-3kanal-V2_DE.txp'        ! ok
        ! fileToSimulate = example_path // 'en' // dir_sep // 'La140_REMSPEC-4Lines-V3_EN.txp'  ! OK
        fileToSimulate = example_path // 'de' // dir_sep // 'NLWKN_Fe-55_mit_KALFIT_DE.txp'   ! OK
        ! fileToSimulate = example_path // 'en' // dir_sep // 'Mean-theta_EN.txp'               ! OK
        ! fileToSimulate = example_path // 'en' // dir_sep // 'Alpha-IAEA-1401-Kanisch_EN.txp'  ! OK
        ! fileToSimulate = example_path // 'de' // dir_sep // 'BSH_Gesamt-Gamma_var2_DE.txp'      ! OK
        ! fileToSimulate = example_path // 'de' // dir_sep // 'DWD_AB-Gesamt-Aeros-Alpha1_DE.txp'  ! OK
        ! fileToSimulate = example_path // 'de' // dir_sep // 'DWD_sr89_sr90_TDCR_Verfahren_V2_DE.txp' ! OK
        ! fileToSimulate = example_path // 'en' // dir_sep // 'Example_8_with_KALFIT_EN.txp'           ! OK
        ! fileToSimulate = example_path // 'de' // dir_sep // 'Fe-55-mit-LSC-und-Standardaddition_DE.TXP'  ! OK
        ! fileToSimulate = example_path // 'de' // dir_sep // 'Galpha_beta_Rusconi_2006_V2_DE.txp'   ! OK
        ! fileToSimulate = example_path // 'en' // dir_sep // 'ISO-Example-2a_V2_EN.txp'       ! OK
        ! fileToSimulate = example_path // 'de' // dir_sep // 'ISO-Neutronen-Dosis_DE.txp'      ! OK
        ! fileToSimulate = example_path // 'de' // dir_sep // 'Janszen-Sr-89-Sr-90_V2_DE.txp'   ! OK
        ! fileToSimulate = example_path // 'de' // dir_sep // 'Michel-2000-b_DE.txp'            ! OK
        ! fileToSimulate = example_path // 'en' // dir_sep // 'Moreno-Sr90_IAEA-135_V2_EN.txp'  ! OK
        ! fileToSimulate = example_path // 'en' // dir_sep // 'PresetCounts_EN.txp'             ! OK
        ! fileToSimulate = example_path // 'en' // dir_sep // 'Ra226_U235-at-186keV_EN.txp'     ! OK
        ! fileToSimulate = example_path // 'de' // dir_sep // 'Rn-222-Emanation_DE.txp'         ! OK
        ! fileToSimulate = example_path // 'en' // dir_sep // 'sumEval_mean_V2_EN.txp'          ! OK
        ! fileToSimulate = example_path // 'de' // dir_sep // 'Tritium_4Bubbler_used_1-3_DE.txp'  ! OK
        ! fileToSimulate = example_path // 'de' // dir_sep // 'J-ALUFT-Sr89-Sr-90_V2_DE.txp'      ! OK
    else
        done_simul_ProSetup = .true.
    end if

    write(log_str, '(*(g0))') 'Main:  after show_window:   MonitorUR=',int(MonitorUR,2)
    call logger(66, log_str)

    batest_on = .false.
    if(NBcurrentPage == 0) NBcurrentPage = 1
    winPL_shown = .false.

    bat_serial = .false.
    bat_mc = .false.
    call gtk_widget_set_sensitive(idpt('SerialEval'), 1_c_int)

    !-----------------------------------------------------------

    if(runauto) then
        call pending_events()
        call AutoReportWrite()
    elseif(runbatser) then
        call pending_events()
        bat_serial = .true.
        kfrom_se = 1
        kto_se = 1000
        call Batch_proc()
    else
        item_setintern = .false.
        call gtk_main()
    end if

    !-----------------------------------------------------------
    ! stop UncertRadio correctly
    call quit_uncertradio(0)

contains

    subroutine mkdir_if_missing(dir, ok)
        implicit none
        character(*), intent(in)           :: dir
        logical, intent(out), optional     :: ok
        integer :: rc
        rc = g_mkdir_with_parents(trim(dir)//c_null_char, int(o'0755', c_int))
        if (rc/=0) then
           write(*,*) 'warning: cannot create directory ',trim(dir)
        end if
        if (present(ok)) ok = (rc == 0)
    end subroutine mkdir_if_missing

end program UncertRadio

!------------------------------------------------------------------------------!
subroutine quit_uncertradio(error_code)
    use, intrinsic :: iso_c_binding, only : c_null_char

    use ur_general_globals,       only: log_path, runauto
    use UR_params,                only: LOCKFILENAME

    use UR_Gleich_globals,        only: ifehl

    use file_io,                  only: logger, write_text_file, close_all_files
    use chf,                      only: flfu

    implicit none
    integer, intent(in)           :: error_code
    logical                       :: exists
    character(len=512)            :: log_str
    integer                       :: stat, nio

    ! possible error_codes are:
    ! 0: everything is fine
    ! 1: not specified atm
    ! 2: UR is already running
    ! 3: ifehl == 1
    ! 4: there is an error with the glade file

    ! Remove the lock file if specified
    if (error_code /= 2) then
        inquire(file=flfu(log_path // LOCKFILENAME), exist=exists)
        if (exists) then
            ! The lock file exists, so remove it
            open(file=flfu(log_path // LOCKFILENAME), newunit=nio, iostat=stat)
            if (stat == 0) close(nio, status='delete', iostat=stat)
        endif
    endif
    if (error_code > 0) then
        write(*,*) 'Warning: Stopping UR with errorcode: ', error_code
        write(log_str, '(*(g0))') 'Warning: Stopping UR with errorcode: ', error_code
        call logger(66, log_str)
    end if

    ! Write log messages and perform necessary cleanup
    write(log_str, '(*(g0))') 'runauto=', runauto, ' ifehl=', ifehl
    call logger(66, log_str)
    write(log_str, '(A, I0)') ' UR2 terminated with errorcode: ', error_code
    call logger(66, log_str)
    call close_all_files()
    ! Terminate the program showing the error_code
    stop error_code

end subroutine quit_uncertradio


!------------------------------------------------------------------------------!
subroutine check_if_running(lock_file, ur_runs)

    ! checks if another UR instance is already running to prevent from
    ! running two instances of UR; returns ur_runs = false if not running
    ! and .true. otherwise
    !
    ! This example has been completely rewritten and greatly simplified.
    ! It now uses a lock file system. It must be ensured that the lock file
    ! is also deleted again.
    ! This is particularly problematic in the event of crashes, but can also
    ! be used to better identify code errors.
    !
    ! Copyright (C) 2018-2026  Günter Kanisch, Florian Ober

    use chf, only: flfu
    implicit none

    character(len=*), intent(in)   :: lock_file
    integer                        :: nio, iostat
    logical, intent(out)           :: ur_runs

    ! Attempt to open the lock file for exclusive access
    open(newunit=nio, &
         file=flfu(lock_file), &
         status='new', &
         action='write', &
         iostat=iostat)

    if (iostat == 0) then
        ur_runs = .false.
        close(nio)
    else
        ! maybe we need to create more condition which removes the
        ! file e.g. after a certain time?
        ur_runs = .true.
    endif

end subroutine check_if_running


!------------------------------------------------------------------------------!
subroutine monitor_coordinates()

    ! finds the number of monitors combined within a screen;
    ! it then estimates the coordinates (height, width) of the monitor(s)
    !
    ! calls FindMonitorRect
    !
    ! See chapter 1.3 "Using several monitors" of the UncertRadio CHM Help
    ! file for more details.

    !   Copyright (C) 2020-2023  Günter Kanisch

    use, intrinsic :: iso_c_binding, only:  c_int, &
                                            c_ptr, &
                                            c_loc, &
                                            c_f_pointer, &
                                            c_associated, &
                                            c_char, &
                                            c_size_t, &
                                            c_null_ptr

    use gdk,  only: gdk_display_get_default, &
                    gdk_display_get_default_screen, &
                    gdk_screen_get_n_monitors, &
                    gdk_screen_get_primary_monitor, &
                    gdk_display_get_monitor, &
                    gdk_monitor_get_workarea, &
                    gdk_monitor_get_geometry

    use UR_gtk_globals, only: monitorUR, &
                                scrwidth_min, &
                                scrwidth_max, &
                                scrheight_min, &
                                scrheight_max, &
                                gscreen

    use Top,              only: idpt
    use UR_Gleich_globals,        only: ifehl

    use file_io,          only: logger

    implicit none

    type :: GdkRectangle
        integer(c_int)   :: x       ! the x coordinate of the left edge of the rectangle.
        integer(c_int)   :: y       ! the y coordinate of the top of the rectangle.
        integer(c_int)   :: width   ! the width of the rectangle.
        integer(c_int)   :: height  ! the height of the rectangle.
    end type GdkRectangle

    integer :: monisel, nprim, tmon, tmonx

    integer(c_int)              :: nmonit, atmonx
    type(GdkRectangle),pointer  :: URgdkRect
    type(c_ptr), target         :: cgdkrect
    type(c_ptr)                 :: monitor, display
    logical                     :: m0out
    character(len=512)          :: log_str
    integer, allocatable        :: widthmin(:), &
                                widthmax(:), &
                                heightmin(:), &
                                heightmax(:)

    ! GDK: a single GdkScreen combines several physical monitors.

    ifehl = 0
    allocate(URgdkRect)
    display = c_null_ptr
    gscreen = c_null_ptr
    display = gdk_display_get_default()
    gscreen = gdk_display_get_default_screen(display)

    nmonit = max(0_c_int, gdk_screen_get_n_monitors(gscreen))
    tmonx = nmonit
    write(log_str, '(a,i0,a,i0)') 'number of monitors:',int(tmonx,2),'   nmonit=',nmonit
    call logger(66, log_str)
    allocate(widthmin(nmonit), widthmax(nmonit), heightmin(nmonit), heightmax(nmonit))
    widthmin(:) = 0
    widthmax(:) = 0
    heightmin(:) = 0
    heightmax(:) = 0

    monitor = c_null_ptr
    monitor = gdk_display_get_monitor(display, nmonit)

    ! Note: monitorx or monitor should be created only once; for further creations of the
    ! C-pointer monitorx with the GDK function, it must first be reset by monitorx = c_null_ptr;
    ! if not, GDK-critical warnings appear.

    m0out = .false.
    do tmon=1,tmonx
        if(tmon == 1)  then
            write(log_str, '(a)') '***  Monitors:'
            call logger(66, log_str)
        end if
        call gdk_monitor_get_geometry(gdk_display_get_monitor(display,tmon - 1_c_int), c_loc(cGdkRect))        !
        call c_f_pointer(c_loc(cGdkRect), URGdkRect)

        if(m0out) then
            write(0,'(a,i2,a,4I6)') 'tmon=',tmon,'  URGdkRect=',URGdkRect%x,URGdkRect%y, &
                                    URGdkRect%width,URGdkRect%height
            write(log_str, '(a,i2,a,4I6)') 'tmon=',tmon,'  URGdkRect=',URGdkRect%x,URGdkRect%y, &
                                            URGdkRect%width,URGdkRect%height
            call logger(66, log_str)
        endif

        widthmin(tmon) = URGdkRect%x
        heightmin(tmon) = URGdkRect%y
        widthmax(tmon) = URGdkRect%x + URGdkRect%width
        heightmax(tmon) = URGdkRect%y + URGdkRect%height

    end do
    write(log_str, '(A,i0)') '***  Monitor number selected as given in UR2_cfg.dat: ', monitorUR
    call logger(66, log_str)
    nprim = gdk_screen_get_primary_monitor(gscreen)+0_c_int
    monisel = 1

    atmonx = max(0_c_int, monitorUR - 0_c_int)
    tmon = atmonx + 0_c_int

    scrwidth_min = widthmin(tmon) + 1
    scrwidth_max = widthmax(tmon) - 1
    scrheight_min = heightmin(tmon) + 2
    scrheight_max = heightmax(tmon) - int(0.032 * real(heightmax(tmon)-heightmin(tmon)) + 0.4999)

    write(log_str, '(a,i0,2(a,i0,a,i0))') '***  Selected monitor: ',monitorUR,'; Screen min-max horiz.: ',  &
        scrwidth_min,' - ',scrwidth_max,'  min-max vertical: ',scrheight_min,' - ',scrheight_max
    call logger(66, log_str)

end subroutine monitor_coordinates
