! Copyright (C) 2026
! Free Software Foundation, Inc.

! This file is part of the gtk-fortran GTK+ Fortran Interface library.

! This is free software; you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation; either version 3, or (at your option)
! any later version.

! This software is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.

! Under Section 7 of GPL version 3, you are granted additional
! permissions described in the GCC Runtime Library Exception, version
! 3.1, as published by the Free Software Foundation.

! You should have received a copy of the GNU General Public License along with
! this program; see the files LICENSE and LICENSE_EXCEPTION respectively.
! If not, see <http://www.gnu.org/licenses/>.
!
! Contributed by Florian Ober
! Last modification: 2026-12-08

!*\
! gtk_hl_native
module gtk_hl_native
  ! High-level wrappers around GtkFileChooserNative, the native platform
  ! file dialogs (GTK >= 3.20).
  !
  ! ### Routine List
  !
  ! * hl_gtk_save_file_dialog; Native "save file" dialog.
  ! * hl_gtk_open_file_dialog; Native "open file" dialog.

  use, intrinsic :: iso_c_binding, only: c_ptr, c_char, c_int, c_null_ptr, &
       & c_null_char, c_associated
  use gtk_sup,    only: c_f_string
  use gtk,        only: gtk_file_chooser_native_new, gtk_native_dialog_run, &
       & gtk_native_dialog_destroy, gtk_file_chooser_get_file, &
       & gtk_file_chooser_set_current_name, &
       & gtk_file_chooser_set_current_folder, &
       & gtk_file_chooser_add_filter, gtk_file_filter_new, &
       & gtk_file_filter_add_pattern, gtk_file_filter_set_name, &
       & GTK_FILE_CHOOSER_ACTION_SAVE, GTK_FILE_CHOOSER_ACTION_OPEN, &
       & GTK_RESPONSE_ACCEPT
  use g,          only: g_free, g_object_unref, g_file_get_path

  implicit none

contains
  !+
  function hl_gtk_save_file_dialog(filename, title, initial_dir, &
       & current_name, filter, filter_name, filter_ext, accept_label, &
       & cancel_label, parent) result(saved)

    ! FILENAME: string: intent(inout). Receives the full path chosen by
    ! \t\tthe user when the dialog is accepted, unchanged otherwise.
    ! TITLE: string: required. A title for the dialog. All string
    ! \t\targuments are C strings: include C_NULL_CHAR.
    ! INITIAL_DIR: string: optional: The folder initially shown.
    ! CURRENT_NAME: string: optional: The suggested file name.
    ! FILTER: array of strings: optional: Pattern filters, e.g. '*.txp'.
    ! FILTER_NAME: array of strings: optional: Display names for FILTER.
    ! FILTER_EXT: array of strings: optional: extensions matching FILTER,
    ! \t\te.g. '.txp'; the active one is appended to a chosen name
    ! \t\twithout any extension.
    ! ACCEPT_LABEL: string: required: Label of the accept button.
    ! CANCEL_LABEL: string: optional: Label of the cancel button,
    ! \t\tdefaults to "Cancel".
    ! PARENT: c_ptr: optional: The parent window.
    !
    ! SAVED: logical: function result. .true. when the user accepted the
    ! \t\tdialog, .false. on cancel.

    character(len=*), intent(inout) :: filename
    character(kind=c_char), dimension(*), intent(in) :: title, accept_label
    character(kind=c_char), dimension(*), optional, intent(in) :: &
         & initial_dir, current_name, cancel_label
    character(len=*), dimension(:), intent(in), optional :: filter
    character(len=*), dimension(:), optional, intent(in) :: filter_name
    character(len=*), dimension(:), optional, intent(in) :: filter_ext
    type(c_ptr), optional :: parent
    logical :: saved

    character(len=4096) :: fullpath
    type(c_ptr) :: native, gfile, gfilter, cpath, par, gsel
    integer(kind=c_int) :: resp, idummy
    integer :: i, idx, nfl, ib
    logical :: has_ext
    type(c_ptr), allocatable :: gfilters(:)

    interface
      function gtk_file_chooser_get_filter(chooser) result(filter) bind(c)
        import :: c_ptr
        type(c_ptr) :: filter
        type(c_ptr), value :: chooser
      end function gtk_file_chooser_get_filter
    end interface

    saved = .false.
    par = c_null_ptr
    if (present(parent)) par = parent

    if (present(cancel_label)) then
      native = gtk_file_chooser_native_new(title, par, &
           & GTK_FILE_CHOOSER_ACTION_SAVE, accept_label, cancel_label)
    else
      native = gtk_file_chooser_native_new(title, par, &
           & GTK_FILE_CHOOSER_ACTION_SAVE, accept_label, &
           & "Cancel"//c_null_char)
    end if

    if (present(filter)) then
      allocate( gfilters(size(filter)) )
      do i = 1, size(filter)
        gfilter = gtk_file_filter_new()
        call gtk_file_filter_add_pattern(gfilter, &
             & trim(filter(i))//c_null_char)
        if (present(filter_name)) then
          if (i <= size(filter_name)) then
            call gtk_file_filter_set_name(gfilter, &
                 & trim(filter_name(i))//c_null_char)
          end if
        end if
        call gtk_file_chooser_add_filter(native, gfilter)
        gfilters(i) = gfilter
      end do
    end if

    if (present(initial_dir)) then
      idummy = gtk_file_chooser_set_current_folder(native, initial_dir)
    end if
    if (present(current_name)) then
      call gtk_file_chooser_set_current_name(native, current_name)
    end if

    resp = gtk_native_dialog_run(native)

    if (resp == GTK_RESPONSE_ACCEPT) then
      gfile = gtk_file_chooser_get_file(native)
      if (c_associated(gfile)) then
        cpath = g_file_get_path(gfile)
        if (c_associated(cpath)) then
          call c_f_string(cpath, fullpath)
          call g_free(cpath)
          filename = trim(fullpath)
          saved = .true.
          ! Append the active filter's extension if the name has none
          ! of the FILTER_EXT ones.
          if (present(filter_ext)) then
            gsel = gtk_file_chooser_get_filter(native)
            idx = 0
            if (allocated(gfilters)) then
              do i = 1, size(gfilters)
                if (c_associated(gfilters(i), gsel)) idx = i
              end do
            end if
            nfl = len_trim(filename)
            ib = max(index(filename(1:nfl), '/', back=.true.), &
                     & index(filename(1:nfl), '\', back=.true.))
            has_ext = index(filename(ib+1:nfl), '.', back=.true.) > 0
            if (.not. has_ext) then
              if (idx > 0 .and. idx <= size(filter_ext)) then
                filename(nfl+1:) = ' '
                write(filename(nfl+1:nfl+len(trim(filter_ext(idx)))), '(A)') &
                     & trim(filter_ext(idx))
              end if
            end if
          end if
        end if
        call g_object_unref(gfile)
      end if
    end if

    call gtk_native_dialog_destroy(native)

  end function hl_gtk_save_file_dialog
  !-

  !+
  function hl_gtk_open_file_dialog(filename, title, initial_dir, &
       & filter, filter_name, accept_label, parent) result(chosen)

    ! FILENAME: string: intent(inout). Receives the full path of the
    ! \t\tchosen file when the dialog is accepted, unchanged otherwise.
    ! TITLE: string: required. A title for the dialog. All string
    ! \t\targuments are C strings: include C_NULL_CHAR.
    ! INITIAL_DIR: string: optional: The folder initially shown.
    ! FILTER: array of strings: optional: Pattern filters, e.g. '*.txp'.
    ! FILTER_NAME: array of strings: optional: Display names for FILTER.
    ! ACCEPT_LABEL: string: required: Label of the accept button.
    ! PARENT: c_ptr: optional: The parent window.
    !
    ! CHOSEN: logical: function result. .true. when the user accepted the
    ! \t\tdialog, .false. on cancel.

    character(len=*), intent(inout) :: filename
    character(kind=c_char), dimension(*), intent(in) :: title, accept_label
    character(kind=c_char), dimension(*), optional, intent(in) :: initial_dir
    character(len=*), dimension(:), intent(in), optional :: filter
    character(len=*), dimension(:), optional, intent(in) :: filter_name
    type(c_ptr), optional :: parent
    logical :: chosen

    character(len=4096) :: fullpath
    type(c_ptr) :: native, gfile, gfilter, cpath, par
    integer(kind=c_int) :: resp, idummy
    integer :: i

    chosen = .false.
    par = c_null_ptr
    if (present(parent)) par = parent

    native = gtk_file_chooser_native_new(title, par, &
         & GTK_FILE_CHOOSER_ACTION_OPEN, accept_label, &
         & "Cancel"//c_null_char)

    if (present(filter)) then
      do i = 1, size(filter)
        gfilter = gtk_file_filter_new()
        call gtk_file_filter_add_pattern(gfilter, &
             & trim(filter(i))//c_null_char)
        if (present(filter_name)) then
          if (i <= size(filter_name)) then
            call gtk_file_filter_set_name(gfilter, &
                 & trim(filter_name(i))//c_null_char)
          end if
        end if
        call gtk_file_chooser_add_filter(native, gfilter)
      end do
    end if

    if (present(initial_dir)) then
      idummy = gtk_file_chooser_set_current_folder(native, initial_dir)
    end if

    resp = gtk_native_dialog_run(native)

    if (resp == GTK_RESPONSE_ACCEPT) then
      gfile = gtk_file_chooser_get_file(native)
      if (c_associated(gfile)) then
        cpath = g_file_get_path(gfile)
        if (c_associated(cpath)) then
          call c_f_string(cpath, fullpath)
          call g_free(cpath)
          filename = trim(fullpath)
          chosen = .true.
        end if
        call g_object_unref(gfile)
      end if
    end if

    call gtk_native_dialog_destroy(native)

  end function hl_gtk_open_file_dialog
  !-

end module gtk_hl_native
