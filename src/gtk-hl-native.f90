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
  ! This module provides high-level wrappers around GtkFileChooserNative,
  ! the native platform file dialogs available since GTK 3.20. The dialog
  ! is delegated to the operating system: on Windows the Win32 dialog is
  ! shown, on other platforms the portal or a regular GTK dialog is used.
  ! The overwrite confirmation and the appending of the active filter's
  ! extension when saving are handled by the platform.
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

  ! Null terminated default strings for optional dialog labels
  character(kind=c_char, len=1), dimension(5), parameter :: SAVE_C = &
       & ['S', 'a', 'v', 'e', c_null_char]
  character(kind=c_char, len=1), dimension(5), parameter :: OPEN_C = &
       & ['O', 'p', 'e', 'n', c_null_char]
  character(kind=c_char, len=1), dimension(7), parameter :: CANCEL_C = &
       & ['C', 'a', 'n', 'c', 'e', 'l', c_null_char]

contains
  !+
  function hl_gtk_save_file_dialog(filename, title, initial_dir, &
       & current_name, filter, filter_name, accept_label, &
       & cancel_label, parent) result(saved)

    ! Native platform "save file" dialog (GtkFileChooserNative). Blocks
    ! until the user answers.
    !
    ! FILENAME: string: intent(inout). Receives the full path chosen by
    ! \t\tthe user when the dialog is accepted, unchanged otherwise.
    ! TITLE: string: optional: A title for the dialog.
    ! INITIAL_DIR: string: optional: The folder initially shown.
    ! CURRENT_NAME: string: optional: The suggested file name. When it has
    ! \t\tno extension, the active filter appends its own extension.
    ! FILTER: array of strings: optional: Pattern filters, e.g. '*.txp'.
    ! FILTER_NAME: array of strings: optional: Display names for FILTER.
    ! ACCEPT_LABEL: string: optional: Label of the accept button.
    ! CANCEL_LABEL: string: optional: Label of the cancel button.
    ! PARENT: c_ptr: optional: The parent window.
    !
    ! SAVED: logical: function result. .true. when the user accepted the
    ! \t\tdialog, .false. on cancel.

    character(len=*), intent(inout) :: filename
    character(kind=c_char), dimension(*), optional, intent(in) :: &
         & title, initial_dir, current_name, accept_label, cancel_label
    character(len=*), dimension(:), intent(in), optional :: filter
    character(len=*), dimension(:), optional, intent(in) :: filter_name
    type(c_ptr), optional :: parent
    logical :: saved

    character(kind=c_char), allocatable, target :: ctitle(:)
    character(kind=c_char), allocatable, target :: caccept(:), ccancel(:)
    character(len=4096) :: fullpath
    type(c_ptr) :: native, gfile, gfilter, cpath, par
    integer(kind=c_int) :: resp, idummy
    integer :: i

    saved = .false.
    par = c_null_ptr
    if (present(parent)) par = parent

    if (present(title)) then
      call copy_c_string(title, ctitle)
    else
      ctitle = SAVE_C
    end if
    if (present(accept_label)) then
      call copy_c_string(accept_label, caccept)
    else
      caccept = SAVE_C
    end if
    if (present(cancel_label)) then
      call copy_c_string(cancel_label, ccancel)
    else
      ccancel = CANCEL_C
    end if

    native = gtk_file_chooser_native_new(ctitle, par, &
         & GTK_FILE_CHOOSER_ACTION_SAVE, caccept, ccancel)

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

    ! Native platform "open file" dialog (GtkFileChooserNative). Blocks
    ! until the user answers.
    !
    ! FILENAME: string: intent(inout). Receives the full path of the
    ! \t\tchosen file when the dialog is accepted, unchanged otherwise.
    ! TITLE: string: optional: A title for the dialog.
    ! INITIAL_DIR: string: optional: The folder initially shown.
    ! FILTER: array of strings: optional: Pattern filters, e.g. '*.txp'.
    ! FILTER_NAME: array of strings: optional: Display names for FILTER.
    ! ACCEPT_LABEL: string: optional: Label of the accept button.
    ! PARENT: c_ptr: optional: The parent window.
    !
    ! CHOSEN: logical: function result. .true. when the user accepted the
    ! \t\tdialog, .false. on cancel.

    character(len=*), intent(inout) :: filename
    character(kind=c_char), dimension(*), optional, intent(in) :: &
         & title, initial_dir, accept_label
    character(len=*), dimension(:), intent(in), optional :: filter
    character(len=*), dimension(:), optional, intent(in) :: filter_name
    type(c_ptr), optional :: parent
    logical :: chosen

    character(kind=c_char), allocatable, target :: ctitle(:), caccept(:)
    character(len=4096) :: fullpath
    type(c_ptr) :: native, gfile, gfilter, cpath, par
    integer(kind=c_int) :: resp, idummy
    integer :: i

    chosen = .false.
    par = c_null_ptr
    if (present(parent)) par = parent

    if (present(title)) then
      call copy_c_string(title, ctitle)
    else
      ctitle = OPEN_C
    end if
    if (present(accept_label)) then
      call copy_c_string(accept_label, caccept)
    else
      caccept = OPEN_C
    end if

    native = gtk_file_chooser_native_new(ctitle, par, &
         & GTK_FILE_CHOOSER_ACTION_OPEN, caccept, CANCEL_C)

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

  !+
  subroutine copy_c_string(text, ctext)

    ! Copies a possibly blank padded C string into an allocatable
    ! null terminated C string buffer.

    character(kind=c_char), dimension(*), intent(in) :: text
    character(kind=c_char), allocatable, target, intent(out) :: ctext(:)

    integer :: n

    n = 0
    do while (n < 4095)
      if (text(n+1) == c_null_char) exit
      n = n + 1
    end do
    allocate(ctext(n+1))
    if (n > 0) ctext(1:n) = text(1:n)
    ctext(n+1) = c_null_char

  end subroutine copy_c_string
  !-

end module gtk_hl_native
