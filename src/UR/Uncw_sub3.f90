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
module Usub3
    use UR_types, only: rn

    !     contains
    ! FindMessk
    ! TransToTV2

contains

!#######################################################################

    pure integer function FindMessk(k) result(messk)
        use UR_Linft, only: nchannels, numd
        implicit none
        integer, intent(in) :: k

        messk = (k - 1) / (numd / nchannels) + 1

    end function FindMessk


!#######################################################################

    subroutine TransToTV2()

        ! this routine transfers the values of the arrays to the grid Treeview2.
        !
        !     Copyright (C) 2014-2023  Günter Kanisch

        use UR_Gleich_globals,       only: symbole, symtyp, einheit, ngrs, Messwert,       &
                                           ivtl, SDFormel, SDWert, HBreite, IAR, STDUnc,    &
                                           missingval
        use Rout,               only: WTreeViewPutStrArray,WTreeviewPutComboArray,    &
            WTreeviewPutDoubleCell,WTreeviewPutComboCell,   &
            WTreeviewPutStrCell,WTreeviewGetComboArray
        use UR_gtk_globals,   only: consoleout_gtk
        use UR_params,          only: EPS1MIN

        implicit none

        integer :: i
!----------------------------------------------------------------------------------

        if(consoleout_gtk) write(0,*) '##### PMD: TransToTV2 beginning  ###########################'
        ! write(0,*) 'Usub3_680:   ngrs=',int(ngrs,2),' ubound(Symbole)=',ubound(Symbole,dim=1)
        call WTreeviewPutStrArray('treeview2',2,ngrs,Symbole)
        call WTreeviewPutStrArray('treeview2',3,ngrs,symtyp)
        call WTreeviewPutStrArray('treeview2',4,ngrs,Einheit)
        call WTreeviewPutComboArray('treeview2',6,ngrs,IVTL)
        call WTreeviewPutStrArray('treeview2',7,ngrs,sdformel)
        call WTreeviewPutComboArray('treeview2',10,ngrs,IAR)
        if(consoleout_gtk) write(0,*) 'nach Block 1'

        do i=1,ngrs
            IF(abs(Messwert(i)-missingval) > EPS1MIN) call WTreeviewPutDoubleCell('treeview2',5,i,Messwert(i))
            IF(abs(SDWert(i)-missingval) > EPS1MIN) call WTreeviewPutDoubleCell('treeview2',8,i,SDWert(i))
            IF(abs(HBreite(i)-missingval) > EPS1MIN) call WTreeviewPutDoubleCell('treeview2',9,i,HBreite(i))
            IF(abs(StdUnc(i)-missingval) > EPS1MIN) call WTreeviewPutDoubleCell('treeview2',11,i,StdUnc(i))
        end do
        if(consoleout_gtk) write(0,*) 'nach Loop 1'

        if(consoleout_gtk) write(0,*) '##### PMD: TransToTV2  End  ###########################'

    end subroutine TransToTV2
!#######################################################################


end module Usub3
