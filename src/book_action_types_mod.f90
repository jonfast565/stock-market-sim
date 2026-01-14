module book_action_types_mod
   use, intrinsic :: iso_fortran_env, only: dp => real64
   implicit none
   private
   public :: BookAction, append_actions, clear_actions

   type :: BookAction
      character(len=8)  :: kind = "add"
      character(len=6)  :: side = ""
      character(len=7)  :: order_type = ""
      integer           :: quantity = 0
      real(dp)          :: price = 0.0_dp
      real(dp)          :: stop_price = 0.0_dp
      integer           :: peak = 0
      real(dp)          :: timestamp = 0.0_dp
      integer           :: order_id = -1
      integer           :: actor_id = -1
   end type BookAction

contains

   subroutine append_actions(dest, src)
      type(BookAction), allocatable, intent(inout) :: dest(:)
      type(BookAction), allocatable, intent(in) :: src(:)
      type(BookAction), allocatable :: tmp(:)
      integer :: n_old, n_new

      if (.not. allocated(src)) return
      n_new = size(src)
      if (n_new == 0) return

      if (.not. allocated(dest)) then
         allocate(dest(n_new))
         dest = src
      else
         n_old = size(dest)
         allocate(tmp(n_old + n_new))
         tmp(1:n_old) = dest
         tmp(n_old+1:n_old+n_new) = src
         call move_alloc(tmp, dest)
      end if
   end subroutine append_actions

   subroutine clear_actions(actions)
      type(BookAction), allocatable, intent(inout) :: actions(:)
      if (allocated(actions)) deallocate(actions)
      allocate(actions(0))
   end subroutine clear_actions

end module book_action_types_mod
