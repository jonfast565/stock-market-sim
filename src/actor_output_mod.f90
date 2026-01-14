module actor_output_mod
   use, intrinsic :: iso_fortran_env, only: dp => real64
   use actor_manager_mod
   implicit none
   private
   public :: output_actor_ledger

contains

   subroutine output_actor_ledger(actor_mgr, filename, include_inactive)
      type(ActorManager), intent(in) :: actor_mgr
      character(len=*), intent(in) :: filename
      logical, intent(in), optional :: include_inactive
      logical :: write_inactive
      integer :: unit, i

      write_inactive = .false.
      if (present(include_inactive)) write_inactive = include_inactive

      open(newunit=unit, file=filename, action="write", status="replace")
      write(unit,'(A)') "actor_id,active,class_id,cash,position"

      do i = 1, actor_mgr%max_count
         if (.not. actor_mgr%active(i) .and. .not. write_inactive) cycle
         write(unit,'(I0,"," ,L1,"," ,I0,"," ,F18.4,"," ,I0)') &
            i, actor_mgr%active(i), actor_mgr%class_id(i), actor_mgr%cash(i), actor_mgr%position(i)
      end do
      close(unit)
   end subroutine output_actor_ledger

end module actor_output_mod
