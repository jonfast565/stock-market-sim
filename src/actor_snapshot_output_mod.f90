module actor_snapshot_output_mod
   use, intrinsic :: iso_fortran_env, only: dp => real64, int64
   use actor_manager_mod
   implicit none
   private
   public :: ActorSnapshotWriter

   type :: ActorSnapshotWriter
      integer :: unit = -1
      logical :: is_open = .false.
   contains
      procedure :: open_writer => open_actor_snapshot_writer
      procedure :: record_snapshot => record_actor_snapshot
      procedure :: close_writer => close_actor_snapshot_writer
   end type ActorSnapshotWriter

contains

   subroutine open_actor_snapshot_writer(this, filename)
      class(ActorSnapshotWriter), intent(inout) :: this
      character(len=*), intent(in) :: filename

      if (this%is_open) call this%close_writer()
      open(newunit=this%unit, file=filename, action="write", status="replace")
      write(this%unit,'(A)') "timestamp_ms,actor_id,active,class_id,cash,position"
      this%is_open = .true.
   end subroutine open_actor_snapshot_writer

   subroutine record_actor_snapshot(this, actor_mgr, timestamp_ms, include_inactive)
      class(ActorSnapshotWriter), intent(inout) :: this
      type(ActorManager), intent(in) :: actor_mgr
      integer(int64), intent(in) :: timestamp_ms
      logical, intent(in), optional :: include_inactive
      logical :: write_inactive
      integer :: i

      if (.not. this%is_open) return
      write_inactive = .false.
      if (present(include_inactive)) write_inactive = include_inactive

      do i = 1, actor_mgr%max_count
         if (.not. actor_mgr%active(i) .and. .not. write_inactive) cycle
         write(this%unit,'(I0,"," ,I0,"," ,L1,"," ,I0,"," ,F18.4,"," ,I0)') &
            timestamp_ms, i, actor_mgr%active(i), actor_mgr%class_id(i), actor_mgr%cash(i), actor_mgr%position(i)
      end do
   end subroutine record_actor_snapshot

   subroutine close_actor_snapshot_writer(this)
      class(ActorSnapshotWriter), intent(inout) :: this
      if (this%is_open) then
         close(this%unit)
         this%unit = -1
         this%is_open = .false.
      end if
   end subroutine close_actor_snapshot_writer

end module actor_snapshot_output_mod
