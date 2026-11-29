  !> @file
  !! Define the reference counter and associated methods
  !! @author
  !!    Copyright (C) 2012-2015 BigDFT group
  !!    This file is distributed under the terms of the
  !!    GNU General Public License, see ~/COPYING file
  !!    or http://www.gnu.org/copyleft/gpl.txt .
  !!    For the list of contributors, see ~/AUTHORS
module f_refcnts
  use dictionaries
  implicit none

  private

  !> Reference counter. Can be used to control the pointer
  !! referencing to a derived datatype
  type, public :: f_reference_counter
     !> Counter of references. When nullified or zero, 
     !! the associated object is ready to be destroyed
     integer, pointer :: iref =>null()
     !> Information about the associated object
     type(dictionary), pointer :: info =>null()
  end type f_reference_counter

  integer, save :: ERR_REFERENCE_COUNTERS

  !reference counters
  public :: f_ref_new,f_ref_null,f_unref,f_ref_free,f_ref_associate
  public :: nullify_f_ref,f_ref,f_ref_count,f_associated

  !for internal f_lib usage
  public :: refcnts_errors

contains

 subroutine refcnts_errors()
   implicit none
   call f_err_define(err_name='ERR_REFERENCE_COUNTERS',&
        err_msg='Error in the usage of the reference counter',&
        err_id=ERR_REFERENCE_COUNTERS,&
        err_action='When a reference counter is present each pointer association should be tracked, check for it')
 end subroutine refcnts_errors

 pure function f_associated(f_ref)
   implicit none
   type(f_reference_counter), intent(in) :: f_ref
   logical :: f_associated
   f_associated=associated(f_ref%iref)
 end function f_associated
!!!reference counter objects
  pure function f_ref_null() result(f_ref)
    implicit none
    type(f_reference_counter) :: f_ref
    call nullify_f_ref(f_ref)
  end function f_ref_null
  pure subroutine nullify_f_ref(f_ref)
    implicit none
    type(f_reference_counter), intent(out) :: f_ref
    nullify(f_ref%iref)
    nullify(f_ref%info)
  end subroutine nullify_f_ref

  subroutine dump_ref_cnt(f_ref)
    use yaml_output, only: yaml_dict_dump,yaml_map
    implicit none
    type(f_reference_counter), intent(in) :: f_ref

    call yaml_dict_dump(f_ref%info)
    call yaml_map('References',f_ref%iref)
  end subroutine dump_ref_cnt

  !> Allocate a reference counter
  !! this function should be called whe the associated object starts
  !! to be non-trivial
  function f_ref_new(id,address) result(f_ref)
    use f_precisions, only: f_address
    implicit none
    character(len=*), intent(in) :: id
    integer(f_address), intent(in), optional :: address
    type(f_reference_counter) :: f_ref
    !local variables
    type(dictionary), pointer :: dict

    call nullify_f_ref(f_ref)
    allocate(f_ref%iref)
    call dict_init(f_ref%info)
    dict=>f_ref%info//'Reference counter'
    call set(dict//'Id',id)
    if (present(address)) &
         call set(dict//'Address of referenced object',address)
    f_ref%iref=1
  end function f_ref_new

  !> Release one reference to an object, i.e. decrement its reference counter by one.
  !! An ERR_REFERENCE_COUNTERS error is raised (and the counter is left unchanged)
  !! if the counter is nullified, or if the decrement is not allowed (see @p count).
  !! The counter itself is never freed here: use f_ref_free for that.
  !! Typical usage: call f_unref(obj%rc,count=count), then free the object if count is 0.
  subroutine f_unref(f_ref,count)
    implicit none
    !> Reference counter of the object. It must be associated (not nullified).
    !! On exit, its value is decreased by one.
    type(f_reference_counter), intent(inout) :: f_ref
    !> If present, receives the number of references remaining after the decrement,
    !! so that the caller can free the object when it reaches 0.
    !! In that case, an error is raised only if the counter is already 0.
    !! If absent, an error is raised when the counter is 1 or less, since releasing
    !! the last reference would leave an orphan object that is never freed
    !! (the last reference must be released with f_ref_free instead).
    integer, intent(out), optional :: count

    if (.not. associated(f_ref%iref)) then
       call f_err_throw('Illegal dereference: nullified object',&
            err_id=ERR_REFERENCE_COUNTERS)
    else
       if (f_ref%iref <= 1 .and. .not. present(count) .or. f_ref%iref==0 .and. present(count)) then
          call dump_ref_cnt(f_ref)
          call f_err_throw('Illegal dereference:'//&
               ' object is orphan, it should be have been freed',&
               err_id=ERR_REFERENCE_COUNTERS)
       else
          f_ref%iref=f_ref%iref-1
          if (present(count)) count=f_ref%iref
       end if
    end if

  end subroutine f_unref

  !> Returns the number of reference to an object.
  !! it returns a negative number if the object is nullified
  pure function f_ref_count(f_ref) result(count)
    implicit none
    type(f_reference_counter), intent(in) :: f_ref
    integer :: count

    if (associated(f_ref%iref)) then
       count=f_ref%iref
    else
       count=-1
    end if
  end function f_ref_count

  !> Free and check a reference counter
  !!this should be called when calling the destructor of the
  !!associated object
  subroutine f_ref_free(f_ref)
    implicit none
    type(f_reference_counter), intent(inout) :: f_ref

    if (.not. associated(f_ref%iref)) then
       call f_err_throw('Illegal free of reference counter, nullified object',&
            err_id=ERR_REFERENCE_COUNTERS)
    else
       if (f_ref%iref > 1) then
          call dump_ref_cnt(f_ref)
          call f_err_throw('Illegal free : object is still referenced',&
               err_id=ERR_REFERENCE_COUNTERS)
       else
          deallocate(f_ref%iref)
          call dict_free(f_ref%info)
          f_ref=f_ref_null()
       end if
    end if

  end subroutine f_ref_free

  !> Increase the reference counter of a associated source
  subroutine f_ref(src)
    implicit none
    type(f_reference_counter), intent(inout) :: src
    !check source validity
    if (.not. associated(src%iref)) then
       call f_err_throw('Illegal reference: nullified source',&
            err_id=ERR_REFERENCE_COUNTERS)
    else if (src%iref <= 0) then
       call dump_ref_cnt(src)
       call f_err_throw('Illegal reference: the source'//&
            ' is already dereferenced, it must be destroyed',&
            err_id=ERR_REFERENCE_COUNTERS)
    else
       src%iref=src%iref+1
    end if
  end subroutine f_ref

  !> Make @p dest share the reference counter of @p src, i.e. register
  !! a new reference to the object tracked by @p src.
  !! On exit, @p dest points to the same counter and information dictionary
  !! as @p src, and this shared counter is increased by one.
  !! If @p dest was already associated with another counter, the reference it
  !! held is first released (that counter is decreased by one).
  !! An ERR_REFERENCE_COUNTERS error is raised if @p src is nullified or already
  !! dereferenced (counter <= 0), or if @p dest is the last reference to its
  !! previous object (counter equal to 1), since overwriting it would leave
  !! an orphan object that is never freed (free it with f_ref_free first).
  subroutine f_ref_associate(src,dest)
    use yaml_output, only: yaml_dict_dump
    implicit none
    !> Source reference counter. It must be valid, i.e. associated
    !! and with a counter of at least one. Although declared intent(in),
    !! its (shared) counter is increased by one on exit.
    type(f_reference_counter), intent(in) :: src
    !> Destination reference counter. It should preferably be nullified
    !! (e.g. with f_ref_null). If it is associated, it must not hold the last
    !! reference to its object. On exit, it shares the counter of @p src.
    type(f_reference_counter), intent(inout) :: dest

    !check source validity
    if (.not. associated(src%iref)) then
       call f_err_throw('Illegal association: nullified source',&
            err_id=ERR_REFERENCE_COUNTERS)
    else if (src%iref <= 0) then
       call dump_ref_cnt(src)
       call f_err_throw('Illegal association: the source '//&
            'is already dereferenced, it must be destroyed',&
            err_id=ERR_REFERENCE_COUNTERS)
    end if

    !check destination suitablity
    if (associated(dest%iref)) then
       if (dest%iref == 1) then
          call dump_ref_cnt(dest)
          call f_err_throw('Illegal association: destination '//&
               ' is orphan, it must be destroyed to avoid memory leak',&
               err_id=ERR_REFERENCE_COUNTERS)
       end if
       !otherwise decrement it
       dest%iref=dest%iref-1
    end if

    !then reassociate the pointers
    dest%iref=>src%iref
    dest%info=>src%info

    dest%iref=dest%iref+1

  end subroutine f_ref_associate

  !Not used
!!$  subroutine f_ref_identify(dest,src)
!!$    implicit none
!!$    type(f_reference_counter), intent(out) :: dest
!!$    type(f_reference_counter), intent(in) :: src
!!$    
!!$    !the destination is completely scratched
!!$    call nullify_f_ref(dest)
!!$    call f_ref_associate(src,dest)
!!$  end subroutine f_ref_identify

end module f_refcnts
