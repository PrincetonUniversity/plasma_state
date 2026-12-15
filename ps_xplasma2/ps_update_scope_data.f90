module ps_update_scope_data
  ! Optional restriction of the change detection done by ps_state_memory_update / plasma_state_store.
  ! When ps_update_scope_active is .TRUE., ps_xload_check hashes only the components selected in
  ! ps_update_scope_cclist (same convention as the cclist argument of ps_update_hashcodes); the hash
  ! codes of the other components are left as they were, so those components are treated as
  ! unchanged.  The caller must guarantee that it has not modified any unselected component since
  ! the last full update.  Default (.FALSE.) is the historical behaviour: all components checked.
  implicit none
  logical, save :: ps_update_scope_active = .false.
  integer, save :: ps_update_scope_cclist(64) = 1
end module ps_update_scope_data
