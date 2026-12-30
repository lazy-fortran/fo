program fo_main
    use fo_cli_entry, only: cli_entry
    use fortsched_tiered_store, only: tiered_flush
    use fo_stat_memo, only: memo_save
    implicit none

    ! Self-builds and linked fixtures share the same command entry.
    call cli_entry()
    call memo_save()
    call tiered_flush()
end program fo_main
