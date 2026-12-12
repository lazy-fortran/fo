program fo_main
    use fo_cli_entry, only: cli_entry
    use fx_tiered_store, only: tiered_flush
    implicit none

    ! Self-builds and linked fixtures share the same command entry.
    call cli_entry()
    call tiered_flush()
end program fo_main
