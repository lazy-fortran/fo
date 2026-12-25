module fo_generation_manifest
    !! Compact, versioned Gremlin generation manifests over the shared Fx blob store.
    use, intrinsic :: iso_c_binding, only: c_char, c_int, c_long_long, &
        c_null_char
    use, intrinsic :: iso_fortran_env, only: int64
    use fx_immutable_store, only: immutable_store_t, immutable_lease_t, &
        immutable_tree_entry_t, IMMUTABLE_BLOB, &
        immutable_store_init, &
        immutable_store_hash_file, immutable_store_publication_lease_acquire, &
        immutable_store_blob_path, &
        immutable_store_root_set, immutable_store_reason_release, &
        immutable_store_lease_release, &
        immutable_store_materialize_blob, &
        IMMUTABLE_MATERIALIZE_COPY, immutable_store_verify_blob, IMMUTABLE_OK
    use fx_immutable_batch, only: immutable_batch_t, immutable_batch_begin, &
        immutable_batch_put_fd, immutable_batch_put_file, immutable_batch_commit, &
        immutable_batch_end
    use fx_immutable_tree, only: immutable_store_put_tree
    use fx_immutable_manifest, only: immutable_entries_canonical, &
        immutable_manifest_serialize
    use fortstd_hash, only: sha256_string
    use fo_cache, only: HASH_LEN, cache_digest
    use fo_input_inventory, only: input_inventory_t, input_root_t, &
        input_entry_t, input_declaration_t, INPUT_FILE, INPUT_DIRECTORY, &
        INPUT_SYMLINK, input_inventory_revalidate, hex_value, &
        safe_relative_path
    use fo_stat_memo, only: memo_hash_file
    use fo_process, only: process_detect_nproc
    use fo_fs, only: fs_make_dir
    use fo_util, only: make_tmpfile, delete_tmpfile, int_text
    use fo_reserve, only: reserve
    implicit none
    private

    integer, parameter :: PATH_LEN = 4096
    integer, parameter :: MANIFEST_VERSION = 2
    integer, parameter :: COPY_SOURCE_CHANGED = 1
    character(len=*), parameter :: HEADER = 'fo-generation-manifest'

    type :: materialized_entry_t
        character(len=:), allocatable :: path
        integer :: entry = 0
    end type materialized_entry_t

    type :: blob_copy_t
        character(len=:), allocatable :: source, destination
        integer(c_long_long) :: key(5)
        integer(c_int) :: mode, cloned, status
    end type blob_copy_t

    type, public :: generation_manifest_metadata_t
        character(len=:), allocatable :: execution_identity
        character(len=:), allocatable :: toolchain
        character(len=:), allocatable :: flags
        character(len=:), allocatable :: environment
        character(len=:), allocatable :: driver_digest
        integer(int64) :: driver_size = 0_int64
        character(len=:), allocatable :: base_commit
        character(len=:), allocatable :: patch_digest
    end type generation_manifest_metadata_t

    public :: generation_manifest_capture, generation_manifest_load
    public :: value_or_empty
    public :: generation_manifest_materialize
    public :: generation_manifest_execution_identity
    public :: generation_manifest_release
    public :: generation_manifest_materialize_stats

    ! Bundle blobs shared by block clone versus byte-copied since the last reset.
    integer, save :: cloned_blobs = 0, copied_blobs = 0

    interface
        integer(c_int) function content_stat(path, mt, ct, sz, dev, ino) &
                bind(C, name='fo_c_stat_change_fingerprint')
            import :: c_char, c_int, c_long_long
            character(kind=c_char), intent(in) :: path(*)
            integer(c_long_long), intent(out) :: mt, ct, sz, dev, ino
        end function content_stat

        integer(c_int) function copy_verified_blob(source, destination, key, &
                mode, cloned) bind(C, name='fo_c_generation_copy_verified_blob')
            import :: c_char, c_int, c_long_long
            character(kind=c_char), intent(in) :: source(*), destination(*)
            integer(c_long_long), intent(in) :: key(5)
            integer(c_int), value :: mode
            integer(c_int), intent(out) :: cloned
        end function copy_verified_blob

        integer(c_int) function fo_c_generation_create_link(path, target, relative) &
                bind(C, name='fo_c_generation_create_link')
            import :: c_char, c_int
            character(kind=c_char), intent(in) :: path(*), target(*), relative(*)
        end function fo_c_generation_create_link

        integer(c_int) function fo_c_generation_open_input(root, relative, &
                expected_device, expected_inode, sdk_headers) &
                bind(C, name='fo_c_generation_open_input')
            import :: c_char, c_int, c_long_long
            character(kind=c_char), intent(in) :: root(*), relative(*)
            integer(c_long_long), value :: expected_device, expected_inode
            integer(c_int), value :: sdk_headers
        end function fo_c_generation_open_input

        integer(c_int) function fo_c_generation_close_fd(fd) &
                bind(C, name='fo_c_generation_close_fd')
            import :: c_int
            integer(c_int), value :: fd
        end function fo_c_generation_close_fd
    end interface

contains

    subroutine generation_manifest_capture(store_root, root_owner, metadata, &
            inventory, manifest_id, ierr, message)
        character(len=*), intent(in) :: store_root
        character(len=*), intent(in) :: root_owner
        type(generation_manifest_metadata_t), intent(in) :: metadata
        type(input_inventory_t), intent(in) :: inventory
        character(len=HASH_LEN), intent(out) :: manifest_id
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message

        type(immutable_store_t) :: store
        type(immutable_lease_t) :: publication
        type(immutable_batch_t) :: batch
        type(immutable_tree_entry_t), allocatable :: tree_entries(:), &
            canonical_entries(:)
        character(len=HASH_LEN), allocatable :: ids(:)
        character(len=HASH_LEN) :: object_id, tree_id, published_tree_id, &
            root_ids(1)
        character(len=4), allocatable :: kinds(:)
        character(len=4) :: root_kinds(1)
        character(len=:), allocatable :: tree_manifest
        character(len=PATH_LEN) :: manifest_path, source_path
        integer, allocatable :: first_entry(:)
        integer :: status, i, j, n_ids, lease_status, root_index
        logical :: seen
        integer(c_int) :: fd

        manifest_id = ''
        ierr = 1
        message = ''
        if (len_trim(store_root) == 0) then
            message = 'an immutable object store root is required'
            return
        end if
        if (.not. is_hex_digest(trim(root_owner))) then
            message = 'generation root owner is invalid'
            return
        end if
        if (.not. allocated(metadata%execution_identity)) then
            message = 'generation manifest requires an execution identity'
            return
        end if
        if (.not. inventory%valid .or. inventory%root_count <= 0 .or. &
            .not. allocated(inventory%roots) .or. &
            .not. allocated(inventory%entries)) then
            message = 'generation manifest requires a valid canonical inventory'
            return
        end if
        if (.not. allocated(metadata%driver_digest)) then
            message = 'generation manifest requires a pinned driver digest'
            return
        end if
        if (len_trim(metadata%execution_identity) == 0 .or. &
            .not. is_hex_digest(trim(metadata%driver_digest)) .or. &
            .not. is_hex_digest(trim(inventory%digest))) then
            message = 'generation manifest identity or pinned driver digest is invalid'
            return
        end if
        if (metadata%execution_identity /= &
            generation_manifest_execution_identity(metadata, inventory)) then
            message = 'generation manifest execution identity is inconsistent'
            return
        end if
        call immutable_store_init(store, trim(store_root), status)
        if (status /= IMMUTABLE_OK) then
            message = 'cannot initialize immutable generation object store'
            return
        end if
        call make_tmpfile('fo-generation-manifest', manifest_path)
        call write_manifest_file(trim(manifest_path), metadata, inventory, status, &
            message)
        if (status /= 0) then
            call delete_tmpfile(trim(manifest_path))
            return
        end if
        call immutable_store_hash_file(trim(manifest_path), manifest_id, &
            status)
        if (status /= IMMUTABLE_OK) then
            manifest_id = ''
            message = 'cannot hash serialized generation manifest'
            call delete_tmpfile(trim(manifest_path))
            return
        end if

        allocate (ids(inventory%entry_count + 2), &
            kinds(inventory%entry_count + 2), first_entry(inventory%entry_count + 2))
        n_ids = 0
        do i = 1, inventory%entry_count
            if (inventory%entries(i)%kind /= INPUT_FILE) cycle
            object_id = inventory%entries(i)%content_digest
            if (len_trim(object_id) /= HASH_LEN) then
                message = 'canonical file entry has no content digest'
                call delete_tmpfile(trim(manifest_path))
                manifest_id = ''
                return
            end if
            seen = .false.
            do j = 1, n_ids
                if (ids(j) == object_id) seen = .true.
            end do
            if (seen) cycle
            n_ids = n_ids + 1
            ids(n_ids) = object_id
            kinds(n_ids) = 'blob'
            first_entry(n_ids) = i
        end do
        do j = 1, n_ids
            if (ids(j) == manifest_id) then
                message = 'manifest and payload unexpectedly have the same object id'
                call delete_tmpfile(trim(manifest_path))
                manifest_id = ''
                return
            end if
        end do
        n_ids = n_ids + 1
        ids(n_ids) = manifest_id
        kinds(n_ids) = 'blob'
        allocate (tree_entries(n_ids))
        do j = 1, n_ids
            tree_entries(j)%path = ids(j)
            tree_entries(j)%role = 'input'
            tree_entries(j)%object_id = ids(j)
            tree_entries(j)%mode = 420
            tree_entries(j)%kind = IMMUTABLE_BLOB
        end do
        tree_entries(n_ids)%role = 'manifest'
        call immutable_entries_canonical(tree_entries, canonical_entries, status)
        if (status /= IMMUTABLE_OK) then
            message = 'cannot encode canonical generation object tree'
            call delete_tmpfile(trim(manifest_path))
            manifest_id = ''
            return
        end if
        tree_manifest = immutable_manifest_serialize(canonical_entries)
        tree_id = sha256_string(tree_manifest)
        ids(n_ids + 1) = tree_id
        kinds(n_ids + 1) = 'tree'
        call immutable_store_publication_lease_acquire(store, &
            'fo-generation-capture', store%writer_start, &
            'generation-'//trim(metadata%execution_identity), &
            kinds(:n_ids + 1), ids(:n_ids + 1), publication, status)
        if (status /= IMMUTABLE_OK) then
            message = 'cannot protect generation objects during publication'
            call delete_tmpfile(trim(manifest_path))
            manifest_id = ''
            return
        end if

        ! Each distinct input is read once, hashed while it is copied into
        ! batch staging and published behind one durability barrier set; the
        ! tree that references the batch is published only after its commit.
        call immutable_batch_begin(store, batch, status)
        if (status /= IMMUTABLE_OK) message = 'cannot begin generation object batch'
        do j = 1, n_ids - 1
            if (status /= IMMUTABLE_OK) exit
            i = first_entry(j)
            call inventory_source_path(inventory, inventory%entries(i), &
                root_index, source_path, status, message)
            if (status /= 0) exit
            fd = fo_c_generation_open_input( &
                trim(inventory%roots(root_index)%physical_path)//c_null_char, &
                trim(inventory%entries(i)%relative_path)//c_null_char, &
                inventory%roots(root_index)%device, &
                inventory%roots(root_index)%inode, &
                merge(1_c_int, 0_c_int, &
                index(inventory%roots(root_index)%canonical_alias, 'cmake-include:sdk-') == 1))
            if (fd < 0) then
                status = 1
                message = 'descriptor-rooted input capture failed: '// &
                    trim(inventory%entries(i)%root_alias)//':'// &
                    trim(inventory%entries(i)%relative_path)
                exit
            end if
            ! Leased reuse keeps unchanged blob verification keys stable.
            call immutable_batch_put_fd(store, batch, fd, ids(j), status, publication)
            if (fo_c_generation_close_fd(fd) /= 0) status = 1
            if (status /= IMMUTABLE_OK) then
                status = 1
                message = 'input changed while its content blob was captured: '// &
                    trim(inventory%entries(i)%root_alias)//':'// &
                    trim(inventory%entries(i)%relative_path)
                exit
            end if
        end do
        if (status == IMMUTABLE_OK) then
            call immutable_batch_put_file(store, batch, trim(manifest_path), &
                manifest_id, status, publication)
            if (status /= IMMUTABLE_OK) &
                message = 'serialized generation manifest changed during publication'
        end if
        if (status == IMMUTABLE_OK) then
            call immutable_batch_commit(store, batch, status)
            if (status /= IMMUTABLE_OK) &
                message = 'cannot make generation objects durable'
        end if
        if (status == IMMUTABLE_OK) then
            call immutable_store_put_tree(store, canonical_entries, &
                published_tree_id, status, batch)
            if (status /= IMMUTABLE_OK) &
                message = 'cannot publish verified generation object tree'
            if (status == IMMUTABLE_OK .and. published_tree_id /= tree_id) then
                status = 1
                message = 'published generation object tree changed identity'
            end if
        end if
        if (status == IMMUTABLE_OK) then
            if (len(project_source_root(inventory)) == 0) then
                status = 1
                message = 'canonical inventory has no project source root'
            else
                call input_inventory_revalidate(project_source_root(inventory), &
                    inventory%declarations, inventory, status, message)
            end if
        end if
        if (status == IMMUTABLE_OK) then
            root_kinds(1) = 'tree'
            root_ids(1) = tree_id
            call immutable_store_root_set(store, 'fo-generation', &
                trim(root_owner), &
                'generation-'//trim(metadata%execution_identity), &
                root_kinds, root_ids, status)
        end if
        call immutable_batch_end(batch)
        call immutable_store_lease_release(store, publication, lease_status)
        call delete_tmpfile(trim(manifest_path))
        if (status /= IMMUTABLE_OK .or. lease_status /= IMMUTABLE_OK) then
            if (len_trim(message) == 0) &
                message = 'generation manifest publication or root commit failed'
            manifest_id = ''
            return
        end if
        ierr = 0
    end subroutine generation_manifest_capture

    subroutine generation_manifest_release(store_root, generation_id, root_owner, &
            ierr)
        character(len=*), intent(in) :: store_root, generation_id, root_owner
        integer, intent(out) :: ierr
        type(immutable_store_t) :: store

        ierr = 1
        if (.not. is_hex_digest(trim(generation_id)) .or. &
            .not. is_hex_digest(trim(root_owner))) return
        call immutable_store_init(store, trim(store_root), ierr)
        if (ierr /= IMMUTABLE_OK) return
        call immutable_store_reason_release(store, 'fo-generation', &
            trim(root_owner), 'generation-'//trim(generation_id), ierr)
    end subroutine generation_manifest_release

    !! Repository and patch identifiers remain manifest provenance; the input
    !! inventory, toolchain, driver and execution settings define reuse.
    function generation_manifest_execution_identity(metadata, inventory) &
            result(identity)
        type(generation_manifest_metadata_t), intent(in) :: metadata
        type(input_inventory_t), intent(in) :: inventory
        character(len=HASH_LEN) :: identity
        character(len=32) :: driver_size
        character(len=PATH_LEN * 4) :: parts(7)

        write (driver_size, '(i0)') metadata%driver_size
        parts(1) = 'fo-gremlin-execution-v5'
        parts(2) = value_or_empty(metadata%toolchain)
        parts(3) = value_or_empty(metadata%flags)
        parts(4) = value_or_empty(metadata%environment)
        parts(5) = value_or_empty(metadata%driver_digest)
        parts(6) = trim(driver_size)
        parts(7) = inventory%digest
        identity = cache_digest(parts, size(parts))
    end function generation_manifest_execution_identity

    subroutine write_manifest_file(path, metadata, inventory, ierr, message)
        character(len=*), intent(in) :: path
        type(generation_manifest_metadata_t), intent(in) :: metadata
        type(input_inventory_t), intent(in) :: inventory
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message
        integer :: unit, ios, i, j, k, canonical_count, declaration_count
        character(len=32) :: number
        character(len=32) :: driver_size
        character(len=1) :: flag, valid_flag
        character(len=HASH_LEN) :: content_id

        ierr = 1
        message = ''
        if (.not. allocated(inventory%roots) .or. &
            .not. allocated(inventory%entries)) then
            message = 'canonical input inventory has no allocated roots or entries'
            return
        end if
        if (inventory%root_count < 1 .or. &
            inventory%root_count > size(inventory%roots) .or. &
            inventory%entry_count < 0 .or. &
            inventory%entry_count > size(inventory%entries)) then
            message = 'canonical input inventory counts are invalid'
            return
        end if
        declaration_count = 0
        if (allocated(inventory%declarations)) &
            declaration_count = size(inventory%declarations)
        do i = 1, inventory%root_count
            canonical_count = 0
            if (allocated(inventory%roots(i)%aliases)) &
                canonical_count = size(inventory%roots(i)%aliases)
            if (inventory%roots(i)%alias_count < 1 .or. &
                inventory%roots(i)%alias_count > canonical_count) then
                message = 'canonical input root has an invalid alias count'
                return
            end if
            if (len_trim(inventory%roots(i)%canonical_alias) == 0) then
                message = 'canonical input root has no canonical alias'
                return
            end if
            canonical_count = 0
            do j = 1, inventory%roots(i)%alias_count
                if (len_trim(inventory%roots(i)%aliases(j)) == 0 .or. &
                    .not. safe_bundle_path( &
                        trim(inventory%roots(i)%bundle_paths(j)))) then
                    message = 'canonical input root has an invalid alias mapping'
                    return
                end if
                if (trim(inventory%roots(i)%aliases(j)) == &
                    trim(inventory%roots(i)%canonical_alias)) &
                    canonical_count = canonical_count + 1
            end do
            if (canonical_count /= 1) then
                message = 'canonical input root alias is missing or duplicated'
                return
            end if
        end do
        do i = 1, declaration_count
            canonical_count = 0
            do j = 1, inventory%root_count
                do k = 1, inventory%roots(j)%alias_count
                    if (trim(inventory%declarations(i)%root_alias) == &
                            trim(inventory%roots(j)%aliases(k))) &
                        canonical_count = canonical_count + 1
                end do
            end do
            if (canonical_count /= 1 .or. &
                .not. safe_entry_path( &
                    trim(inventory%declarations(i)%relative_path))) then
                message = 'canonical input declaration has an invalid root or path'
                return
            end if
        end do
        open (newunit=unit, file=trim(path), status='replace', action='write', &
            iostat=ios)
        if (ios /= 0) then
            message = 'cannot create temporary generation manifest'
            return
        end if
        write (unit, '(A)', iostat=ios) HEADER//achar(9)//int_text(MANIFEST_VERSION)
        if (ios == 0) then
            write (driver_size, '(i0)') metadata%driver_size
            write (unit, '(A)', iostat=ios) 'M'//achar(9)// &
                hex_encode(value_or_empty(metadata%execution_identity))//achar(9)// &
                hex_encode(value_or_empty(metadata%toolchain))//achar(9)// &
                hex_encode(value_or_empty(metadata%flags))//achar(9)// &
                hex_encode(value_or_empty(metadata%environment))//achar(9)// &
                hex_encode(value_or_empty(metadata%driver_digest))//achar(9)// &
                trim(driver_size)//achar(9)// &
                hex_encode(value_or_empty(metadata%base_commit))//achar(9)// &
                hex_encode(value_or_empty(metadata%patch_digest))
        end if
        if (ios == 0) then
            if (inventory%complete) then
                flag = '1'
            else
                flag = '0'
            end if
            if (inventory%valid) then
                valid_flag = '1'
            else
                valid_flag = '0'
            end if
            write (number, '(i0)') inventory%root_count
            write (unit, '(A)', iostat=ios) 'S'//achar(9)//trim(number)//achar(9)// &
                int_text(inventory%entry_count)//achar(9)// &
                int_text(declaration_count)//achar(9)//valid_flag//achar(9)// &
                flag//achar(9)// &
                hex_encode(trim(inventory%diagnostic))//achar(9)// &
                trim(inventory%digest)
        end if
        if (allocated(inventory%declarations)) then
            do i = 1, declaration_count
                if (ios /= 0) exit
                write (unit, '(A)', iostat=ios) 'D'//achar(9)// &
                    hex_encode( &
                    trim(inventory%declarations(i)%root_alias))//achar(9)// &
                    hex_encode( &
                    trim(inventory%declarations(i)%relative_path))//achar(9)// &
                    hex_encode(trim(inventory%declarations(i)%role))//achar(9)// &
                    int_text(inventory%declarations(i)%expected_kind)//achar(9)// &
                    int_text(inventory%declarations(i)%expected_mode)//achar(9)// &
                    bool_text(inventory%declarations(i)%writable_at_execution)
            end do
        end if
        do i = 1, inventory%root_count
            do j = 1, inventory%roots(i)%alias_count
                if (ios /= 0) exit
                write (unit, '(A)', iostat=ios) 'R'//achar(9)// &
                    int_text(i)//achar(9)// &
                    hex_encode(trim(inventory%roots(i)%aliases(j)))//achar(9)// &
                    hex_encode(trim(inventory%roots(i)%bundle_paths(j)))//achar(9)// &
                    bool_text(trim(inventory%roots(i)%aliases(j)) == &
                    trim(inventory%roots(i)%canonical_alias))
            end do
        end do
        do i = 1, inventory%entry_count
            if (ios /= 0) exit
            content_id = inventory%entries(i)%content_digest
            if (len_trim(content_id) == 0) content_id = '-'
            write (unit, '(A)', iostat=ios) 'E'//achar(9)// &
                hex_encode(trim(inventory%entries(i)%root_alias))//achar(9)// &
                hex_encode(trim(inventory%entries(i)%relative_path))//achar(9)// &
                hex_encode(trim(inventory%entries(i)%role))//achar(9)// &
                int_text(inventory%entries(i)%kind)//achar(9)// &
                int_text(inventory%entries(i)%mode)//achar(9)// &
                bool_text(inventory%entries(i)%writable_at_execution)//achar(9)// &
                hex_encode(trim(inventory%entries(i)%link_target))//achar(9)// &
                trim(content_id)
        end do
        close (unit, iostat=j)
        if (ios /= 0 .or. j /= 0) then
            message = 'failed while writing temporary generation manifest'
            return
        end if
        ierr = 0
    end subroutine write_manifest_file

    function hex_encode(value) result(encoded)
        character(len=*), intent(in) :: value
        character(len=:), allocatable :: encoded
        character(len=16), parameter :: hex = '0123456789abcdef'
        integer :: i, byte

        if (len(value) == 0) then
            encoded = '-'
            return
        end if
        allocate (character(len=2 * len(value)) :: encoded)
        do i = 1, len(value)
            byte = iachar(value(i:i))
            encoded(2 * i - 1:2 * i - 1) = hex(byte / 16 + 1:byte / 16 + 1)
            encoded(2 * i:2 * i) = hex(mod(byte, 16) + 1:mod(byte, 16) + 1)
        end do
    end function hex_encode

    function value_or_empty(value) result(text)
        character(len=:), allocatable, intent(in) :: value
        character(len=:), allocatable :: text

        text = ''
        if (allocated(value)) text = value
    end function value_or_empty

    function bool_text(value) result(text)
        logical, intent(in) :: value
        character(len=1) :: text

        text = '0'
        if (value) text = '1'
    end function bool_text

    subroutine generation_manifest_load(store_root, manifest_id, metadata, &
            inventory, ierr, message)
        character(len=*), intent(in) :: store_root, manifest_id
        type(generation_manifest_metadata_t), intent(out) :: metadata
        type(input_inventory_t), intent(out) :: inventory
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message
        type(immutable_store_t) :: store
        character(len=PATH_LEN) :: temp_path
        character(len=32768) :: line
        character(len=32768) :: fields(10)
        integer :: status, unit, ios, n_fields
        integer :: got_aliases, got_entries, got_declarations
        integer :: declaration_count, root_index, complete, valid, i, j, k
        integer(int64) :: driver_size
        character(len=:), allocatable :: decoded
        logical :: used_clone

        metadata = generation_manifest_metadata_t()
        inventory = input_inventory_t()
        ierr = 1
        message = ''
        if (len_trim(store_root) == 0 .or. len_trim(manifest_id) /= HASH_LEN) then
            message = 'manifest store root or object id is invalid'
            return
        end if
        call immutable_store_init(store, trim(store_root), status)
        if (status /= IMMUTABLE_OK) then
            message = 'cannot initialize immutable generation object store'
            return
        end if
        call make_tmpfile('fo-generation-manifest-read', temp_path)
        call immutable_store_materialize_blob(store, manifest_id, trim(temp_path), &
            384, IMMUTABLE_MATERIALIZE_COPY, used_clone, status)
        if (status /= IMMUTABLE_OK) then
            message = 'cannot read immutable generation manifest blob'
            call delete_tmpfile(trim(temp_path))
            return
        end if
        open (newunit=unit, file=trim(temp_path), status='old', action='read', &
            iostat=ios)
        if (ios /= 0) then
            message = 'cannot open materialized generation manifest'
            call delete_tmpfile(trim(temp_path))
            return
        end if
        read (unit, '(A)', iostat=ios) line
        if (ios /= 0) then
            message = 'generation manifest header is missing'
            close (unit)
            call delete_tmpfile(trim(temp_path))
            return
        end if
        if (trim(line) /= HEADER//achar(9)//int_text(MANIFEST_VERSION)) then
            message = 'unsupported or malformed generation manifest header'
            close (unit)
            call delete_tmpfile(trim(temp_path))
            return
        end if
        read (unit, '(A)', iostat=ios) line
        if (ios /= 0) then
            message = 'generation manifest metadata is missing'
            close (unit)
            call delete_tmpfile(trim(temp_path))
            return
        end if
        call split_fields(trim(line), fields, n_fields)
        if (n_fields /= 9 .or. trim(fields(1)) /= 'M') then
            message = 'generation manifest metadata record is malformed'
            close (unit)
            call delete_tmpfile(trim(temp_path))
            return
        end if
        call hex_decode(trim(fields(2)), metadata%execution_identity, status)
        if (status == 0) call hex_decode(trim(fields(3)), metadata%toolchain, status)
        if (status == 0) call hex_decode(trim(fields(4)), metadata%flags, status)
        if (status == 0) call hex_decode(trim(fields(5)), metadata%environment, status)
        if (status == 0) call hex_decode(trim(fields(6)), &
            metadata%driver_digest, status)
        if (status /= 0) then
            message = 'generation manifest metadata contains invalid text encoding'
            close (unit)
            call delete_tmpfile(trim(temp_path))
            return
        end if
        read (fields(7), *, iostat=ios) driver_size
        if (ios /= 0) then
            message = 'generation manifest driver size is malformed'
            close (unit)
            call delete_tmpfile(trim(temp_path))
            return
        end if
        metadata%driver_size = driver_size
        call hex_decode(trim(fields(8)), metadata%base_commit, status)
        if (status == 0) &
            call hex_decode(trim(fields(9)), metadata%patch_digest, status)
        if (status /= 0 .or. len(metadata%driver_digest) /= HASH_LEN) then
            message = 'generation manifest provenance metadata is malformed'
            close (unit)
            call delete_tmpfile(trim(temp_path))
            return
        end if
        if (.not. is_hex_digest(trim(metadata%driver_digest)) .or. &
            driver_size <= 0_int64) then
            message = 'generation manifest driver identity is malformed'
            close (unit)
            call delete_tmpfile(trim(temp_path))
            return
        end if
        read (unit, '(A)', iostat=ios) line
        if (ios /= 0) then
            message = 'generation manifest inventory header is missing'
            close (unit)
            call delete_tmpfile(trim(temp_path))
            return
        end if
        call split_fields(trim(line), fields, n_fields)
        if (n_fields /= 8 .or. trim(fields(1)) /= 'S') then
            message = 'generation manifest inventory header is malformed'
            close (unit)
            call delete_tmpfile(trim(temp_path))
            return
        end if
        inventory%root_count = 0
        inventory%entry_count = -1
        declaration_count = -1
        valid = -1
        complete = -1
        read (fields(2), *, iostat=ios) inventory%root_count
        if (ios == 0) read (fields(3), *, iostat=ios) inventory%entry_count
        if (ios == 0) read (fields(4), *, iostat=ios) declaration_count
        read (fields(5), *, iostat=status) valid
        if (status == 0) read (fields(6), *, iostat=status) complete
        if (ios /= 0 .or. status /= 0 .or. inventory%root_count < 1 .or. &
            inventory%root_count > 64 .or. inventory%entry_count < 0 .or. &
            declaration_count < 0 .or. &
            (valid /= 0 .and. valid /= 1) .or. &
            (complete /= 0 .and. complete /= 1)) then
            message = 'generation manifest inventory counts are invalid'
            close (unit)
            call delete_tmpfile(trim(temp_path))
            return
        end if
        inventory%valid = valid == 1
        inventory%complete = complete == 1
        call hex_decode(trim(fields(7)), decoded, status)
        if (status /= 0 .or. len_trim(fields(8)) /= HASH_LEN) then
            message = 'generation manifest inventory summary is malformed'
            close (unit)
            call delete_tmpfile(trim(temp_path))
            return
        end if
        inventory%diagnostic = decoded
        inventory%digest = fields(8)(1:HASH_LEN)
        allocate (inventory%roots(inventory%root_count), &
            inventory%entries(inventory%entry_count), &
            inventory%declarations(declaration_count))
        inventory%entry_capacity = inventory%entry_count
        do i = 1, inventory%root_count
            call reserve(inventory%roots(i)%aliases, 0)
            call reserve(inventory%roots(i)%bundle_paths, 0)
            inventory%roots(i)%alias_count = 0
        end do
        got_aliases = 0
        got_entries = 0
        got_declarations = 0
        do
            read (unit, '(A)', iostat=ios) line
            if (ios < 0) exit
            if (ios /= 0) then
                message = 'cannot read generation manifest inventory records'
                exit
            end if
            call split_fields(trim(line), fields, n_fields)
            if (n_fields == 0) then
                message = 'generation manifest contains an empty record'
                exit
            end if
            select case (trim(fields(1)))
            case ('D')
                if (n_fields /= 7 .or. &
                    got_declarations >= declaration_count) then
                    message = 'generation manifest declaration is malformed'
                    exit
                end if
                got_declarations = got_declarations + 1
                call decode_loaded_declaration(fields, &
                    inventory%declarations(got_declarations), status, message)
                if (status /= 0) exit
            case ('R')
                if (n_fields /= 5) then
                    message = 'generation manifest root mapping is malformed'
                    exit
                end if
                read (fields(2), *, iostat=status) root_index
                if (status /= 0 .or. root_index < 1 .or. &
                    root_index > inventory%root_count) then
                    message = 'generation manifest root index is invalid'
                    exit
                end if
                call append_loaded_alias(inventory%roots(root_index), fields(3), &
                    fields(4), fields(5), status, message)
                if (status /= 0) exit
                got_aliases = got_aliases + 1
            case ('E')
                if (n_fields /= 9 .or. got_entries >= inventory%entry_count) then
                    message = 'generation manifest input entry is malformed'
                    exit
                end if
                got_entries = got_entries + 1
                call decode_loaded_entry(fields, inventory%entries(got_entries), &
                    status, message)
                if (status /= 0) exit
            case default
                message = 'generation manifest contains an unknown record'
                exit
            end select
            if (len_trim(message) /= 0) exit
        end do
        close (unit)
        call delete_tmpfile(trim(temp_path))
        if (len_trim(message) /= 0) return
        if (got_entries /= inventory%entry_count .or. got_aliases == 0 .or. &
            got_declarations /= declaration_count) then
            message = 'generation manifest inventory record counts do not match'
            return
        end if
        if (.not. inventory%valid) then
            message = 'generation manifest records an invalid canonical inventory'
            return
        end if
        do i = 1, inventory%root_count
            if (inventory%roots(i)%alias_count == 0 .or. &
                len_trim(inventory%roots(i)%canonical_alias) == 0) then
                message = 'generation manifest omits a canonical root alias'
                return
            end if
            do j = 1, inventory%roots(i)%alias_count
                if (.not. safe_bundle_path( &
                    trim(inventory%roots(i)%bundle_paths(j)))) then
                    message = 'generation manifest has an unsafe bundle mapping'
                    return
                end if
            end do
        end do
        do i = 1, declaration_count
            status = 0
            do j = 1, inventory%root_count
                do k = 1, inventory%roots(j)%alias_count
                    if (trim(inventory%declarations(i)%root_alias) == &
                            trim(inventory%roots(j)%aliases(k))) &
                        status = status + 1
                end do
            end do
            if (status /= 1 .or. .not. safe_entry_path( &
                    trim(inventory%declarations(i)%relative_path))) then
                message = 'generation manifest declaration has an unknown root or path'
                return
            end if
        end do
        call validate_loaded_aliases(inventory, status, message)
        if (status /= 0) return
        if (metadata%execution_identity /= &
            generation_manifest_execution_identity(metadata, inventory)) then
            message = 'generation manifest execution identity does not match inventory'
            return
        end if
        ierr = 0
    end subroutine generation_manifest_load

    subroutine generation_manifest_materialize(store_root, manifest_id, bundle_root, &
            metadata, inventory, ierr, message)
        character(len=*), intent(in) :: store_root, manifest_id, bundle_root
        type(generation_manifest_metadata_t), intent(out) :: metadata
        type(input_inventory_t), intent(out) :: inventory
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message
        type(immutable_store_t) :: store
        character(len=PATH_LEN) :: destination
        integer :: status, i, j, root_index, n_files, task, attempt, mode
        integer, allocatable :: file_entries(:)
        type(blob_copy_t), allocatable :: files(:)
        integer(int64) :: destinations
        type(materialized_entry_t), allocatable :: materialized(:)
        logical :: already_materialized

        ierr = 1
        message = ''
        if (len_trim(bundle_root) == 0) then
            message = 'generation bundle destination is empty'
            return
        end if
        call generation_manifest_load(store_root, manifest_id, metadata, &
            inventory, status, message)
        if (status /= 0) return
        call immutable_store_init(store, trim(store_root), status)
        if (status /= IMMUTABLE_OK) then
            message = 'cannot initialize immutable generation object store'
            return
        end if
        ! Bound the load factor before inserting any logical destination.
        destinations = 0_int64
        do i = 1, inventory%entry_count
            call entry_destination(inventory, inventory%entries(i), &
                trim(bundle_root), destination, root_index, status, message)
            if (status /= 0) return
            destinations = destinations + inventory%roots(root_index)%alias_count
        end do
        if (destinations > int((huge(0) - 1)/2, int64)) then
            message = 'generation destination index exceeds supported size'
            return
        end if
        allocate (materialized(2*int(destinations) + 1))
        allocate (file_entries(int(destinations)), files(int(destinations)))
        n_files = 0
        do i = 1, inventory%root_count
            do j = 1, inventory%roots(i)%alias_count
                if (.not. safe_bundle_path( &
                    trim(inventory%roots(i)%bundle_paths(j)))) then
                    message = 'generation manifest has an escaping bundle root'
                    return
                end if
                call fs_make_dir(join_path(trim(bundle_root), &
                    trim(inventory%roots(i)%bundle_paths(j))))
            end do
        end do
        do i = 1, inventory%entry_count
            call entry_destination(inventory, inventory%entries(i), &
                trim(bundle_root), destination, root_index, status, message)
            if (status /= 0) return
            do j = 1, inventory%roots(root_index)%alias_count
                ! Several logical aliases may share one frozen destination.
                if (any(inventory%roots(root_index)%bundle_paths(1:j - 1) == &
                    inventory%roots(root_index)%bundle_paths(j))) cycle
                destination = join_path( &
                    join_path(trim(bundle_root), &
                    trim(inventory%roots(root_index)%bundle_paths(j))), &
                    trim(inventory%entries(i)%relative_path))
                if (len_trim(destination) >= len(destination)) then
                    message = 'generation materialization path is too long'
                    return
                end if
                already_materialized = .false.
                call duplicate_materialized_entry(inventory, i, &
                    trim(destination), materialized, already_materialized, &
                    status, message)
                if (status /= 0) return
                if (already_materialized) cycle
                select case (inventory%entries(i)%kind)
                case (INPUT_DIRECTORY)
                    call fs_make_dir(trim(destination))
                case (INPUT_FILE)
                    call fs_make_dir(parent_path(trim(destination)))
                    n_files = n_files + 1
                    file_entries(n_files) = i
                    call prepare_blob_copy(store, &
                        inventory%entries(i)%content_digest, trim(destination), &
                        inventory%entries(i)%mode, files(n_files), status)
                    if (status /= 0) then
                        message = 'cannot verify generation input blob: '// &
                            trim(inventory%entries(i)%root_alias)//':'// &
                            trim(inventory%entries(i)%relative_path)
                        return
                    end if
                case (INPUT_SYMLINK)
                    call fs_make_dir(parent_path(trim(destination)))
                    status = int(fo_c_generation_create_link( &
                        trim(destination)//c_null_char, &
                        trim(inventory%entries(i)%link_target)//c_null_char, &
                        trim(inventory%entries(i)%relative_path)//c_null_char))
                    if (status /= 0) then
                        message = 'cannot materialize literal generation symlink: '// &
                            trim(inventory%entries(i)%root_alias)//':'// &
                            trim(inventory%entries(i)%relative_path)
                        return
                    end if
                case default
                    message = 'generation manifest contains an unsupported input kind'
                    return
                end select
            end do
        end do
        ! Prepare strings serially: deferred-length function results race in gfortran.
        !$omp parallel do if (n_files > 1) num_threads(max(1, min(n_files, materialize_jobs()))) &
        !$omp schedule(dynamic)
        do task = 1, n_files
            files(task)%status = copy_verified_blob(files(task)%source, &
                files(task)%destination, files(task)%key, files(task)%mode, &
                files(task)%cloned)
        end do
        !$omp end parallel do
        do task = 1, n_files
            ! Identical publishers can refresh an immutable blob's timestamps.
            do attempt = 1, 3
                if (files(task)%status /= COPY_SOURCE_CHANGED) exit
                i = file_entries(task)
                destination = files(task)%destination(:len(files(task)%destination) - 1)
                mode = int(files(task)%mode)
                call prepare_blob_copy(store, &
                    inventory%entries(i)%content_digest, trim(destination), &
                    mode, files(task), status)
                files(task)%status = -1
                if (status /= IMMUTABLE_OK) exit
                files(task)%status = copy_verified_blob(files(task)%source, &
                    files(task)%destination, files(task)%key, files(task)%mode, &
                    files(task)%cloned)
            end do
            if (files(task)%status /= IMMUTABLE_OK) then
                i = file_entries(task)
                message = 'cannot materialize generation input blob: '// &
                    trim(inventory%entries(i)%root_alias)//':'// &
                    trim(inventory%entries(i)%relative_path)
                return
            end if
            if (files(task)%cloned /= 0) then
                cloned_blobs = cloned_blobs + 1
            else
                copied_blobs = copied_blobs + 1
            end if
        end do
        ierr = 0
    end subroutine generation_manifest_materialize

    integer function materialize_jobs() result(jobs)
        character(len=32) :: value
        integer :: status

        jobs = process_detect_nproc()
        call get_environment_variable('FO_JOBS', value, status=status)
        if (status /= 0 .or. len_trim(value) == 0) return
        read(value, *, iostat=status) jobs
        if (status /= 0 .or. jobs < 1) jobs = process_detect_nproc()
    end function materialize_jobs

    subroutine prepare_blob_copy(store, digest, destination, mode, file, ierr)
        type(immutable_store_t), intent(in) :: store
        character(len=*), intent(in) :: digest, destination
        integer, intent(in) :: mode
        type(blob_copy_t), intent(out) :: file
        integer, intent(out) :: ierr
        character(len=:), allocatable :: source
        character(len=HASH_LEN) :: actual

        ierr = 1
        source = immutable_store_blob_path(store, digest)
        if (content_stat(source//c_null_char, file%key(4), file%key(5), &
            file%key(3), file%key(1), file%key(2)) /= 0) return
        call memo_hash_file(source, actual, ierr)
        if (ierr /= 0) return
        ierr = 1
        if (actual /= digest) return
        ! Native copying checks this complete stat key before and after copying.
        file%source = source//c_null_char
        file%destination = destination//c_null_char
        file%mode = int(mode, c_int)
        file%cloned = 0
        ierr = 0
    end subroutine prepare_blob_copy

    !! Native oracle for warm-generation cost: how many bundle blobs the
    !! materializer shared by clone and how many it had to byte-copy.
    subroutine generation_manifest_materialize_stats(reset, cloned, copied)
        logical, intent(in) :: reset
        integer, intent(out) :: cloned, copied

        cloned = cloned_blobs
        copied = copied_blobs
        if (reset) then
            cloned_blobs = 0
            copied_blobs = 0
        end if
    end subroutine generation_manifest_materialize_stats

    subroutine split_fields(line, fields, count)
        character(len=*), intent(in) :: line
        character(len=*), intent(out) :: fields(:)
        integer, intent(out) :: count
        integer :: start, finish, limit, i

        fields = ''
        count = 0
        limit = len_trim(line)
        start = 1
        do i = 1, limit + 1
            if (i <= limit) then
                if (line(i:i) /= achar(9)) cycle
            end if
            if (count >= size(fields)) return
            finish = i - 1
            count = count + 1
            if (finish >= start) fields(count) = line(start:finish)
            start = i + 1
        end do
    end subroutine split_fields

    subroutine hex_decode(encoded, decoded, ierr)
        character(len=*), intent(in) :: encoded
        character(len=:), allocatable, intent(out) :: decoded
        integer, intent(out) :: ierr
        integer :: i, high, low, value

        ierr = 1
        if (trim(encoded) == '-') then
            allocate (character(len=0) :: decoded)
            ierr = 0
            return
        end if
        if (mod(len_trim(encoded), 2) /= 0) then
            allocate (character(len=0) :: decoded)
            return
        end if
        allocate (character(len=len_trim(encoded) / 2) :: decoded)
        do i = 1, len(decoded)
            high = hex_value(encoded(2 * i - 1:2 * i - 1))
            low = hex_value(encoded(2 * i:2 * i))
            if (high < 0 .or. low < 0) then
                decoded = ''
                return
            end if
            value = high * 16 + low
            decoded(i:i) = achar(value)
        end do
        ierr = 0
    end subroutine hex_decode

    subroutine append_loaded_alias(root, encoded_alias, encoded_path, &
            encoded_canonical, ierr, message)
        type(input_root_t), intent(inout) :: root
        character(len=*), intent(in) :: encoded_alias, encoded_path
        character(len=*), intent(in) :: encoded_canonical
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message
        character(len=:), allocatable :: alias, bundle_path
        integer :: i, canonical, status

        ierr = 1
        message = ''
        canonical = -1
        call hex_decode(trim(encoded_alias), alias, status)
        if (status == 0) call hex_decode(trim(encoded_path), bundle_path, status)
        if (status /= 0 .or. len(alias) == 0 .or. &
            len(alias) > len(root%aliases(1)) .or. &
            len(bundle_path) > len(root%bundle_paths(1)) .or. &
            index(alias, achar(0)) /= 0 .or. &
            .not. safe_bundle_path(bundle_path)) then
            message = 'generation manifest has an invalid logical root mapping'
            return
        end if
        read (encoded_canonical, *, iostat=status) canonical
        if (status /= 0 .or. (canonical /= 0 .and. canonical /= 1)) then
            message = 'generation manifest canonical root marker is invalid'
            return
        end if
        do i = 1, root%alias_count
            if (trim(root%aliases(i)) == alias) then
                message = 'generation manifest repeats a logical root alias'
                return
            end if
        end do
        root%alias_count = root%alias_count + 1
        call reserve(root%aliases, root%alias_count)
        call reserve(root%bundle_paths, root%alias_count)
        root%aliases(root%alias_count) = alias
        root%bundle_paths(root%alias_count) = bundle_path
        if (canonical == 1) then
            if (len_trim(root%canonical_alias) /= 0) then
                message = 'generation manifest repeats the canonical root marker'
                return
            end if
            root%canonical_alias = alias
            root%bundle_path = bundle_path
        end if
        ierr = 0
    end subroutine append_loaded_alias

    subroutine decode_loaded_entry(fields, entry, ierr, message)
        character(len=*), intent(in) :: fields(:)
        type(input_entry_t), intent(out) :: entry
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message
        character(len=:), allocatable :: value
        character(len=PATH_LEN) :: symlink_parts(1)
        integer :: status, logical_value

        ierr = 1
        message = ''
        entry%kind = 0
        entry%mode = -1
        logical_value = -1
        call hex_decode(trim(fields(2)), value, status)
        if (status /= 0 .or. len(value) == 0 .or. &
            len(value) > len(entry%root_alias) .or. &
            index(value, achar(0)) /= 0) goto 900
        entry%root_alias = value
        call hex_decode(trim(fields(3)), value, status)
        if (status /= 0 .or. len(value) > len(entry%relative_path) .or. &
            .not. safe_entry_path(value)) goto 900
        entry%relative_path = value
        call hex_decode(trim(fields(4)), value, status)
        if (status /= 0 .or. len(value) == 0 .or. &
            len(value) > len(entry%role) .or. index(value, achar(0)) /= 0) &
            goto 900
        entry%role = value
        read (fields(5), *, iostat=status) entry%kind
        if (status /= 0) goto 900
        read (fields(6), *, iostat=status) entry%mode
        if (status /= 0 .or. entry%mode < 0 .or. entry%mode > 511) goto 900
        read (fields(7), *, iostat=status) logical_value
        if (status /= 0 .or. (logical_value /= 0 .and. logical_value /= 1)) &
            goto 900
        entry%writable_at_execution = logical_value == 1
        call hex_decode(trim(fields(8)), value, status)
        if (status /= 0 .or. len(value) > len(entry%link_target)) goto 900
        entry%link_target = value
        if (trim(fields(9)) /= '-') then
            if (len_trim(fields(9)) /= HASH_LEN) goto 900
            entry%content_digest = fields(9)(:HASH_LEN)
        end if
        select case (entry%kind)
        case (INPUT_FILE)
            if (.not. is_hex_digest(trim(entry%content_digest))) goto 900
        case (INPUT_DIRECTORY)
            if (trim(fields(9)) /= '-') goto 900
        case (INPUT_SYMLINK)
            if (len_trim(entry%link_target) == 0 .or. &
                len_trim(fields(9)) /= HASH_LEN .or. &
                index(entry%link_target, achar(0)) /= 0 .or. &
                .not. safe_symlink_target(trim(entry%relative_path), &
                trim(entry%link_target))) goto 900
            if (len_trim(entry%link_target) > len(symlink_parts(1)) - &
                len('symlink:')) goto 900
            symlink_parts(1) = 'symlink:'//trim(entry%link_target)
            if (cache_digest(symlink_parts, 1) /= &
                    entry%content_digest) goto 900
        case default
            goto 900
        end select
        ierr = 0
        return
900     message = 'generation manifest contains an invalid input entry'
    end subroutine decode_loaded_entry

    subroutine decode_loaded_declaration(fields, declaration, ierr, message)
        character(len=*), intent(in) :: fields(:)
        type(input_declaration_t), intent(out) :: declaration
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message
        character(len=:), allocatable :: value
        integer :: status, logical_value

        ierr = 1
        message = ''
        declaration%expected_kind = 0
        declaration%expected_mode = -2
        logical_value = -1
        call hex_decode(trim(fields(2)), value, status)
        if (status /= 0 .or. len(value) == 0 .or. &
            len(value) > len(declaration%root_alias) .or. &
            index(value, achar(0)) /= 0) goto 900
        declaration%root_alias = value
        call hex_decode(trim(fields(3)), value, status)
        if (status /= 0 .or. len(value) > len(declaration%relative_path) .or. &
            .not. safe_entry_path(value)) goto 900
        declaration%relative_path = value
        call hex_decode(trim(fields(4)), value, status)
        if (status /= 0 .or. len(value) == 0 .or. &
            len(value) > len(declaration%role) .or. &
            index(value, achar(0)) /= 0) goto 900
        declaration%role = value
        read (fields(5), *, iostat=status) declaration%expected_kind
        if (status /= 0) goto 900
        read (fields(6), *, iostat=status) declaration%expected_mode
        if (status /= 0 .or. declaration%expected_mode < -1 .or. &
            declaration%expected_mode > 511) goto 900
        read (fields(7), *, iostat=status) logical_value
        if (status /= 0 .or. (logical_value /= 0 .and. logical_value /= 1)) &
            goto 900
        if (declaration%expected_kind /= INPUT_FILE .and. &
            declaration%expected_kind /= INPUT_DIRECTORY .and. &
            declaration%expected_kind /= INPUT_SYMLINK) goto 900
        declaration%writable_at_execution = logical_value == 1
        ierr = 0
        return
900     message = 'generation manifest contains an invalid declaration'
    end subroutine decode_loaded_declaration

    subroutine inventory_source_path(inventory, entry, root_index, path, ierr, &
            message)
        type(input_inventory_t), intent(in) :: inventory
        type(input_entry_t), intent(in) :: entry
        integer, intent(out) :: root_index, ierr
        character(len=*), intent(out) :: path, message
        integer :: i, j

        root_index = 0
        ierr = 1
        path = ''
        message = 'input manifest entry names an unknown root alias'
        do i = 1, inventory%root_count
            do j = 1, inventory%roots(i)%alias_count
                if (trim(inventory%roots(i)%aliases(j)) /= &
                    trim(entry%root_alias)) cycle
                root_index = i
                exit
            end do
            if (root_index /= 0) exit
        end do
        if (root_index == 0) return
        if (len_trim(inventory%roots(root_index)%physical_path) == 0 .or. &
            .not. safe_entry_path(trim(entry%relative_path))) then
            message = 'input manifest entry has an invalid source path'
            return
        end if
        path = join_path(trim(inventory%roots(root_index)%physical_path), &
            trim(entry%relative_path))
        if (len_trim(path) >= len(path)) then
            message = 'input manifest source path exceeds the supported length'
            return
        end if
        ierr = 0
        message = ''
    end subroutine inventory_source_path

    subroutine entry_destination(inventory, entry, bundle_root, destination, &
            root_index, ierr, message)
        type(input_inventory_t), intent(in) :: inventory
        type(input_entry_t), intent(in) :: entry
        character(len=*), intent(in) :: bundle_root
        character(len=*), intent(out) :: destination
        integer, intent(out) :: root_index, ierr
        character(len=*), intent(out) :: message
        integer :: i, j
        character(len=PATH_LEN) :: bundle_path

        destination = ''
        root_index = 0
        ierr = 1
        message = 'generation manifest entry names an unknown root alias'
        do i = 1, inventory%root_count
            do j = 1, inventory%roots(i)%alias_count
                if (trim(inventory%roots(i)%aliases(j)) /= &
                    trim(entry%root_alias)) cycle
                root_index = i
                bundle_path = inventory%roots(i)%bundle_paths(j)
                exit
            end do
            if (root_index /= 0) exit
        end do
        if (root_index == 0) return
        if (.not. safe_bundle_path(trim(bundle_path)) .or. &
            .not. safe_entry_path(trim(entry%relative_path))) then
            message = 'generation manifest contains an escaping logical path'
            return
        end if
        destination = join_path(join_path(bundle_root, trim(bundle_path)), &
            trim(entry%relative_path))
        if (len_trim(destination) >= len(destination)) then
            message = 'generation materialization path exceeds the supported length'
            return
        end if
        ierr = 0
        message = ''
    end subroutine entry_destination

    subroutine duplicate_materialized_entry(inventory, current, path, &
            materialized, duplicate, ierr, message)
        type(input_inventory_t), intent(in) :: inventory
        integer, intent(in) :: current
        character(len=*), intent(in) :: path
        type(materialized_entry_t), intent(inout) :: materialized(:)
        logical, intent(out) :: duplicate
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message
        character(len=HASH_LEN) :: digest
        integer :: slot, prior, attempt
        integer(int64) :: hash_index

        duplicate = .false.
        ierr = 0
        message = ''
        digest = sha256_string(path)
        read (digest(:15), '(z15)') hash_index
        slot = 1 + int(modulo(hash_index, int(size(materialized), int64)))
        do attempt = 1, size(materialized)
            prior = materialized(slot)%entry
            if (prior == 0) then
                materialized(slot)%path = path
                materialized(slot)%entry = current
                return
            end if
            if (materialized(slot)%path == path) then
                if (inventory%entries(prior)%kind /= &
                        inventory%entries(current)%kind .or. &
                    inventory%entries(prior)%mode /= &
                        inventory%entries(current)%mode .or. &
                    inventory%entries(prior)%content_digest /= &
                        inventory%entries(current)%content_digest .or. &
                    inventory%entries(prior)%link_target /= &
                        inventory%entries(current)%link_target) then
                    ierr = 1
                    message = 'logical path has conflicting generation input records'
                    return
                end if
                duplicate = .true.
                return
            end if
            slot = 1 + modulo(slot, size(materialized))
        end do
        ierr = 1
        message = 'generation destination index is full'
    end subroutine duplicate_materialized_entry

    subroutine validate_loaded_aliases(inventory, ierr, message)
        type(input_inventory_t), intent(in) :: inventory
        integer, intent(out) :: ierr
        character(len=*), intent(out) :: message
        character(len=PATH_LEN) :: ignored_path
        integer :: i, j, k, l, root_index, status

        ierr = 1
        message = ''
        do i = 1, inventory%root_count
            do j = 1, inventory%roots(i)%alias_count
                do k = i, inventory%root_count
                    do l = 1, inventory%roots(k)%alias_count
                        if (k == i .and. l <= j) cycle
                        if (trim(inventory%roots(i)%aliases(j)) /= &
                            trim(inventory%roots(k)%aliases(l))) cycle
                        message = 'generation manifest repeats a logical root alias'
                        return
                    end do
                end do
            end do
        end do
        do i = 1, inventory%entry_count
            call entry_destination(inventory, inventory%entries(i), '', &
                ignored_path, root_index, status, message)
            if (status /= 0) return
        end do
        do i = 1, size(inventory%declarations)
            root_index = 0
            do j = 1, inventory%root_count
                do k = 1, inventory%roots(j)%alias_count
                    if (trim(inventory%roots(j)%aliases(k)) /= &
                        trim(inventory%declarations(i)%root_alias)) cycle
                    root_index = j
                    exit
                end do
                if (root_index /= 0) exit
            end do
            if (root_index == 0 .or. &
                .not. safe_entry_path( &
                    trim(inventory%declarations(i)%relative_path))) then
                message = 'generation manifest declaration names an invalid root path'
                return
            end if
        end do
        ierr = 0
    end subroutine validate_loaded_aliases

    function join_path(parent, child) result(path)
        character(len=*), intent(in) :: parent, child
        character(len=:), allocatable :: path

        if (len_trim(child) == 0 .or. trim(child) == '.') then
            path = trim(parent)
        else if (len_trim(parent) == 0) then
            path = trim(child)
        else
            path = trim(parent)//'/'//trim(child)
        end if
    end function join_path

    function parent_path(path) result(parent)
        character(len=*), intent(in) :: path
        character(len=:), allocatable :: parent
        integer :: slash

        slash = index(trim(path), '/', back=.true.)
        if (slash <= 0) then
            parent = '.'
        else if (slash == 1) then
            parent = '/'
        else
            parent = path(:slash - 1)
        end if
    end function parent_path

    logical function safe_bundle_path(path)
        character(len=*), intent(in) :: path

        safe_bundle_path = safe_relative_path(path, .true.)
    end function safe_bundle_path

    logical function safe_entry_path(path)
        character(len=*), intent(in) :: path

        safe_entry_path = safe_relative_path(path, .false.)
    end function safe_entry_path

    logical function safe_symlink_target(relative, target)
        character(len=*), intent(in) :: relative, target
        integer :: depth, i, first, last, n

        safe_symlink_target = .false.
        n = len_trim(target)
        if (n == 0) return
        if (target(1:1) == '/' .or. index(target, achar(0)) /= 0) return
        depth = 0
        do i = 1, len_trim(relative)
            if (relative(i:i) == '/') depth = depth + 1
        end do
        first = 1
        do
            last = index(target(first:n), '/')
            if (last == 0) then
                last = n + 1
            else
                last = first + last - 1
            end if
            if (last == first) return
            select case (target(first:last - 1))
            case ('..')
                if (depth == 0) return
                depth = depth - 1
            case ('.')
            case default
                depth = depth + 1
            end select
            if (last > n) exit
            first = last + 1
            if (first > n) return
        end do
        safe_symlink_target = depth > 0
    end function safe_symlink_target

    logical function is_hex_digest(digest)
        character(len=*), intent(in) :: digest
        integer :: i

        is_hex_digest = .false.
        if (len_trim(digest) /= HASH_LEN) return
        do i = 1, HASH_LEN
            if (hex_value(digest(i:i)) < 0) return
        end do
        is_hex_digest = .true.
    end function is_hex_digest

    function project_source_root(inventory) result(path)
        type(input_inventory_t), intent(in) :: inventory
        character(len=:), allocatable :: path
        integer :: i, j

        path = ''
        do i = 1, inventory%root_count
            do j = 1, inventory%roots(i)%alias_count
                if (trim(inventory%roots(i)%aliases(j)) /= 'project') cycle
                path = trim(inventory%roots(i)%physical_path)
                return
            end do
        end do
    end function project_source_root

end module fo_generation_manifest
