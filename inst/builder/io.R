##----------------------------------------------------------------------------##
## Reading a serialised Seurat object, whichever way it was written.
##
## `.rds` is base R. `qs` and `qs2` are what people reach for once objects get
## big enough that `saveRDS()` becomes the slow part of the day, so a tool that
## only reads `.rds` asks them to convert first.
##
## Pure: no Shiny. Each reader is optional -- the package is only needed by
## whoever actually has files in that format, and its absence is reported as a
## sentence rather than a missing-function error.
##----------------------------------------------------------------------------##

`%||%` <- function(a, b) if (is.null(a)) b else a

## An incremental MD5 over the bytes a copy loop already holds, or NULL when
## openssl's digest primitives are unavailable (callers then hash the file).
## A `strict` digest that is not 16 raw bytes finishes as NA, so the caller
## hashes the file instead; otherwise it is returned as lower-case text.
.builder_md5_stream <- function(strict = TRUE) {
  if (!requireNamespace("openssl", quietly = TRUE)) {
    return(NULL)
  }
  namespace <- asNamespace("openssl")
  init <- get0("md_init", envir = namespace, mode = "function")
  feed <- get0("md_feed", envir = namespace, mode = "function")
  final <- get0("md_final", envir = namespace, mode = "function")
  if (is.null(init) || is.null(feed) || is.null(final)) {
    return(NULL)
  }
  state <- tryCatch(init("md5"), error = function(error) NULL)
  if (is.null(state)) {
    return(NULL)
  }
  list(
    feed = function(bytes) invisible(feed(state, bytes)),
    final = function() {
      digest <- final(state)
      if (!isTRUE(strict)) {
        return(tolower(paste(as.character(digest), collapse = "")))
      }
      if (!is.raw(digest) || length(digest) != 16L) {
        return(NA_character_)
      }
      paste(as.character(digest), collapse = "")
    }
  )
}

## `on_progress(copied_bytes, total_bytes)` is called after each buffer; an
## error it raises is ignored unless `progress_errors` is TRUE, which aborts
## the copy. `md5_stream()` supplies the incremental hash, and
## `clone_md5(path)` hashes a macOS clone (default: one tools::md5sum() read).
builder_copy_file_verified <- function(
  source,
  destination,
  expected_md5 = NULL,
  buffer_bytes = 16L * 1024L^2,
  on_progress = NULL,
  progress_errors = FALSE,
  md5_stream = .builder_md5_stream,
  clone_md5 = NULL
) {
  if (
    !is.character(source) ||
      length(source) != 1L ||
      is.na(source) ||
      !file.exists(source) ||
      dir.exists(source) ||
      !is.character(destination) ||
      length(destination) != 1L ||
      is.na(destination) ||
      file.exists(destination)
  ) {
    stop(
      "A verified copy requires one file and a new destination.",
      call. = FALSE
    )
  }
  expected_md5 <- if (is.null(expected_md5)) NULL else tolower(expected_md5)
  if (
    !is.null(expected_md5) &&
      (length(expected_md5) != 1L ||
        !grepl("^[[:xdigit:]]{32}$", expected_md5))
  ) {
    stop("The expected file MD5 is invalid.", call. = FALSE)
  }
  if (!identical(unname(file.access(source, 4L)), 0L)) {
    stop(
      "The file cannot be opened for reading. Check that this account may ",
      "read it.",
      call. = FALSE
    )
  }
  input <- output <- NULL
  complete <- FALSE
  on.exit(
    {
      if (!is.null(input)) {
        try(close(input), silent = TRUE)
      }
      if (!is.null(output)) {
        try(close(output), silent = TRUE)
      }
      if (!complete) unlink(destination, force = TRUE)
    },
    add = TRUE
  )
  expected_bytes <- suppressWarnings(as.double(file.info(source)$size[[1L]]))
  if (
    identical(unname(Sys.info()[["sysname"]]), "Darwin") &&
      file.exists("/bin/cp")
  ) {
    status <- suppressWarnings(system2(
      "/bin/cp",
      c("-c", "--", shQuote(source), shQuote(destination)),
      stdout = FALSE,
      stderr = FALSE
    ))
    if (isTRUE(status == 0L) && file.exists(destination)) {
      copied <- suppressWarnings(as.double(file.info(destination)$size[[1L]]))
      actual_md5 <- if (is.function(clone_md5)) {
        clone_md5(destination)
      } else {
        unname(tolower(as.character(tools::md5sum(destination))))
      }
      if (
        !is.finite(expected_bytes) ||
          !identical(copied, expected_bytes) ||
          length(actual_md5) != 1L ||
          is.na(actual_md5) ||
          !grepl("^[[:xdigit:]]{32}$", actual_md5) ||
          (!is.null(expected_md5) && !identical(actual_md5, expected_md5))
      ) {
        stop("The cloned file could not be verified.", call. = FALSE)
      }
      complete <- TRUE
      return(list(path = destination, bytes = copied, md5 = actual_md5))
    }
    unlink(destination, force = TRUE)
  }
  input <- file(source, open = "rb")
  output <- file(destination, open = "wb")
  # Hash each buffer while it is in memory instead of rereading the copy.
  digest <- md5_stream()
  copied <- 0
  repeat {
    bytes <- readBin(input, what = "raw", n = as.integer(buffer_bytes))
    if (!length(bytes)) {
      break
    }
    writeBin(bytes, output)
    if (!is.null(digest)) {
      digest$feed(bytes)
    }
    copied <- copied + length(bytes)
    if (is.function(on_progress)) {
      if (isTRUE(progress_errors)) {
        on_progress(copied, expected_bytes)
      } else {
        try(on_progress(copied, expected_bytes), silent = TRUE)
      }
    }
  }
  close(input)
  close(output)
  input <- output <- NULL
  actual_md5 <- if (is.null(digest)) NA_character_ else digest$final()
  if (is.na(actual_md5)) {
    actual_md5 <- unname(tools::md5sum(destination))
  }
  if (
    !is.finite(expected_bytes) || !identical(as.double(copied), expected_bytes)
  ) {
    stop(
      "The source file ended before the verified copy completed.",
      call. = FALSE
    )
  }
  if (!is.null(expected_md5) && !identical(actual_md5, expected_md5)) {
    stop(
      "The file does not match its saved MD5: it changed after it was saved.",
      call. = FALSE
    )
  }
  complete <- TRUE
  list(path = destination, bytes = as.double(copied), md5 = actual_md5)
}

## Shiny writes browser uploads below this R session's tempdir(). Only such a
## file may be moved into Builder's private session sources; anything else
## (a picked local file, a project file) is the user's and is copied.
builder_upload_transport_owned <- function(path, temp_root = tempdir()) {
  if (
    !is.character(path) ||
      length(path) != 1L ||
      is.na(path) ||
      !nzchar(path) ||
      !file.exists(path) ||
      dir.exists(path)
  ) {
    return(FALSE)
  }
  canonical <- function(value) {
    tryCatch(
      normalizePath(value, winslash = "/", mustWork = TRUE),
      error = function(error) NA_character_
    )
  }
  candidate <- canonical(path)
  root <- canonical(temp_root)
  if (is.na(candidate) || is.na(root)) {
    return(FALSE)
  }
  if (.Platform$OS.type == "windows") {
    candidate <- tolower(candidate)
    root <- tolower(root)
  }
  startsWith(candidate, paste0(sub("/+$", "", root), "/"))
}

builder_server_path_roots <- function(
  roots = getOption(
    "CerebroNexus.builder.server_path_roots",
    path.expand("~")
  )
) {
  if (!is.character(roots) || !length(roots)) {
    stop("No allowed server folders are configured.", call. = FALSE)
  }
  roots <- unique(path.expand(roots[!is.na(roots) & nzchar(roots)]))
  roots <- roots[vapply(roots, fs::is_absolute_path, logical(1))]
  roots <- roots[dir.exists(roots)]
  resolved <- vapply(
    roots,
    function(path) {
      tryCatch(
        as.character(fs::path_real(path)),
        error = function(error) ""
      )
    },
    character(1)
  )
  resolved <- unique(resolved[nzchar(resolved)])
  if (!length(resolved)) {
    stop("No allowed server folders are available.", call. = FALSE)
  }
  resolved
}

builder_server_path_resolve <- function(
  value,
  type = c("directory", "file"),
  roots = builder_server_path_roots(),
  .wsl = builder_is_wsl(),
  .translate = builder_wsl_picker_paths
) {
  type <- match.arg(type)
  if (
    isTRUE(.wsl) &&
      is.character(value) &&
      length(value) == 1L &&
      !is.na(value) &&
      grepl("^[A-Za-z]:[/\\\\]", trimws(value))
  ) {
    value <- .translate(trimws(value))
  }
  if (
    !is.character(value) ||
      length(value) != 1L ||
      is.na(value) ||
      !nzchar(trimws(value)) ||
      !isTRUE(fs::is_absolute_path(trimws(value)))
  ) {
    stop("Enter an absolute server path.", call. = FALSE)
  }
  ## A folder whose name really ends in a space keeps it; otherwise stray
  ## spaces around a typed path are dropped.
  if (!file.exists(path.expand(value))) {
    value <- trimws(value)
  }
  path <- tryCatch(
    as.character(fs::path_real(path.expand(value))),
    error = function(error) NULL
  )
  valid_path <- is.character(path) &&
    length(path) == 1L &&
    !is.na(path) &&
    nzchar(path)
  valid_type <- valid_path &&
    if (identical(type, "directory")) {
      dir.exists(path)
    } else {
      file.exists(path) && !dir.exists(path)
    }
  if (!isTRUE(valid_type)) {
    stop(
      if (identical(type, "directory")) {
        "The server folder does not exist."
      } else {
        "The server file does not exist."
      },
      call. = FALSE
    )
  }
  allowed_roots <- builder_server_path_roots(roots)
  allowed <- any(vapply(
    allowed_roots,
    function(root) .pathWithin(path, root),
    logical(1)
  ))
  if (!allowed) {
    stop(
      paste0(
        "The path is outside the allowed server folders. Allowed: ",
        builder_server_path_roots_label(allowed_roots),
        "."
      ),
      call. = FALSE
    )
  }
  path
}

builder_server_path_roots_label <- function(roots) {
  if (.Platform$OS.type == "windows") {
    roots <- gsub("/", "\\", roots, fixed = TRUE)
  }
  paste(roots, collapse = "; ")
}

## One folder of the server, for browsing in the server path dialog: its
## subfolders and, for a file choice, the files matching `pattern`. Without a
## folder the allowed roots are listed. The folder goes through
## builder_server_path_resolve(), so browsing reaches only what a typed path
## may reach; `parent` is NULL where going up would leave the allowed roots.
builder_server_path_entries <- function(
  folder = NULL,
  type = c("directory", "file"),
  pattern = NULL,
  roots = builder_server_path_roots(),
  limit = 500L
) {
  type <- match.arg(type)
  roots <- builder_server_path_roots(roots)
  entry <- function(path, kind, name = basename(path)) {
    list(name = name, path = path, type = kind)
  }
  if (!is.character(folder) || length(folder) != 1L || !nzchar(folder)) {
    return(list(
      path = NULL,
      parent = NULL,
      entries = lapply(unname(roots), function(root) {
        entry(root, "directory", name = root)
      }),
      truncated = FALSE
    ))
  }
  folder <- builder_server_path_resolve(folder, "directory", roots = roots)
  children <- sort(list.files(folder, full.names = TRUE, no.. = TRUE))
  folders <- children[dir.exists(children)]
  files <- if (identical(type, "file")) {
    found <- setdiff(children, folders)
    if (is.character(pattern) && length(pattern) == 1L) {
      found <- found[grepl(pattern, basename(found), ignore.case = TRUE)]
    }
    found
  } else {
    character()
  }
  ## Files are what a file choice is after, so they take the places first and
  ## many subfolders cannot push them out of the list.
  total <- length(folders) + length(files)
  files <- utils::head(files, limit)
  folders <- utils::head(folders, limit - length(files))
  entries <- c(
    lapply(folders, entry, kind = "directory"),
    lapply(files, entry, kind = "file")
  )
  parent <- dirname(folder)
  within <- !identical(parent, folder) &&
    any(vapply(roots, function(root) .pathWithin(parent, root), logical(1)))
  list(
    path = folder,
    parent = if (within) parent else NULL,
    entries = entries,
    truncated = total > limit,
    total = total
  )
}

builder_native_picker_kinds <- function() {
  c(
    "output_directory",
    "project_directory",
    "project_manifest",
    "dataset_files"
  )
}

builder_native_picker_cancel_marker <- function() {
  "__CEREBRO_BUILDER_PICKER_CANCELLED__"
}

builder_native_picker_contract <- function(
  kind = builder_native_picker_kinds()
) {
  kind <- match.arg(kind)
  switch(
    kind,
    output_directory = list(
      kind = kind,
      type = "directory",
      prompt = "Choose where to save the build output.",
      unavailable = "The selected folder is not available."
    ),
    project_directory = list(
      kind = kind,
      type = "directory",
      prompt = "Choose a folder for the Builder project.",
      unavailable = "The selected folder is not available."
    ),
    project_manifest = list(
      kind = kind,
      type = "file",
      prompt = "Open a Builder project.",
      ## The `.bak` backup stays selectable so a damaged project can be
      ## recovered from it.
      windows_filter = paste0(
        "Builder project (*.json;*.json.bak)|*.json;*.json.bak|",
        "All files (*.*)|*.*"
      ),
      macos_types = c("public.json", "bak"),
      zenity_filter = c(
        "Builder project | *.json *.json.bak",
        "All files | *"
      ),
      kdialog_filter = "Builder project (*.json *.json.bak)",
      unavailable = "The selected project file is not available."
    ),
    dataset_files = {
      formats <- builder_available_formats()
      extensions <- unique(tolower(unlist(lapply(
        formats,
        `[[`,
        "extensions"
      ))))
      extension_list <- paste0("*.", extensions, collapse = ";")
      extension_words <- paste0("*.", extensions, collapse = " ")
      list(
        kind = kind,
        type = "file",
        multiple = TRUE,
        prompt = "Choose dataset files.",
        windows_filter = paste0(
          "Dataset files (",
          extension_list,
          ")|",
          extension_list,
          "|All files (*.*)|*.*"
        ),
        macos_types = extensions,
        ## "All files" keeps a file without an extension (a `targets`
        ## object) selectable; its content names the format.
        zenity_filter = c(
          paste("Dataset files |", extension_words),
          "All files | *"
        ),
        kdialog_filter = paste0("Dataset files (", extension_words, ")"),
        unavailable = "One or more selected dataset files are not available."
      )
    }
  )
}

builder_macos_picker_script <- function(kind) {
  contract <- builder_native_picker_contract(kind)
  quote_applescript <- function(value) {
    value <- gsub("\\", "\\\\", value, fixed = TRUE)
    paste0('"', gsub('"', '\\"', value, fixed = TRUE), '"')
  }
  command <- if (identical(contract$type, "directory")) {
    paste0(
      "POSIX path of (choose folder with prompt ",
      quote_applescript(contract$prompt),
      ")"
    )
  } else {
    types <- paste0(
      '{',
      paste(
        vapply(
          contract$macos_types,
          quote_applescript,
          character(1)
        ),
        collapse = ", "
      ),
      '}'
    )
    choose <- paste0(
      "POSIX path of (choose file with prompt ",
      quote_applescript(contract$prompt),
      " of type ",
      types,
      ")"
    )
    if (isTRUE(contract$multiple)) {
      paste(
        paste0(
          "set selectedFiles to choose file with prompt ",
          quote_applescript(contract$prompt),
          " of type ",
          types,
          " with multiple selections allowed"
        ),
        "set selectedPaths to \"\"",
        "repeat with selectedFile in selectedFiles",
        paste0(
          "set selectedPaths to selectedPaths & ",
          "POSIX path of selectedFile & linefeed"
        ),
        "end repeat",
        "return selectedPaths",
        sep = "\n"
      )
    } else {
      choose
    }
  }
  paste(
    "try",
    command,
    "on error number -128",
    paste0('return "', builder_native_picker_cancel_marker(), '"'),
    "end try",
    sep = "\n"
  )
}

builder_windows_folder_picker_source <- function() {
  paste(
    "using System;",
    "using System.Runtime.InteropServices;",
    "",
    "[ComImport]",
    "[Guid(\"DC1C5A9C-E88A-4DDE-A5A1-60F82A20AEF7\")]",
    "internal class FileOpenDialogClass {}",
    "",
    "[Flags]",
    "internal enum FileOpenOptions : uint",
    "{",
    "    PickFolders = 0x00000020,",
    "    ForceFileSystem = 0x00000040,",
    "    NoChangeDirectory = 0x00000008,",
    "    PathMustExist = 0x00000800",
    "}",
    "",
    "internal enum ShellDisplayName : uint",
    "{",
    "    FileSystemPath = 0x80058000",
    "}",
    "",
    "[ComImport]",
    "[Guid(\"43826D1E-E718-42EE-BC55-A1E261C37BFE\")]",
    "[InterfaceType(ComInterfaceType.InterfaceIsIUnknown)]",
    "internal interface IShellItem",
    "{",
    "    void BindToHandler(IntPtr bindingContext, ref Guid handler,",
    "        ref Guid interfaceId, out IntPtr result);",
    "    void GetParent(out IShellItem parent);",
    "    void GetDisplayName(ShellDisplayName name, out IntPtr value);",
    "    void GetAttributes(uint mask, out uint attributes);",
    "    void Compare(IShellItem other, uint hint, out int order);",
    "}",
    "",
    "[ComImport]",
    "[Guid(\"D57C7288-D4AD-4768-BE02-9D969532D960\")]",
    "[InterfaceType(ComInterfaceType.InterfaceIsIUnknown)]",
    "internal interface IFileOpenDialog",
    "{",
    "    [PreserveSig] int Show(IntPtr owner);",
    "    void SetFileTypes(uint count, IntPtr filters);",
    "    void SetFileTypeIndex(uint index);",
    "    void GetFileTypeIndex(out uint index);",
    "    void Advise(IntPtr events, out uint cookie);",
    "    void Unadvise(uint cookie);",
    "    void SetOptions(FileOpenOptions options);",
    "    void GetOptions(out FileOpenOptions options);",
    "    void SetDefaultFolder(IShellItem item);",
    "    void SetFolder(IShellItem item);",
    "    void GetFolder(out IShellItem item);",
    "    void GetCurrentSelection(out IShellItem item);",
    "    void SetFileName([MarshalAs(UnmanagedType.LPWStr)] string name);",
    "    void GetFileName([MarshalAs(UnmanagedType.LPWStr)] out string name);",
    "    void SetTitle([MarshalAs(UnmanagedType.LPWStr)] string title);",
    "    void SetOkButtonLabel([MarshalAs(UnmanagedType.LPWStr)] string text);",
    "    void SetFileNameLabel([MarshalAs(UnmanagedType.LPWStr)] string label);",
    "    void GetResult(out IShellItem item);",
    "    void AddPlace(IShellItem item, int alignment);",
    "    void SetDefaultExtension([MarshalAs(UnmanagedType.LPWStr)] string extension);",
    "    void Close(int result);",
    "    void SetClientGuid(ref Guid guid);",
    "    void ClearClientData();",
    "    void SetFilter(IntPtr filter);",
    "    void GetResults(out IntPtr items);",
    "    void GetSelectedItems(out IntPtr items);",
    "}",
    "",
    "public static class BuilderModernFolderPicker",
    "{",
    "    private const int Cancelled = unchecked((int)0x800704C7);",
    "",
    "    public static string Pick(string title, IntPtr owner)",
    "    {",
    "        IFileOpenDialog dialog =",
    "            (IFileOpenDialog)new FileOpenDialogClass();",
    "        IShellItem item = null;",
    "        IntPtr value = IntPtr.Zero;",
    "        try",
    "        {",
    "            FileOpenOptions options;",
    "            dialog.GetOptions(out options);",
    "            dialog.SetOptions(options | FileOpenOptions.PickFolders |",
    "                FileOpenOptions.ForceFileSystem |",
    "                FileOpenOptions.NoChangeDirectory |",
    "                FileOpenOptions.PathMustExist);",
    "            dialog.SetTitle(title);",
    "            int result = dialog.Show(owner);",
    "            if (result == Cancelled) return null;",
    "            Marshal.ThrowExceptionForHR(result);",
    "            dialog.GetResult(out item);",
    "            item.GetDisplayName(ShellDisplayName.FileSystemPath, out value);",
    "            return Marshal.PtrToStringUni(value);",
    "        }",
    "        finally",
    "        {",
    "            if (value != IntPtr.Zero) Marshal.FreeCoTaskMem(value);",
    "            if (item != null) Marshal.FinalReleaseComObject(item);",
    "            Marshal.FinalReleaseComObject(dialog);",
    "        }",
    "    }",
    "}",
    sep = "\n"
  )
}

builder_windows_picker_script <- function(kind) {
  contract <- builder_native_picker_contract(kind)
  quote_powershell <- function(value) {
    paste0("'", gsub("'", "''", value, fixed = TRUE), "'")
  }
  directory <- identical(contract$type, "directory")
  setup <- if (directory) {
    paste(
      "$folderPickerSource = @'",
      builder_windows_folder_picker_source(),
      "'@",
      "Add-Type -TypeDefinition $folderPickerSource",
      sep = "\n"
    )
  } else {
    character()
  }
  dialog <- if (directory) {
    paste(
      paste0(
        "$selected = [BuilderModernFolderPicker]::Pick(",
        quote_powershell(contract$prompt),
        ", $owner.Handle)"
      ),
      "if ($null -ne $selected) {",
      "  [Console]::WriteLine($selected)",
      "} else {",
      paste0(
        "  [Console]::WriteLine(",
        quote_powershell(builder_native_picker_cancel_marker()),
        ")"
      ),
      "}",
      sep = "\n"
    )
  } else {
    multiple <- isTRUE(contract$multiple)
    paste(
      "$dialog = New-Object System.Windows.Forms.OpenFileDialog",
      paste0("$dialog.Title = ", quote_powershell(contract$prompt)),
      paste0("$dialog.Filter = ", quote_powershell(contract$windows_filter)),
      "$dialog.AutoUpgradeEnabled = $true",
      paste0("$dialog.Multiselect = $", tolower(as.character(multiple))),
      "$result = $dialog.ShowDialog($owner)",
      "if ($result -eq [System.Windows.Forms.DialogResult]::OK) {",
      if (multiple) {
        paste0(
          "  $dialog.FileNames | ForEach-Object { ",
          "[Console]::WriteLine($_) }"
        )
      } else {
        "  [Console]::WriteLine($dialog.FileName)"
      },
      "} else {",
      paste0(
        "  [Console]::WriteLine(",
        quote_powershell(builder_native_picker_cancel_marker()),
        ")"
      ),
      "}",
      sep = "\n"
    )
  }
  paste(
    "$ErrorActionPreference = 'Stop'",
    "Add-Type -AssemblyName System.Windows.Forms",
    "[Console]::OutputEncoding = [System.Text.UTF8Encoding]::new($false)",
    setup,
    "$owner = New-Object System.Windows.Forms.Form",
    "$owner.ShowInTaskbar = $false",
    "$owner.StartPosition = 'CenterScreen'",
    "$owner.Size = New-Object System.Drawing.Size(1, 1)",
    "$owner.Opacity = 0",
    "$owner.TopMost = $true",
    "$owner.Show()",
    "$owner.Activate()",
    "$dialog = $null",
    "try {",
    paste0("  ", gsub("\n", "\n  ", dialog, fixed = TRUE)),
    "} finally {",
    "  if ($null -ne $dialog) { $dialog.Dispose() }",
    "  $owner.Close()",
    "  $owner.Dispose()",
    "}",
    sep = "\n"
  )
}

builder_dataset_extensions <- function(available_only = FALSE) {
  formats <- if (isTRUE(available_only)) {
    builder_available_formats()
  } else {
    builder_formats
  }
  unique(tolower(unlist(lapply(formats, `[[`, "extensions"))))
}

builder_table_extensions <- function() {
  c("csv", "tsv", "txt", "xls", "xlsx", "xlsm")
}

builder_image_extensions <- function() {
  c("png", "jpg", "jpeg")
}

builder_file_accept <- function(extensions) {
  extensions <- unique(tolower(as.character(extensions)))
  extensions <- extensions[!is.na(extensions) & nzchar(extensions)]
  paste0(".", extensions, collapse = ",")
}

builder_is_wsl <- function() {
  if (!identical(Sys.info()[["sysname"]], "Linux")) {
    return(FALSE)
  }
  nzchar(Sys.getenv("WSL_DISTRO_NAME")) || nzchar(Sys.getenv("WSL_INTEROP"))
}

## wslpath converts one path per invocation; a single shell converts every
## selected path so a multi-file pick starts one process instead of one each.
builder_wsl_picker_paths <- function(paths, .run = processx::run) {
  paths <- as.character(paths)
  if (!length(paths)) {
    return(character())
  }
  result <- .run(
    "sh",
    c(
      "-c",
      'for path in "$@"; do wslpath -u "$path" || exit 1; done',
      "sh",
      paths
    ),
    error_on_status = FALSE
  )
  converted <- strsplit(result$stdout %||% "", "\n", fixed = TRUE)[[1L]]
  converted <- trimws(converted)
  if (
    !identical(result$status, 0L) ||
      length(converted) != length(paths) ||
      any(!nzchar(converted))
  ) {
    stop(
      "Cannot access the selected Windows path. Choose another location.",
      call. = FALSE
    )
  }
  converted
}

## The notice for a file picker the page reports as `list(list(name, size), ...)`
## (the table and marker pickers upload through Shiny directly, which refuses
## a file above the limit without telling the page). The first file over the
## limit is named; any others are counted. NULL when every file fits.
builder_upload_probe_message <- function(
  files,
  limit = getOption("shiny.maxRequestSize")
) {
  if (is.data.frame(files)) {
    files <- lapply(seq_len(nrow(files)), function(row) as.list(files[row, ]))
  }
  if (!is.list(files)) {
    return(NULL)
  }
  messages <- Filter(
    Negate(is.null),
    lapply(files, function(file) {
      name <- file$name
      if (!is.character(name) || length(name) != 1L || is.na(name)) {
        name <- NULL
      }
      builder_upload_limit_message(name, file$size, limit = limit)
    })
  )
  if (!length(messages)) {
    return(NULL)
  }
  extra <- length(messages) - 1L
  paste0(
    messages[[1L]],
    if (extra > 0L) {
      paste0(
        " ",
        extra,
        if (extra == 1L) " other file is" else " other files are",
        " over the limit too."
      )
    }
  )
}

## Shiny refuses an upload above shiny.maxRequestSize (set by
## launchCerebroBuilder(max_file_size)) without telling the page. NULL when
## the file fits.
builder_upload_limit_message <- function(
  name,
  size,
  limit = getOption("shiny.maxRequestSize")
) {
  limit <- suppressWarnings(as.numeric(limit)[1L])
  size <- suppressWarnings(as.numeric(size)[1L])
  if (
    length(limit) != 1L ||
      !is.finite(limit) ||
      limit <= 0 ||
      length(size) != 1L ||
      !is.finite(size) ||
      size <= limit
  ) {
    return(NULL)
  }
  mb <- function(bytes) format(signif(bytes / 1024^2, 3), big.mark = ",")
  paste0(
    name %||% "The file",
    " is ",
    mb(size),
    " MB, larger than the ",
    mb(limit),
    " MB upload limit. Restart the Builder with a larger ",
    "launchCerebroBuilder(max_file_size = ...) to add it."
  )
}

builder_native_picker_spec <- function(
  kind = c(
    "output_directory",
    "project_directory",
    "project_manifest",
    "dataset_files"
  ),
  .system = Sys.info()[["sysname"]] %||% "",
  .powershell = NULL,
  .which = Sys.which,
  .wsl = builder_is_wsl()
) {
  kind <- match.arg(kind)
  contract <- builder_native_picker_contract(kind)
  directory <- identical(contract$type, "directory")
  prompt <- contract$prompt
  if (identical(.system, "Linux") && isTRUE(.wsl)) {
    powershell <- .which("powershell.exe")
    if (nzchar(powershell) && nzchar(.which("wslpath"))) {
      script <- builder_windows_picker_script(kind)
      # EncodedCommand avoids WSL's extra Windows command-line quoting layer.
      encoded <- gsub(
        "\n",
        "",
        jsonlite::base64_enc(iconv(
          script,
          from = "UTF-8",
          to = "UTF-16LE",
          toRaw = TRUE
        )[[1L]]),
        fixed = TRUE
      )
      return(list(
        command = unname(powershell),
        args = c(
          "-NoLogo",
          "-NoProfile",
          "-NonInteractive",
          "-STA",
          "-EncodedCommand",
          encoded
        ),
        cancel_status = integer(),
        encoding = "UTF-8",
        path_style = "windows"
      ))
    }
  }
  if (identical(.system, "Windows")) {
    powershell <- .powershell %||% .which("powershell.exe")
    if (!nzchar(powershell)) {
      powershell <- .which("powershell")
    }
    if (!nzchar(powershell)) {
      powershell <- .which("pwsh.exe")
    }
    if (!nzchar(powershell)) {
      powershell <- .which("pwsh")
    }
    if (!nzchar(powershell)) {
      stop(
        "Windows PowerShell is required for the system picker.",
        call. = FALSE
      )
    }
    return(list(
      command = unname(powershell),
      args = c(
        "-NoLogo",
        "-NoProfile",
        "-NonInteractive",
        "-STA",
        "-Command",
        builder_windows_picker_script(kind)
      ),
      cancel_status = integer(),
      encoding = "UTF-8"
    ))
  }
  if (identical(.system, "Darwin")) {
    return(list(
      command = "osascript",
      args = c("-e", builder_macos_picker_script(kind)),
      cancel_status = integer(),
      encoding = "UTF-8"
    ))
  }
  zenity <- .which("zenity")
  if (nzchar(zenity)) {
    args <- if (directory) {
      c(
        "--file-selection",
        "--directory",
        paste0("--title=", prompt)
      )
    } else {
      file_args <- c(
        "--file-selection",
        paste0("--title=", prompt),
        paste0("--file-filter=", contract$zenity_filter)
      )
      if (isTRUE(contract$multiple)) {
        file_args <- c(file_args, "--multiple", "--separator=\n")
      }
      file_args
    }
    return(list(
      command = unname(zenity),
      args = args,
      cancel_status = 1L,
      encoding = "UTF-8"
    ))
  }
  kdialog <- .which("kdialog")
  if (nzchar(kdialog)) {
    args <- if (directory) {
      c(
        "--getexistingdirectory",
        path.expand("~"),
        "--title",
        prompt
      )
    } else {
      file_args <- c(
        "--getopenfilename",
        path.expand("~"),
        contract$kdialog_filter,
        "--title",
        prompt
      )
      if (isTRUE(contract$multiple)) {
        file_args <- c(file_args, "--multiple", "--separate-output")
      }
      file_args
    }
    return(list(
      command = unname(kdialog),
      args = args,
      cancel_status = 1L,
      encoding = "UTF-8"
    ))
  }
  stop("No system picker is available.", call. = FALSE)
}

builder_native_picker_lines <- function(output) {
  output <- paste(as.character(output), collapse = "\n")
  if (!nzchar(output)) {
    return(character())
  }
  lines <- strsplit(gsub("\r", "", output, fixed = TRUE), "\n", fixed = TRUE)[[
    1L
  ]]
  lines[nzchar(lines)]
}

builder_native_picker_output <- function(
  status,
  output,
  errors = character(),
  cancel_status = integer()
) {
  output <- builder_native_picker_lines(output)
  errors <- builder_native_picker_lines(errors)
  if (is.null(status)) {
    status <- 0L
  }
  status <- if (length(status) == 1L && !is.na(status)) {
    as.integer(status)
  } else {
    NA_integer_
  }
  if (identical(status, 0L)) {
    marker <- builder_native_picker_cancel_marker()
    if (identical(output, marker) && !length(errors)) {
      return(character())
    }
    if (!length(output)) {
      stop(
        if (length(errors)) {
          paste(errors, collapse = "\n")
        } else {
          "The system picker exited without returning a selection."
        },
        call. = FALSE
      )
    }
    if (marker %in% output) {
      stop(
        "The system picker returned an invalid cancellation response.",
        call. = FALSE
      )
    }
    return(output)
  }
  if (
    !is.na(status) &&
      status %in% as.integer(cancel_status) &&
      !length(output) &&
      !length(errors)
  ) {
    return(character())
  }
  detail <- if (length(errors)) {
    paste(errors, collapse = "\n")
  } else {
    label <- if (is.na(status)) "unknown" else status
    paste0("The system picker exited with status ", label, ".")
  }
  stop(detail, call. = FALSE)
}

builder_native_picker_result <- function(kind, select) {
  contract <- builder_native_picker_contract(kind)
  result <- function(
    status,
    error = NULL,
    fallback = FALSE
  ) {
    value <- list(status = status, path = NULL)
    if (!is.null(error)) {
      value$error <- error
    }
    if (isTRUE(fallback)) {
      value$fallback <- TRUE
    }
    value
  }
  chosen <- tryCatch(select(), error = identity)
  if (inherits(chosen, "condition")) {
    return(result(
      "error",
      error = conditionMessage(chosen),
      fallback = TRUE
    ))
  }
  ## Keep the name as picked: a folder name may end in a space.
  chosen <- as.character(chosen)
  chosen <- chosen[!is.na(chosen) & nzchar(trimws(chosen))]
  if (!isTRUE(contract$multiple) && length(chosen)) {
    chosen <- chosen[[1L]]
  }
  if (!length(chosen)) {
    return(result("cancelled"))
  }
  paths <- tryCatch(
    unique(normalizePath(
      path.expand(chosen),
      winslash = "/",
      mustWork = TRUE
    )),
    error = identity
  )
  valid <- !inherits(paths, "condition") &&
    if (identical(contract$type, "directory")) {
      all(dir.exists(paths))
    } else {
      all(file.exists(paths) & !dir.exists(paths))
    }
  if (!isTRUE(valid)) {
    return(result("error", error = contract$unavailable))
  }
  selected <- list(status = "selected", path = paths[[1L]])
  if (isTRUE(contract$multiple)) {
    selected$paths <- paths
  }
  selected
}

# Run the operating-system dialog outside Shiny's main R event loop. A dialog
# may stay open for minutes; only its small path result returns to the session.
builder_start_native_picker <- function(
  kind = c(
    "output_directory",
    "project_directory",
    "project_manifest",
    "dataset_files"
  ),
  .spec = NULL,
  .process_new = NULL
) {
  kind <- match.arg(kind)
  spec <- .spec %||% builder_native_picker_spec(kind)
  if (is.null(.process_new) && !requireNamespace("processx", quietly = TRUE)) {
    return(list(
      kind = kind,
      process = NULL,
      result = builder_native_picker_result(
        kind,
        function() {
          stop(
            "The processx package is required for a non-blocking system picker.",
            call. = FALSE
          )
        }
      )
    ))
  }
  process_new <- .process_new %||% processx::process$new
  process <- tryCatch(
    process_new(
      command = spec$command,
      args = spec$args,
      stdout = "|",
      stderr = "|",
      cleanup = TRUE,
      cleanup_tree = TRUE,
      windows_hide_window = TRUE,
      encoding = spec$encoding %||% ""
    ),
    error = identity
  )
  if (inherits(process, "condition")) {
    return(list(
      kind = kind,
      process = NULL,
      result = builder_native_picker_result(
        kind,
        function() stop(conditionMessage(process), call. = FALSE)
      )
    ))
  }
  list(
    kind = kind,
    process = process,
    result = NULL,
    cancel_status = spec$cancel_status %||% integer(),
    path_style = spec$path_style %||% "native"
  )
}

builder_native_picker_is_alive <- function(picker) {
  !is.null(picker$process) && isTRUE(picker$process$is_alive())
}

builder_collect_native_picker <- function(picker) {
  if (!is.null(picker$result)) {
    return(picker$result)
  }
  if (builder_native_picker_is_alive(picker)) {
    stop("The native picker is still open.", call. = FALSE)
  }
  output <- picker$process$read_all_output_lines()
  errors <- picker$process$read_all_error_lines()
  status <- picker$process$get_exit_status()
  builder_native_picker_result(picker$kind, function() {
    paths <- builder_native_picker_output(
      status,
      output,
      errors,
      picker$cancel_status %||% integer()
    )
    if (length(paths) && identical(picker$path_style, "windows")) {
      paths <- builder_wsl_picker_paths(paths)
    }
    paths
  })
}

builder_kill_native_picker <- function(picker) {
  if (builder_native_picker_is_alive(picker)) {
    tryCatch(picker$process$kill(), error = function(error) NULL)
  }
  invisible(TRUE)
}

## Resource lookup must stay in the same immutable inst/ tree as this file.
## `system.file()` is deliberately only a fallback for runtimes where io.R was
## not sourced from a verifiable <inst>/builder/io.R path (for example, a
## future namespace-loaded copy). A source checkout may coexist with an older
## installed CerebroNexus, and mixing those two trees makes fixtures depend on
## whichever package library happens to win lookup.
.builder_io_source_path <- local({
  frames <- sys.frames()
  paths <- vapply(
    rev(frames),
    function(frame) frame$ofile %||% "",
    character(1)
  )
  paths <- paths[nzchar(paths)]
  paths <- paths[
    basename(paths) == "io.R" & basename(dirname(paths)) == "builder"
  ]
  paths <- paths[file.exists(paths)]
  if (!length(paths)) {
    paths <- vapply(
      rev(frames),
      function(frame) {
        path <- get0("file", envir = frame, inherits = FALSE)
        if (is.character(path) && length(path) == 1L) path else ""
      },
      character(1)
    )
    paths <- paths[
      nzchar(paths) &
        basename(paths) == "io.R" &
        basename(dirname(paths)) == "builder" &
        file.exists(paths)
    ]
  }
  if (!length(paths)) "" else normalizePath(paths[[1L]], mustWork = TRUE)
})

.builder_example_inst_root <- local({
  if (!nzchar(.builder_io_source_path)) {
    return("")
  }
  root <- normalizePath(
    dirname(dirname(.builder_io_source_path)),
    mustWork = TRUE
  )
  expected <- normalizePath(
    file.path(root, "builder", "io.R"),
    mustWork = TRUE
  )
  if (!identical(expected, .builder_io_source_path)) "" else root
})

## The readers below are package functions; a Builder worker loads the
## package runtime only on request, so request it before calling them.
## An internal function of the package. A worker started from a source tree has
## the package's code in its global environment, where an installed package's
## namespace (possibly another version) does not reach; an installed package
## keeps it in its namespace. Call .builder_io_require_package() first.
.builder_io_package_function <- function(name) {
  found <- get0(name, envir = globalenv(), mode = "function", inherits = TRUE)
  if (is.null(found)) {
    found <- utils::getFromNamespace(name, "CerebroNexus")
  }
  found
}

.builder_io_require_package <- function() {
  if (exists("builder_worker_require_capability", mode = "function")) {
    builder_worker_require_capability("package")
  }
  invisible(TRUE)
}

## One row per format: the extensions it claims, the package it needs, and how
## to read with it. Adding a format means adding a row.
##
## There is deliberately no `.qd` row. qs2's qdata format does not serialise S4
## at all: `qd_save()` on a Seurat object warns "Objects of type S4 are not
## supported in qdata format", writes a 38-byte container, and reading it back
## yields NULL. A `.qd` file cannot hold a Seurat object, so listing it among
## the readable formats told users something untrue. `.qs2`, from the same
## package, does work.
builder_formats <- list(
  list(
    id = "rds",
    label = "RDS",
    extensions = "rds",
    package = NULL,
    read = function(path) readRDS(path)
  ),
  list(
    id = "qs2",
    label = "qs2",
    extensions = "qs2",
    package = "qs2",
    ## The package's CRB reader: up to eight threads, one on a qs2 without TBB.
    read = function(path) {
      get(".cerebroQs2Read", envir = asNamespace("CerebroNexus"))(
        path,
        qs2::qs_read
      )
    }
  ),
  ## Still read, but no longer advertised: the qs package is archived, so the
  ## Add files hints list RDS and QS2 and warn that QS support will end.
  list(
    id = "qs",
    label = "qs",
    extensions = "qs",
    package = "qs",
    deprecated = TRUE,
    read = function(path) {
      cores <- suppressWarnings(parallel::detectCores(logical = FALSE))
      if (length(cores) != 1L || !is.finite(cores)) {
        cores <- 1L
      }
      qs::qread(
        path,
        strict = TRUE,
        nthreads = min(16L, as.integer(cores))
      )
    }
  ),
  ## AnnData / MuData files are opened natively and arrive as a
  ## SingleCellExperiment, converted to a Seurat object by builder_read_object().
  list(
    id = "h5ad",
    label = "h5ad",
    extensions = "h5ad",
    package = "rhdf5",
    read = function(path) {
      .builder_io_require_package()
      readH5adAsSCE(path)
    },
    read_metadata = function(path) {
      .builder_io_require_package()
      readH5adAsSCE(path, .metadata_only = TRUE)
    }
  ),
  list(
    id = "h5mu",
    label = "h5mu",
    extensions = "h5mu",
    package = "rhdf5",
    ## protein (CITE-seq) and other modalities come along as extra features
    read = function(path) {
      .builder_io_require_package()
      readH5adAsSCE(path, extra_modalities = "all")
    }
  ),
  ## A SpatialData store is a folder, so it arrives as a .zip of it (how the
  ## SpatialData sample data sets are distributed).
  list(
    id = "spatialdata",
    label = "SpatialData (zip)",
    extensions = "zip",
    package = "arrow",
    read = function(path) {
      .builder_io_require_package()
      readSpatialDataAsSCE(path)
    }
  )
)

#' Alternative experiments that hold antibody counts (CITE-seq), whose features
#' are added to a SingleCellExperiment's own when it goes into the Builder.
#' Spike-ins and repeat elements are not.
builder_extra_feature_names <- function(object) {
  names <- tryCatch(
    SingleCellExperiment::altExpNames(object),
    error = function(e) character()
  )
  names[grepl(
    "^(adt|prot|protein|antibody|antibodies)$",
    names,
    ignore.case = TRUE
  )]
}

builder_format_capability <- function(
  format,
  .require_namespace = function(package) {
    requireNamespace(package, quietly = TRUE)
  }
) {
  if (!is.list(format)) {
    stop("A Builder format record is required.", call. = FALSE)
  }
  package <- format$package %||% NULL
  available <- is.null(package) ||
    isTRUE(tryCatch(
      .require_namespace(package),
      error = function(error) FALSE
    ))
  label <- as.character(format$label %||% format$id %||% "dataset")[[1L]]
  format$label <- label
  reason <- if (available) {
    NULL
  } else {
    paste0(
      toupper(label),
      " unavailable. Use RDS."
    )
  }
  c(
    format,
    list(
      available = available,
      unavailable_reason = reason,
      unavailable_detail = if (available) {
        NULL
      } else {
        paste0(
          "The ",
          package,
          " reader cannot load in this R environment. ",
          "Install a compatible reader, or convert the files in an R environment that can open them."
        )
      }
    )
  )
}

builder_format_capabilities <- function(
  formats = builder_formats,
  .require_namespace = function(package) {
    requireNamespace(package, quietly = TRUE)
  }
) {
  capabilities <- lapply(formats, builder_format_capability, .require_namespace)
  alternatives <- vapply(
    Filter(function(format) isTRUE(format$available), capabilities),
    function(format) toupper(format$label),
    character(1)
  )
  for (i in seq_along(capabilities)) {
    if (!isTRUE(capabilities[[i]]$available) && length(alternatives)) {
      capabilities[[i]]$unavailable_reason <- paste0(
        toupper(capabilities[[i]]$label),
        " unavailable. Use ",
        paste(alternatives, collapse = " or "),
        "."
      )
    }
  }
  capabilities
}

## Reader availability cannot change without reinstalling packages, so the
## per-file checks share one probe per process.
.builder_format_capability_cache <- new.env(parent = emptyenv())

## The probe is keyed by the format table so a changed table re-probes.
builder_cached_format_capabilities <- function(
  formats = builder_formats,
  .probe = builder_format_capabilities
) {
  cache <- .builder_format_capability_cache
  if (is.null(cache$value) || !identical(cache$formats, formats)) {
    cache$value <- .probe(formats)
    cache$formats <- formats
  }
  cache$value
}

builder_available_formats <- function(
  capabilities = builder_cached_format_capabilities()
) {
  Filter(function(format) isTRUE(format$available), capabilities)
}

## Deprecated formats are flagged in builder_formats; records built from bare
## ids (tests, older callers) inherit the flag through their id.
.builder_format_deprecated <- function(format) {
  if (isTRUE(format$deprecated)) {
    return(TRUE)
  }
  id <- tolower(as.character(format$id %||% "")[1L])
  known <- get0("builder_formats", inherits = TRUE)
  any(vapply(
    known %||% list(),
    function(entry) {
      isTRUE(entry$deprecated) && identical(tolower(entry$id), id)
    },
    logical(1)
  ))
}

## Labels shown under "Add files": readable, not deprecated, RDS first.
builder_advertised_format_labels <- function(
  formats = builder_available_formats()
) {
  formats <- Filter(
    function(format) {
      is.list(format) &&
        !identical(format$available, FALSE) &&
        !.builder_format_deprecated(format)
    },
    formats %||% list()
  )
  labels <- unique(toupper(vapply(
    formats,
    function(format) {
      as.character(format$label %||% format$id %||% "")[1L]
    },
    character(1)
  )))
  labels <- labels[!is.na(labels) & nzchar(labels)]
  c(labels[labels == "RDS"], sort(labels[labels != "RDS"]))
}

## A short notice for readable formats that are on their way out.
builder_deprecated_format_note_ui <- function(
  formats = builder_available_formats()
) {
  deprecated <- Filter(
    function(format) {
      is.list(format) &&
        !identical(format$available, FALSE) &&
        .builder_format_deprecated(format)
    },
    formats %||% list()
  )
  if (!length(deprecated)) {
    return(NULL)
  }
  labels <- unique(toupper(vapply(
    deprecated,
    function(format) as.character(format$label %||% format$id)[1L],
    character(1)
  )))
  replacements <- builder_advertised_format_labels(formats)
  shiny::tags$small(
    class = "builder-format-deprecated",
    paste0(
      paste(labels, collapse = " and "),
      " files are deprecated and support will end soon.",
      if (length(replacements)) {
        paste0(" Save as ", paste(replacements, collapse = " or "), ".")
      } else {
        ""
      }
    )
  )
}

## `content`: the file, recognised by its first bytes when they name a format
## we read (a qs2 file renamed to .rds); otherwise the name's extension decides
## (see builder_sniff_format()).
builder_path_format_capability <- function(
  path,
  capabilities = builder_cached_format_capabilities(),
  content = NULL
) {
  matches <- list()
  if (!is.null(content)) {
    sniffed <- builder_sniff_format(content)
    matches <- Filter(
      function(format) identical(format$id, sniffed),
      capabilities
    )
  }
  if (!length(matches)) {
    extension <- tolower(tools::file_ext(path %||% ""))
    matches <- Filter(
      function(format) {
        extension %in% tolower(format$extensions %||% character())
      },
      capabilities
    )
  }
  if (length(matches)) matches[[1L]] else NULL
}

## Recognise a dataset file by its first bytes, for files whose name carries no
## extension we read (a `targets` store object, a renamed download). Reads at
## most a few KB, never the whole file.
##
## Returns a builder_formats id, "hdf5" for an HDF5 file that is neither
## clearly AnnData nor MuData, or NULL.
builder_sniff_format <- function(path) {
  if (
    !is.character(path) ||
      length(path) != 1L ||
      is.na(path) ||
      !nzchar(path) ||
      !file.exists(path) ||
      dir.exists(path)
  ) {
    return(NULL)
  }
  head <- tryCatch(
    readBin(path, "raw", n = 2056L),
    error = function(error) raw()
  )
  starts <- function(bytes, at = 0L) {
    bytes <- as.raw(bytes)
    length(head) >= at + length(bytes) &&
      identical(head[at + seq_along(bytes)], bytes)
  }
  if (starts(c(0x50, 0x4b, 0x03, 0x04)) || starts(c(0x50, 0x4b, 0x05, 0x06))) {
    return("spatialdata")
  }
  if (starts(c(0x0b, 0x0e, 0x0a, 0xc1))) {
    return("qs2")
  }
  if (starts(c(0x0b, 0x0e, 0x0a, 0x0c))) {
    return("qs")
  }
  ## The HDF5 signature sits at 0 or, after a user block, at 512, 1024, ...
  hdf5 <- c(0x89, 0x48, 0x44, 0x46, 0x0d, 0x0a, 0x1a, 0x0a)
  if (
    any(vapply(c(0L, 512L, 1024L, 2048L), starts, logical(1), bytes = hdf5))
  ) {
    return(.builder_sniff_hdf5(path, head))
  }
  if (.builder_sniff_rds(path, head)) {
    return("rds")
  }
  NULL
}

## readRDS() reads gzip, bzip2, xz, zstd and uncompressed serializations;
## gzfile() decompresses all of them, so the first decompressed bytes must be
## an R serialization header: "X\n", "A\n" or "B\n" and format version 2 or 3.
## An ASCII save made on Windows starts "A\r\n".
.builder_sniff_rds <- function(path, head) {
  compressed <- list(
    c(0x1f, 0x8b),
    c(0x42, 0x5a, 0x68),
    c(0xfd, 0x37, 0x7a, 0x58, 0x5a, 0x00),
    c(0x28, 0xb5, 0x2f, 0xfd)
  )
  plain <- list(
    c(0x58, 0x0a),
    c(0x41, 0x0a),
    c(0x41, 0x0d, 0x0a),
    c(0x42, 0x0a)
  )
  starts <- function(bytes) {
    bytes <- as.raw(bytes)
    length(head) >= length(bytes) &&
      identical(head[seq_along(bytes)], bytes)
  }
  if (!any(vapply(c(compressed, plain), starts, logical(1)))) {
    return(FALSE)
  }
  connection <- tryCatch(gzfile(path, "rb"), error = function(error) NULL)
  if (is.null(connection)) {
    return(FALSE)
  }
  header <- tryCatch(
    suppressWarnings(readBin(connection, "raw", n = 7L)),
    error = function(error) raw()
  )
  close(connection)
  if (length(header) < 4L) {
    return(FALSE)
  }
  crlf <- header[[1L]] == as.raw(0x41) &&
    header[[2L]] == as.raw(0x0d) &&
    header[[3L]] == as.raw(0x0a)
  if (header[[2L]] != as.raw(0x0a) && !crlf) {
    return(FALSE)
  }
  version <- switch(
    rawToChar(header[1L]),
    X = if (length(header) >= 6L) as.integer(header[[6L]]) else NA_integer_,
    B = as.integer(header[[3L]]),
    A = suppressWarnings(as.integer(rawToChar(header[if (crlf) 4L else 3L]))),
    NA_integer_
  )
  isTRUE(version %in% c(2L, 3L))
}

## MuData writes "MuData (format-version=...)" into the HDF5 user block and
## keeps its modalities under a top-level `mod` group; AnnData has `X`/`obs`.
## Listing the top-level groups reads only the file's root metadata.
.builder_sniff_hdf5 <- function(path, head) {
  if (identical(head[seq_len(min(6L, length(head)))], charToRaw("MuData"))) {
    return("h5mu")
  }
  if (!requireNamespace("rhdf5", quietly = TRUE)) {
    return("hdf5")
  }
  top <- tryCatch(
    as.character(
      rhdf5::h5ls(path, recursive = FALSE, datasetinfo = FALSE)$name
    ),
    error = function(error) character()
  )
  if ("mod" %in% top) {
    return("h5mu")
  }
  if (all(c("obs", "var") %in% top)) {
    return("h5ad")
  }
  "hdf5"
}

## Which other HDF5 layout a file has, from its top two levels: "loom",
## "h5seurat", "10x" (Cell Ranger .h5) or NULL.
.builder_hdf5_kind <- function(path) {
  if (!requireNamespace("rhdf5", quietly = TRUE)) {
    return(NULL)
  }
  listing <- tryCatch(
    rhdf5::h5ls(path, recursive = 2L, datasetinfo = FALSE),
    error = function(error) NULL
  )
  if (!is.data.frame(listing)) {
    return(NULL)
  }
  top <- listing$name[listing$group == "/"]
  if (all(c("matrix", "row_attrs", "col_attrs") %in% top)) {
    return("loom")
  }
  if ("assays" %in% top && any(c("cell.names", "meta.data") %in% top)) {
    return("h5seurat")
  }
  if ("barcodes" %in% listing$name[listing$group != "/"]) {
    return("10x")
  }
  NULL
}

## Why a file with no readable extension could not be recognised either.
builder_unrecognised_format_message <- function(name, path = NULL) {
  name <- basename(as.character(name %||% "This file")[[1L]])
  if (identical(builder_sniff_format(path), "hdf5")) {
    advice <- switch(
      .builder_hdf5_kind(path) %||% "",
      loom = paste0(
        " is a loom file, which the Builder does not read. Convert it to a ",
        "Seurat object (for example with SeuratDisk) and save that as .rds."
      ),
      h5seurat = paste0(
        " is an h5Seurat file, which the Builder does not read. Load it with ",
        "SeuratDisk::LoadH5Seurat() and save the object as .rds."
      ),
      `10x` = paste0(
        " is a 10x Genomics count matrix (.h5), which the Builder does not ",
        "read. Load it with Seurat::Read10X_h5(), make a Seurat object and ",
        "save it as .rds."
      ),
      paste0(
        " is an HDF5 file, but its content does not show whether it holds ",
        "AnnData or MuData. Save it with the .h5ad or .h5mu extension."
      )
    )
    return(paste0(name, advice))
  }
  formats <- Filter(
    function(format) !isTRUE(format$deprecated),
    builder_formats
  )
  labels <- vapply(
    formats,
    function(format) gsub("[()]", "", format$label),
    character(1)
  )
  extensions <- paste0(
    ".",
    unique(unlist(lapply(formats, `[[`, "extensions")))
  )
  extension <- tools::file_ext(name)
  paste0(
    name,
    if (nzchar(extension)) {
      paste0(" has an unsupported .", extension, " extension")
    } else {
      " has no file extension"
    },
    " and its content is not a supported format (",
    paste(labels, collapse = ", "),
    "). Save it with one of these extensions: ",
    paste(extensions, collapse = ", "),
    "."
  )
}

#' Pick the format for a path: by content when its first bytes name a format
#' we read (a qs2 file renamed to .rds), else by extension.
#'
#' @return The format entry, or `NULL` when neither the extension nor the
#'   file's first bytes are a format we read.
builder_match_format <- function(path) {
  sniffed <- builder_sniff_format(path)
  for (f in builder_formats) {
    if (identical(f$id, sniffed)) {
      return(f)
    }
  }
  ext <- tolower(tools::file_ext(path))
  for (f in builder_formats) {
    if (ext %in% f$extensions) {
      return(f)
    }
  }
  NULL
}

#' Read a serialised object, choosing the reader by file extension or, when
#' the name has none we read, by the file's content.
#'
#' @param path Path to the file.
#'
#' @return A list with `object` on success, or `error` with a sentence saying
#'   what went wrong. Never throws: the caller is a page, not a script.
## An h5ad file at least this large is opened without its expression matrices
## (`read_metadata`); the Build reads it in full when it needs them. 1 GiB by
## default; Inf turns it off.
.builder_metadata_only_bytes <- function() {
  value <- suppressWarnings(as.numeric(getOption(
    "cerebro.builder.h5ad_metadata_only_bytes",
    2^30
  )))
  if (length(value) != 1L || is.na(value) || value < 0) 2^30 else value
}

## Upgrade legacy Seurat @images entries (for example SlideSeq objects saved
## under older SeuratObject releases missing the `misc` slot) via the official
## SeuratObject::UpdateSlots() path. If an image still fails S4 validation,
## isolate it in memory and record what was repaired or dropped without
## modifying the source file on disk.
builder_normalize_legacy_seurat_images <- function(object) {
  if (!inherits(object, "Seurat")) {
    return(list(
      object = object,
      repaired = character(),
      dropped = character(),
      dropped_reasons = list()
    ))
  }
  images <- tryCatch(methods::slot(object, "images"), error = function(e) list())
  if (!is.list(images) || !length(images)) {
    return(list(
      object = object,
      repaired = character(),
      dropped = character(),
      dropped_reasons = list()
    ))
  }
  repaired <- character()
  dropped <- character()
  dropped_reasons <- list()
  img_names <- names(images)
  if (is.null(img_names)) {
    img_names <- paste0("image_", seq_along(images))
  }
  keep_idx <- rep(TRUE, length(images))
  for (i in seq_along(images)) {
    nm <- img_names[[i]]
    img <- images[[i]]
    validity <- tryCatch(
      methods::validObject(img, test = TRUE),
      error = function(error) conditionMessage(error)
    )
    if (isTRUE(validity)) {
      next
    }
    upgraded <- tryCatch(
      suppressWarnings(SeuratObject::UpdateSlots(img)),
      error = function(error) error
    )
    upgraded_valid <- if (inherits(upgraded, "error")) {
      conditionMessage(upgraded)
    } else {
      tryCatch(
        methods::validObject(upgraded, test = TRUE),
        error = function(error) conditionMessage(error)
      )
    }
    if (isTRUE(upgraded_valid)) {
      images[[i]] <- upgraded
      repaired <- c(repaired, nm)
    } else {
      keep_idx[[i]] <- FALSE
      dropped <- c(dropped, nm)
      dropped_reasons[[nm]] <- paste(as.character(upgraded_valid), collapse = "; ")
    }
  }
  if (length(repaired) || length(dropped)) {
    object@images <- images[keep_idx]
    attr(object, "builder_image_normalization") <- list(
      repaired = repaired,
      dropped = dropped,
      dropped_reasons = dropped_reasons
    )
  }
  list(
    object = object,
    repaired = repaired,
    dropped = dropped,
    dropped_reasons = dropped_reasons
  )
}

builder_read_object <- function(path, metadata_only = NA) {
  if (!nzchar(path) || !file.exists(path)) {
    return(list(error = "File not found."))
  }
  if (dir.exists(path)) {
    return(list(error = "This path is a directory, not a file."))
  }
  if (!identical(unname(file.access(path, 4L)), 0L)) {
    return(list(
      error = paste0(
        "The file cannot be opened for reading. Check that this account may ",
        "read it."
      )
    ))
  }

  fmt <- builder_match_format(path)
  if (is.null(fmt)) {
    return(list(error = builder_unrecognised_format_message(path, path)))
  }

  if (!is.null(fmt$package) && !requireNamespace(fmt$package, quietly = TRUE)) {
    return(list(
      error = paste0(
        "Reading ",
        fmt$label,
        " files requires the ",
        fmt$package,
        " package. Run install.packages(\"",
        fmt$package,
        "\") or save the object as .rds first."
      )
    ))
  }

  use_metadata <- is.function(fmt$read_metadata) &&
    (isTRUE(metadata_only) ||
      (is.na(metadata_only) &&
        isTRUE(file.size(path) >= .builder_metadata_only_bytes())))
  obj <- if (use_metadata) {
    ## A layout the metadata-only read cannot stand in for is read in full.
    tryCatch(
      fmt$read_metadata(path),
      cerebro_h5ad_metadata_ineligible = function(condition) NULL,
      error = function(error) {
        structure(list(error), class = "try-error", condition = error)
      }
    )
  }
  if (is.null(obj)) {
    ## If the user picked an official Trekker ConfPositioned RDS and the
    ## companion Location CSV sits beside it, ingest the full Trekker bundle
    ## into a unified Seurat object automatically.
    bn <- basename(path)
    if (
      identical(fmt$id, "rds") &&
        grepl("_ConfPositioned_seurat_spatial\\.rds$", bn) &&
        file.exists(file.path(
          dirname(path),
          paste0(sub("_ConfPositioned_seurat_spatial\\.rds$", "", bn), "_Location_ConfPositionedNuclei.csv")
        ))
    ) {
      importer <- tryCatch(
        .builder_io_package_function("importTrekkerOutputToSeurat"),
        error = function(e) NULL
      )
      if (is.function(importer)) {
        prefix <- sub("_ConfPositioned_seurat_spatial\\.rds$", "", bn)
        obj <- try(
          importer(dirname(path), sample_prefix = prefix, normalize_rna = FALSE),
          silent = TRUE
        )
      }
    }
  }
  if (is.null(obj)) {
    obj <- try(fmt$read(path), silent = TRUE)
  }
  if (inherits(obj, "try-error")) {
    reason <- conditionMessage(attr(obj, "condition"))
    ## readRDS() says only "error reading from connection" when the file
    ## is empty or stops early.
    if (identical(unname(file.size(path)), 0)) {
      return(list(error = "The file is empty (0 bytes)."))
    }
    if (grepl("error reading from connection", reason, fixed = TRUE)) {
      reason <- paste0(
        "the file ends early. It looks truncated, for example by an ",
        "incomplete copy or download."
      )
    }
    return(list(
      error = paste0("Could not read with ", fmt$label, ": ", reason)
    ))
  }
  converted <- FALSE
  if (methods::is(obj, "SingleCellExperiment")) {
    converted <- TRUE
    ## Everything downstream is Seurat-shaped; a SingleCellExperiment enters
    ## through this one conversion and keeps its results in @misc.
    .builder_io_require_package()
    obj <- try(
      convertSCEToSeurat(
        obj,
        extra_features = builder_extra_feature_names(obj)
      ),
      silent = TRUE
    )
    if (inherits(obj, "try-error")) {
      return(list(
        error = paste0(
          "Could not convert the SingleCellExperiment: ",
          conditionMessage(attr(obj, "condition"))
        )
      ))
    }
  }
  if (!inherits(obj, "Seurat")) {
    if (is.list(obj) && !is.object(obj) && length(obj)) {
      seurat <- sum(vapply(obj, inherits, logical(1), what = "Seurat"))
      return(list(
        error = paste0(
          "The file contains a list of ",
          length(obj),
          if (seurat == length(obj)) " Seurat object" else " object",
          if (length(obj) > 1L) "s",
          ", not one Seurat object. The Builder reads one Seurat object per ",
          "file: save each object to its own file and add those files."
        )
      ))
    }
    return(list(
      error = paste0(
        "The file contains a ",
        class(obj)[1],
        " object, not a Seurat object."
      )
    ))
  }
  ## Normalize legacy Seurat @images entries via official SeuratObject upgrade
  ## before downstream inspection, Visium conversion, or region subsetting.
  if (length(obj@images)) {
    normalized <- builder_normalize_legacy_seurat_images(obj)
    obj <- normalized$object
  }
  ## A Visium slice read by Seurat enters as the sections of the other sources.
  if (length(obj@images)) {
    .builder_io_require_package()
    visium <- any(vapply(
      obj@images,
      .builder_io_package_function(".isSeuratVisiumImage"),
      logical(1)
    ))
    if (visium) {
      obj <- .builder_io_package_function(".seuratVisiumToSections")(obj)
      converted <- TRUE
    }
  }
  list(object = obj, format = fmt$label, converted = converted)
}

## ---------------------------------------------------------------------------
## Example data, so the tool can be tried before anyone has a file to hand
## ---------------------------------------------------------------------------

.builder_example_path <- function(relative) {
  root <- .builder_example_inst_root
  source_root <- Sys.getenv("CEREBRO_PACKAGE_SOURCE", unset = "")
  if (!nzchar(root) && nzchar(source_root)) {
    candidate <- file.path(source_root, "inst")
    if (dir.exists(candidate)) {
      root <- candidate
    }
  }
  if (!nzchar(root)) {
    root <- system.file(package = "CerebroNexus")
  }
  if (!nzchar(root)) {
    return("")
  }
  root <- normalizePath(root, winslash = "/", mustWork = TRUE)
  path <- file.path(root, relative)
  if (!file.exists(path) && !dir.exists(path)) {
    return("")
  }
  path <- normalizePath(path, winslash = "/", mustWork = TRUE)
  inside <- identical(path, root) ||
    startsWith(path, paste0(root, "/"))
  if (!inside) "" else path
}


#' Construct one immutable Builder example catalog record.
builder_example_record <- function(
  id,
  label,
  detail,
  provenance,
  serialized_path,
  make = NULL,
  expected_manifest = character(),
  expected_dispositions = character(),
  expected_pages = character(),
  expected_supporting_content = character(),
  histology_images = list(),
  gallery_visible = TRUE,
  fetch = NULL
) {
  require_string <- function(value, name, nonempty = TRUE) {
    valid <- is.character(value) && length(value) == 1L && !is.na(value)
    if (isTRUE(nonempty)) {
      valid <- valid && nzchar(value)
    }
    if (!valid) {
      qualifier <- if (isTRUE(nonempty)) "a non-empty" else "a single"
      stop("`", name, "` must be ", qualifier, " string.", call. = FALSE)
    }
  }
  for (name in c("id", "label", "detail", "provenance")) {
    require_string(get(name), name)
  }
  allowed_provenance <- c("real", "synthetic")
  if (!(provenance %in% allowed_provenance)) {
    stop(
      "`provenance` must be one of: ",
      paste(allowed_provenance, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  require_string(serialized_path, "serialized_path", nonempty = FALSE)
  if (
    !is.character(expected_manifest) ||
      anyNA(expected_manifest) ||
      any(!nzchar(expected_manifest)) ||
      anyDuplicated(expected_manifest) > 0L ||
      !is.null(names(expected_manifest))
  ) {
    stop(
      "`expected_manifest` must contain unique non-empty strings without names.",
      call. = FALSE
    )
  }
  disposition_names <- names(expected_dispositions)
  if (
    length(expected_dispositions) > 0L &&
      (is.null(disposition_names) ||
        anyNA(disposition_names) ||
        any(!nzchar(disposition_names)) ||
        anyDuplicated(disposition_names) > 0L)
  ) {
    stop(
      "Use named `expected_dispositions` with unique non-empty names.",
      call. = FALSE
    )
  }
  allowed_dispositions <- c("preserved", "converted")
  if (
    !is.character(expected_dispositions) ||
      anyNA(expected_dispositions) ||
      any(!nzchar(expected_dispositions)) ||
      any(!(expected_dispositions %in% allowed_dispositions))
  ) {
    stop(
      "`expected_dispositions` must use only: ",
      paste(allowed_dispositions, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  if (!identical(expected_manifest, disposition_names %||% character())) {
    stop(
      "`expected_manifest` must exactly match disposition names.",
      call. = FALSE
    )
  }
  for (name in c("expected_pages", "expected_supporting_content")) {
    value <- get(name)
    if (
      !is.character(value) ||
        anyNA(value) ||
        any(!nzchar(value)) ||
        anyDuplicated(value) > 0L ||
        !is.null(names(value))
    ) {
      stop(
        "`",
        name,
        "` must contain unique non-empty strings without names.",
        call. = FALSE
      )
    }
  }
  if (
    !is.list(histology_images) ||
      (length(histology_images) &&
        (is.null(names(histology_images)) ||
          anyNA(names(histology_images)) ||
          any(!nzchar(names(histology_images))) ||
          anyDuplicated(names(histology_images)) > 0L))
  ) {
    stop(
      "`histology_images` must be a named list with unique non-empty IDs.",
      call. = FALSE
    )
  }
  for (image_id in names(histology_images)) {
    image <- histology_images[[image_id]]
    required <- c("id", "label", "stain", "path", "section_id", "fov_ids")
    if (!is.list(image) || !all(required %in% names(image))) {
      stop(
        "`histology_images` entries must declare id, label, stain, path, ",
        "section_id, and fov_ids.",
        call. = FALSE
      )
    }
    if (!identical(image$id, image_id)) {
      stop(
        "`histology_images` entry IDs must match their list names.",
        call. = FALSE
      )
    }
    for (name in c("id", "label", "stain", "path", "section_id")) {
      require_string(image[[name]], paste0("histology_images$", name))
    }
    if (
      !is.character(image$fov_ids) ||
        !length(image$fov_ids) ||
        anyNA(image$fov_ids) ||
        any(!nzchar(image$fov_ids)) ||
        anyDuplicated(image$fov_ids) > 0L
    ) {
      stop(
        "`histology_images` entries must declare unique non-empty `fov_ids`.",
        call. = FALSE
      )
    }
    if (!image$path %in% expected_supporting_content) {
      stop(
        "Each `histology_images` path must appear in ",
        "`expected_supporting_content`.",
        call. = FALSE
      )
    }
  }
  if (
    !is.logical(gallery_visible) ||
      length(gallery_visible) != 1L ||
      is.na(gallery_visible)
  ) {
    stop("`gallery_visible` must be TRUE or FALSE.", call. = FALSE)
  }
  if (is.null(make)) {
    make <- local({
      path <- serialized_path
      function() {
        ## An example that is not in the package is downloaded on first use.
        if (nzchar(path) && !file.exists(path) && is.function(fetch)) {
          failure <- fetch()
          if (!is.null(failure)) {
            return(list(error = failure))
          }
        }
        if (!nzchar(path) || !file.exists(path)) {
          return(list(error = "The package example object was not found."))
        }
        # A saved Project keeps a copy of this file, so its content hash is
        # the source identity a dataset cache built from the example records.
        source_md5 <- unname(tools::md5sum(path))
        loaded <- builder_read_object(path)
        if (!is.null(loaded$error)) {
          return(loaded)
        }
        loaded$format <- "Built-in example"
        loaded$source_file <- basename(path)
        loaded$source_md5 <- source_md5
        loaded
      }
    })
  }
  if (!is.function(make)) {
    stop("`make` must be a function.", call. = FALSE)
  }
  list(
    id = id,
    label = label,
    detail = detail,
    provenance = provenance,
    make = make,
    serialized_path = serialized_path,
    expected_manifest = expected_manifest,
    expected_dispositions = expected_dispositions,
    expected_pages = expected_pages,
    expected_supporting_content = expected_supporting_content,
    histology_images = histology_images,
    gallery_visible = gallery_visible
  )
}

#' Stable, offline examples covering every Builder content family.
builder_example_catalog <- function() {
  fixture <- function(...) {
    .builder_example_path(
      file.path("builder", "fixtures", ...)
    )
  }
  ## The Trekker and Visium examples are not in the CRAN package. Their files
  ## are downloaded into the user cache the first time the example is loaded.
  downloadable <- function(...) {
    path <- fixture(...)
    if (nzchar(path)) {
      return(path)
    }
    get(".demoDataPath", envir = asNamespace("CerebroNexus"))(
      file.path("builder", "fixtures", ...)
    )
  }
  download <- function(label, directory) {
    function() {
      .builder_io_require_package()
      namespace <- asNamespace("CerebroNexus")
      tryCatch(
        {
          namespace$.demoDataFetch(
            namespace$.demoDataFiles(file.path(
              "builder",
              "fixtures",
              directory
            )),
            quiet = TRUE
          )
          NULL
        },
        error = function(error) {
          paste0(
            "The ",
            label,
            " is downloaded on first use and the download failed: ",
            conditionMessage(error),
            " The other examples still work."
          )
        }
      )
    }
  }
  core <- function(reductions = "umap", groups = "preserved") {
    values <- stats::setNames(
      rep("preserved", 5L + length(reductions)),
      c(
        "dataset_identity",
        "expression",
        "metadata",
        "groups",
        paste0("reduction:", reductions),
        "projection"
      )
    )
    values[["groups"]] <- groups
    values
  }
  with_content <- function(core_dispositions, ...) {
    c(core_dispositions, unlist(list(...), use.names = TRUE))
  }
  record <- function(..., expected_dispositions = character()) {
    expected_dispositions <- c(
      expected_dispositions,
      metadata_policy = "preserved"
    )
    builder_example_record(
      ...,
      expected_manifest = names(expected_dispositions),
      expected_dispositions = expected_dispositions
    )
  }
  histology_images <- list(
    section_a_1_he = list(
      id = "section_a_1_he",
      label = "H&E",
      stain = "H&E",
      path = "section_a_1_he.png",
      section_id = "section_a_1",
      fov_ids = "section_a_1_fov_1"
    ),
    section_a_1_dapi = list(
      id = "section_a_1_dapi",
      label = "DAPI",
      stain = "DAPI",
      path = "section_a_1_dapi.png",
      section_id = "section_a_1",
      fov_ids = "section_a_1_fov_1"
    ),
    section_a_2_he = list(
      id = "section_a_2_he",
      label = "H&E",
      stain = "H&E",
      path = "section_a_2_he.png",
      section_id = "section_a_2",
      fov_ids = "section_a_2_fov_1"
    ),
    section_a_2_dapi = list(
      id = "section_a_2_dapi",
      label = "DAPI",
      stain = "DAPI",
      path = "section_a_2_dapi.png",
      section_id = "section_a_2",
      fov_ids = "section_a_2_fov_1"
    ),
    section_b_1_he = list(
      id = "section_b_1_he",
      label = "H&E",
      stain = "H&E",
      path = "section_b_1_he.png",
      section_id = "section_b_1",
      fov_ids = "section_b_1_fov_1"
    ),
    section_b_1_if = list(
      id = "section_b_1_if",
      label = "IF",
      stain = "IF",
      path = "section_b_1_if.jpg",
      section_id = "section_b_1",
      fov_ids = "section_b_1_fov_1"
    ),
    section_b_1_pas = list(
      id = "section_b_1_pas",
      label = "PAS",
      stain = "PAS",
      path = "section_b_1_pas.png",
      section_id = "section_b_1",
      fov_ids = "section_b_1_fov_1"
    )
  )
  trekker_histology_images <- lapply(seq_len(4L), function(index) {
    id <- sprintf("tissue_%02d_he", index)
    list(
      id = id,
      label = paste("Tissue", index, "H&E"),
      stain = "H&E",
      path = paste0(id, ".jpg"),
      section_id = "slice1",
      fov_ids = "slice1"
    )
  })
  names(trekker_histology_images) <- vapply(
    trekker_histology_images,
    `[[`,
    character(1),
    "id"
  )
  alignment_histology_images <- list(
    visium_breast_cancer_he = list(
      id = "visium_breast_cancer_he",
      label = "H&E",
      stain = "H&E",
      path = "visium_breast_cancer_he.jpg",
      section_id = "visium_breast",
      fov_ids = "visium_breast"
    )
  )
  complete_viewer_data <- record(
    "complete_viewer_data",
    "Complete Viewer demo",
    paste(
      "A synthetic Seurat demo for exploring Builder, with projections,",
      "Spatial sections, Trekker, and supported attachments"
    ),
    "synthetic",
    fixture("complete_viewer", "complete_viewer_data.rds"),
    expected_dispositions = with_content(
      core(c("pca", "umap", "tsne")),
      marker_genes = "preserved",
      most_expressed_genes = "preserved",
      mean_expression = "preserved",
      enriched_pathways = "preserved",
      trajectory = "preserved",
      gene_lists = "preserved",
      extra_material = "preserved",
      immune_repertoire = "preserved",
      hla_tcr_motifs = "preserved",
      hla = "preserved",
      spatial = "preserved",
      trekker = "preserved"
    ),
    expected_pages = c(
      "marker_genes",
      "most_expressed_genes",
      "enriched_pathways",
      "extra_material",
      "immune_repertoire",
      "trajectory",
      "spatial",
      "trekker",
      "hla_tcr_motifs"
    ),
    expected_supporting_content = c(
      "marker_t_cells.csv",
      "marker_b_cells.tsv",
      "marker_panels.xlsx",
      "supplementary_clinical.csv",
      "supplementary_tables.xlsx",
      unname(vapply(
        histology_images,
        `[[`,
        character(1),
        "path"
      ))
    ),
    histology_images = histology_images,
    gallery_visible = FALSE
  )
  trekker_spatial <- record(
    "trekker_spatial",
    "Trekker spatial demo",
    paste(
      "A synthetic four-tissue Trekker-style Seurat object with a SlideSeq",
      "spatial section and four H&E images"
    ),
    "synthetic",
    downloadable("trekker_spatial", "trekker_4_tissues.qs2"),
    expected_dispositions = with_content(
      core(c("pca", "umap", "SPATIAL")),
      spatial = "preserved"
    ),
    expected_pages = "spatial",
    expected_supporting_content = unname(vapply(
      trekker_histology_images,
      `[[`,
      character(1),
      "path"
    )),
    histology_images = trekker_histology_images,
    fetch = download("Trekker spatial demo", "trekker_spatial"),
    gallery_visible = FALSE
  )
  spatial_alignment <- record(
    "spatial_alignment",
    "Visium breast cancer demo",
    paste(
      "A crop of a real 10x Visium breast cancer section (405 spots,",
      "300 genes) with its H&E image, aligned automatically.",
      "Data: 10x Genomics, CC BY 4.0"
    ),
    "real",
    downloadable("spatial_alignment", "visium_breast_cancer.rds"),
    expected_dispositions = with_content(
      core("umap"),
      spatial = "preserved"
    ),
    expected_pages = "spatial",
    expected_supporting_content = "visium_breast_cancer_he.jpg",
    histology_images = alignment_histology_images,
    fetch = download("Visium breast cancer demo", "spatial_alignment")
  )
  xenium_histology_images <- list(
    xenium_mouse_brain_dapi = list(
      id = "xenium_mouse_brain_dapi",
      label = "DAPI",
      stain = "DAPI",
      path = "xenium_mouse_brain_dapi.png",
      section_id = "fov",
      fov_ids = "fov"
    )
  )
  xenium_mouse_brain <- record(
    "xenium_mouse_brain",
    "Xenium mouse brain demo",
    paste(
      "A real 10x Xenium mouse brain section (2,000 cells, 248 genes)",
      "read with Seurat's LoadXenium, with its DAPI image, aligned",
      "automatically. Data: 10x Genomics, CC BY 4.0"
    ),
    "real",
    downloadable("xenium_mouse_brain", "xenium_mouse_brain.rds"),
    expected_dispositions = with_content(
      core(c("pca", "umap")),
      spatial = "preserved"
    ),
    expected_pages = "spatial",
    expected_supporting_content = "xenium_mouse_brain_dapi.png",
    histology_images = xenium_histology_images,
    fetch = download("Xenium mouse brain demo", "xenium_mouse_brain")
  )
  pbmc_tcr_bcr <- record(
    "pbmc_tcr_bcr",
    "PBMC with TCR and BCR demo",
    paste(
      "A real 10x 5' PBMC data set (1,000 cells, 2,000 variable genes) with",
      "the TCR and BCR of the same cells in the metadata, as scRepertoire",
      "writes them. Data: 10x Genomics, CC BY 4.0"
    ),
    "real",
    downloadable("pbmc_tcr_bcr", "pbmc_tcr_bcr.rds"),
    ## The groups and the scRepertoire columns are converted to the Viewer's
    ## own forms (the receptors become the Immune Repertoire tables).
    expected_dispositions = with_content(
      core(c("pca", "umap"), groups = "converted"),
      immune_repertoire = "converted",
      hla_tcr_motifs = "converted"
    ),
    expected_pages = c("immune_repertoire", "hla_tcr_motifs"),
    fetch = download("PBMC with TCR and BCR demo", "pbmc_tcr_bcr")
  )
  list(
    complete_viewer_data = complete_viewer_data,
    trekker_spatial = trekker_spatial,
    spatial_alignment = spatial_alignment,
    xenium_mouse_brain = xenium_mouse_brain,
    pbmc_tcr_bcr = pbmc_tcr_bcr
  )
}

#' Attach the picture of a gallery example to its Spatial section, aligned.
#'
#' `bounds` is the extent of the picture in the coordinates of the cells, or
#' NULL when the cells are positioned in the picture's own pixels.
builder_example_picture_entry <- function(
  entry,
  record,
  object,
  section,
  image_id,
  stain,
  appearance,
  bounds = NULL,
  images = NULL
) {
  available_sections <- if (is.null(images)) {
    if (methods::is(object, "Seurat")) SeuratObject::Images(object) else character()
  } else {
    as.character(images)
  }
  if (
    !is.list(entry) ||
      !is.list(entry$settings) ||
      !section %in% available_sections
  ) {
    stop(
      "The ",
      record$label,
      " could not be configured.",
      call. = FALSE
    )
  }
  image_path <- file.path(
    dirname(record$serialized_path),
    record$histology_images[[image_id]]$path
  )
  image <- builder_read_image(image_path, basename(image_path))
  if (!is.null(image$error)) {
    stop(image$error, call. = FALSE)
  }
  if (is.null(bounds)) {
    bounds <- list(
      xmin = 0,
      xmax = as.numeric(image$source_dimensions[[1L]]),
      ymin = 0,
      ymax = as.numeric(image$source_dimensions[[2L]])
    )
  }
  parameters <- utils::modifyList(
    builder_alignment_defaults(),
    list(
      flip_y = TRUE,
      image_opacity = 0.9,
      point_opacity = appearance$point_opacity,
      point_size = appearance$point_size
    )
  )
  alignment <- builder_alignment_record(
    source = list(
      name = basename(image_path),
      type = image$mime,
      size = image$bytes
    ),
    base_bounds = builder_alignment_fit_bounds(
      bounds,
      image$source_dimensions
    ),
    parameters = parameters,
    section = list(id = section, kind = "spatial"),
    source_path = image$source_path
  )
  alignment$viewport_bounds <- bounds
  alignment$image_label <- stain
  facts <- intersect(
    names(image),
    c(
      "bytes",
      "width",
      "height",
      "source_width",
      "source_height",
      "extent_width",
      "extent_height",
      "display_width",
      "display_height",
      "source_content_md5"
    )
  )
  alignment[facts] <- image[facts]
  entry$settings$images <- stats::setNames(
    list(stats::setNames(list(alignment), stain)),
    section
  )
  entry$settings$spatial_point_appearance <- stats::setNames(
    list(appearance),
    section
  )
  entry
}

#' Apply non-image attachment presets for a gallery example.
builder_example_configure_entry <- function(entry, record, object = NULL, images = NULL) {
  example_id <- record$id %||% NULL
  if (identical(example_id, "spatial_alignment")) {
    ## The spot centres are the H&E crop's pixel positions (x = column,
    ## y = row), so the image covers exactly its own pixel extent (bounds
    ## NULL) and flipping y (image rows point down) registers it; no
    ## rotation, offset or scale.
    return(builder_example_picture_entry(
      entry,
      record,
      object,
      images = images,
      section = "visium_breast",
      image_id = "visium_breast_cancer_he",
      stain = "H&E",
      appearance = list(point_opacity = 0.6, point_size = 7)
    ))
  }
  if (identical(example_id, "xenium_mouse_brain")) {
    ## The cell positions are in microns, counted from the top left corner of
    ## the morphology image like its pixel rows, so the image covers
    ## 0 to its size in microns (5448.5 x 3538.55: 25,640 x 16,652 pixels of
    ## 0.2125 um, see data-raw/build_builder_real_fixtures.R) and flipping y
    ## registers it.
    return(builder_example_picture_entry(
      entry,
      record,
      object,
      images = images,
      section = "fov",
      image_id = "xenium_mouse_brain_dapi",
      stain = "DAPI",
      bounds = list(xmin = 0, xmax = 5448.5, ymin = 0, ymax = 3538.55),
      appearance = list(point_opacity = 0.7, point_size = 3)
    ))
  }
  if (!identical(example_id, "complete_viewer_data")) {
    return(entry)
  }
  if (
    !is.list(entry) ||
      !is.list(entry$settings) ||
      !methods::is(object, "Seurat")
  ) {
    stop("The complete Viewer example could not be configured.", call. = FALSE)
  }
  fixture_dir <- dirname(record$serialized_path)
  sidecars <- record$expected_supporting_content
  sidecars <- sidecars[grepl("^(marker_|supplementary_)", sidecars)]
  sidecars <- file.path(fixture_dir, sidecars)
  missing <- sidecars[!file.exists(sidecars)]
  if (length(missing)) {
    stop(
      "The complete Viewer example is missing bundled attachments: ",
      paste(basename(missing), collapse = ", "),
      call. = FALSE
    )
  }

  marker_paths <- sidecars[grepl("^marker_", basename(sidecars))]
  sources <- builder_marker_import_inventory(
    marker_paths,
    basename(marker_paths)
  )
  known_levels <- entry$levels$cell_type %||% levels(object$cell_type)
  draft <- builder_marker_import_new_draft(
    id = "fixture-marker-import",
    method = "Fixture sidecars",
    group = "cell_type",
    sources = sources,
    known_levels = known_levels,
    existing_methods = names(object@misc$marker_genes)
  )
  for (source in draft$sources) {
    value <- if (identical(source$mapping, "multiple")) {
      "cell_type"
    } else {
      source$cluster
    }
    draft <- builder_marker_import_confirm_source(
      draft,
      source$id,
      source$mapping,
      value
    )
  }
  if (!isTRUE(draft$validation$ready)) {
    stop("The bundled Marker gene tables could not be mapped.", call. = FALSE)
  }
  entry$settings$marker_imports <- list(fixture_sidecars = draft)
  entry$settings$analyses <- setdiff(
    entry$settings$analyses %||% character(),
    "marker_genes"
  )

  table_paths <- sidecars[grepl("^supplementary_", basename(sidecars))]
  table_records <- unname(unlist(
    lapply(table_paths, function(path) {
      filename <- basename(path)
      records <- builder_table_inventory(path, filename)
      if (!is.null(records$error)) {
        stop(records$error, call. = FALSE)
      }
      lapply(records, function(record) {
        record$file_name <- filename
        record$file_type <- toupper(tools::file_ext(filename))
        record$file_size <- as.numeric(file.info(path)$size[[1L]])
        record$source_path <- path
        record
      })
    }),
    recursive = FALSE
  ))
  tables <- builder_materialize_tables(table_records)
  names(tables) <- make.unique(vapply(tables, `[[`, character(1), "name"))
  entry$settings$tables <- tables
  entry$settings$cell_cycle_columns <- "Phase"
  entry$settings$included_trajectories <- list(monocle2 = "lineage")
  entry$settings$default_trajectory <- list(
    method = "monocle2",
    name = "lineage"
  )
  entry
}

builder_apply_example_import_preset <- function(
  entry,
  example_id,
  catalog = builder_example_catalog()
) {
  if (
    !is.character(example_id) ||
      length(example_id) != 1L ||
      is.na(example_id) ||
      !nzchar(example_id)
  ) {
    return(entry)
  }
  record <- catalog[[example_id]] %||% NULL
  if (!is.list(record) || !is.function(record$make)) {
    stop("The selected example is unavailable.", call. = FALSE)
  }
  if (!identical(example_id, "complete_viewer_data")) {
    ## The gallery examples only need to know which Spatial sections the
    ## imported profile already found. Reloading the Seurat object here was a
    ## second full decode of the same file (1.3 s for the Visium demo).
    return(builder_example_configure_entry(
      entry,
      record,
      images = entry$profile$images %||% character()
    ))
  }
  loaded <- record$make()
  if (!is.list(loaded) || !methods::is(loaded$object, "Seurat")) {
    stop("The selected example could not be loaded.", call. = FALSE)
  }
  builder_example_configure_entry(entry, record, loaded$object)
}

#' Static first-paint directory for the example picker.
builder_example_directory <- local({
  directory <- list(
    list(
      id = "example_datasets",
      label = "Load example datasets",
      detail = paste(
        "Try three real datasets: a 10x Visium breast cancer section, a 10x",
        "Xenium mouse brain section with its DAPI image, and 10x PBMC with TCR",
        "and BCR (all 10x Genomics, CC BY 4.0)."
      ),
      source = "builder/fixtures/spatial_alignment/visium_breast_cancer.rds",
      examples = list(
        list(id = "spatial_alignment", label = "Visium breast cancer demo"),
        list(id = "xenium_mouse_brain", label = "Xenium mouse brain demo"),
        list(id = "pbmc_tcr_bcr", label = "PBMC with TCR and BCR demo")
      )
    )
  )
  names(directory) <- vapply(directory, `[[`, character(1), "id")
  function() directory
})

#' Gallery projection of the stable example catalog.
builder_examples <- function() {
  lapply(
    Filter(
      function(record) isTRUE(record$gallery_visible),
      builder_example_catalog()
    ),
    function(record) record[c("id", "label", "detail", "make")]
  )
}
