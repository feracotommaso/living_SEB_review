# Copy to registry.local.psd1 (Git-ignored) and fill in the values received
# from the technician. Read by build_push.ps1 for -Push.
@{
  Registry = "<registry address>"
  Project  = "<your Harbor project>"
}
