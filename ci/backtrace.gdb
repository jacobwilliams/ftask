# gdb commands used by CI on Windows to get a backtrace of a crash:
#   gdb -batch -x ci/backtrace.gdb --args <program>
set pagination off
set print thread-events off
run
info threads
thread apply all bt
