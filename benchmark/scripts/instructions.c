// Count one single-threaded benchmark invocation, including its harness.
// Enable on exec so the child cannot start benchmarking before we attach.
#include <inttypes.h>
#include <linux/perf_event.h>
#include <stdio.h>
#include <sys/syscall.h>
#include <sys/wait.h>
#include <unistd.h>

int main(int argc, char **argv) {
    int ready[2];
    if (argc < 2 || pipe(ready) < 0)
        return 1;

    pid_t pid = fork();
    if (pid < 0)
        return 1;
    if (pid == 0) {
        close(ready[1]);
        char start;
        if (read(ready[0], &start, 1) != 1)
            _exit(1);
        close(ready[0]);
        if (!freopen("/dev/null", "w", stdout))
            _exit(1);
        execv(argv[1], argv + 1);
        perror("execv");
        _exit(1);
    }

    close(ready[0]);
    struct perf_event_attr event = {
        .size = sizeof(event),
        .type = PERF_TYPE_HARDWARE,
        .config = PERF_COUNT_HW_INSTRUCTIONS,
        .exclude_kernel = 1,
        .exclude_hv = 1,
        .disabled = 1,
        .enable_on_exec = 1,
        .read_format = PERF_FORMAT_TOTAL_TIME_ENABLED | PERF_FORMAT_TOTAL_TIME_RUNNING,
    };
    int fd = syscall(SYS_perf_event_open, &event, pid, -1, -1, 0);
    if (fd < 0) {
        perror("perf_event_open");
        close(ready[1]);
        waitpid(pid, NULL, 0);
        return 77;
    }
    if (write(ready[1], "x", 1) != 1)
        return 1;
    close(ready[1]);
    int status;
    if (waitpid(pid, &status, 0) != pid || !WIFEXITED(status) || WEXITSTATUS(status))
        return 1;

    // Reject multiplexed or unavailable counts instead of estimating missing events.
    uint64_t values[3];
    if (read(fd, values, sizeof(values)) != sizeof(values) ||
        !values[0] || !values[1] || values[1] != values[2])
        return 77;
    printf("%" PRIu64 "\n", values[0]);
    return 0;
}
