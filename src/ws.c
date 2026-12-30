/* One Responses connection. The parent owns JSON and the lifetime of the call. */
#include <curl/curl.h>
#include <poll.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <unistd.h>

static int
send_text(CURL *curl, curl_socket_t fd, const char *s, size_t len)
{
    struct pollfd p = { fd, POLLOUT, 0 };
    while (len) {
        size_t n;
        CURLcode rc = curl_ws_send(curl, s, len, &n, 0, CURLWS_TEXT);
        if (rc == CURLE_AGAIN) {
            if (poll(&p, 1, 30000) != 1 || !(p.revents & POLLOUT))
                return -1;
            continue;
        }
        if (rc != CURLE_OK || !n || n > len)
            return -1;
        s += n;
        len -= n;
    }
    return 0;
}

/* A single line in, one NUL-terminated message out. JSON can contain newlines. */
static int
relay(CURL *curl, curl_socket_t fd)
{
    struct pollfd p[] = { { fd, POLLIN, 0 }, { STDIN_FILENO, POLLIN, 0 } };
    char buf[16384], line[65536];
    size_t used = 0, total = 0;
    for (;;) {
        const struct curl_ws_frame *frame;
        size_t n;
        CURLcode rc = curl_ws_recv(curl, buf, sizeof(buf), &n, &frame);
        if (rc == CURLE_OK) {
            if (frame->flags & (CURLWS_PING | CURLWS_PONG))
                continue;
            if (!(frame->flags & CURLWS_TEXT) || memchr(buf, 0, n) ||
                (total += n) > 16 * 1024 * 1024 || fwrite(buf, 1, n, stdout) != n)
                return -1;
            if (!frame->bytesleft && !(frame->flags & CURLWS_CONT)) {
                if (putchar(0) == EOF || fflush(stdout) == EOF)
                    return -1;
                total = 0;
            }
        } else if (rc != CURLE_AGAIN)
            return -1;
        /* Drain buffered TLS data without starving the steering pipe. */
        if (poll(p, 2, rc == CURLE_AGAIN ? -1 : 0) < 0 ||
            (p[0].revents & (POLLERR | POLLNVAL)))
            return -1;
        if (p[1].revents) {
            ssize_t nr = read(STDIN_FILENO, line + used, sizeof(line) - used);
            if (nr <= 0)
                return nr ? -1 : 0;
            used += nr;
            if (line[used - 1] == '\n') {
                if (send_text(curl, fd, line, used - 1) < 0)
                    return -1;
                used = 0;
            } else if (used == sizeof(line))
                return -1;
        }
    }
}

static size_t
discard(char *data, size_t size, size_t count, void *arg)
{
    (void)data;
    (void)arg;
    return size * count;
}

int
main(int argc, char **argv)
{
    CURL *curl;
    struct curl_slist *headers = NULL;
    curl_socket_t fd;
    char line[16384], *request = NULL;
    struct stat st;
    FILE *fp;
    long status = 0;
    int result = 1;

    if (argc != 3 || curl_global_init(CURL_GLOBAL_DEFAULT) != CURLE_OK)
        return 1;
    curl = curl_easy_init();
    if (!curl || !(fp = fopen(argv[1], "r")))
        goto out;
    while (fgets(line, sizeof(line), fp)) {
        struct curl_slist *next;
        size_t n = strcspn(line, "\r\n");
        if (line[n] != '\n')
            goto out;
        line[n] = 0;
        if (!(next = curl_slist_append(headers, line)))
            goto out;
        headers = next;
    }
    if (ferror(fp) || fclose(fp) || !(fp = fopen(argv[2], "rb")) ||
        fstat(fileno(fp), &st) || !S_ISREG(st.st_mode) || st.st_size <= 0 ||
        st.st_size > 128 * 1024 * 1024 || !(request = malloc(st.st_size)) ||
        fread(request, st.st_size, 1, fp) != 1 || fclose(fp))
        goto out;
    if (curl_easy_setopt(curl, CURLOPT_URL, "wss://api.openai.com/v1/responses") ||
        curl_easy_setopt(curl, CURLOPT_HTTPHEADER, headers) ||
        curl_easy_setopt(curl, CURLOPT_WRITEFUNCTION, discard) ||
        curl_easy_setopt(curl, CURLOPT_TIMEOUT, 30L) ||
        curl_easy_setopt(curl, CURLOPT_CONNECT_ONLY, 2L))
        goto out;
    CURLcode rc = curl_easy_perform(curl);
    if (curl_easy_getinfo(curl, CURLINFO_RESPONSE_CODE, &status) != CURLE_OK)
        goto out;
    if (rc != CURLE_OK || status != 101) {
        if (status >= 400 && (printf("%ld%c", status, 0) < 0 || fflush(stdout)))
            goto out;
        goto out;
    }
    if (curl_easy_getinfo(curl, CURLINFO_ACTIVESOCKET, &fd) || fd == CURL_SOCKET_BAD ||
        fwrite("101", 1, 4, stdout) != 4 || fflush(stdout) ||
        send_text(curl, fd, request, st.st_size) < 0)
        goto out;
    free(request);
    request = NULL;
    result = relay(curl, fd) != 0;
out:
    free(request);
    curl_easy_cleanup(curl);
    curl_slist_free_all(headers);
    curl_global_cleanup();
    return result;
}
