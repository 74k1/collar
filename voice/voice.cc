#include <optional>
#include <algorithm>
#include <chrono>
#include <cmath>
#include <cstring>
#include <fcntl.h>
#include <fstream>
#include <future>
#include <iostream>
#include <poll.h>
#include <string>
#include <sys/wait.h>
#include <unistd.h>
#include <vector>
#include <sherpa-onnx/c-api/cxx-api.h>
#include <tinyasr.h>
#include <tinylid.h>

using namespace sherpa_onnx::cxx;
using namespace std::chrono;
constexpr int rate = 16000;

static std::vector<uint8_t> read_file_bytes(const char *path) {
    std::ifstream in(path, std::ios::binary | std::ios::ate);
    if (!in) throw std::runtime_error(std::string("Cannot open ") + path);
    auto sz = in.tellg();
    if (sz <= 0) throw std::runtime_error(std::string("Cannot read ") + path);
    std::vector<uint8_t> buf(static_cast<size_t>(sz));
    in.seekg(0);
    if (!in.read(reinterpret_cast<char *>(buf.data()), sz))
        throw std::runtime_error(std::string("Cannot read ") + path);
    return buf;
}

static void append_utf8(std::string &s, uint32_t cp) {
    if (cp < 0x80) {
        s.push_back(char(cp));
    } else if (cp < 0x800) {
        s.push_back(char(0xc0 | (cp >> 6)));
        s.push_back(char(0x80 | (cp & 0x3f)));
    } else if (cp < 0x10000) {
        s.push_back(char(0xe0 | (cp >> 12)));
        s.push_back(char(0x80 | ((cp >> 6) & 0x3f)));
        s.push_back(char(0x80 | (cp & 0x3f)));
    } else if (cp <= 0x10ffff) {
        s.push_back(char(0xf0 | (cp >> 18)));
        s.push_back(char(0x80 | ((cp >> 12) & 0x3f)));
        s.push_back(char(0x80 | ((cp >> 6) & 0x3f)));
        s.push_back(char(0x80 | (cp & 0x3f)));
    }
}

static int hex_val(char c) {
    if (c >= '0' && c <= '9') return c - '0';
    if (c >= 'a' && c <= 'f') return c - 'a' + 10;
    if (c >= 'A' && c <= 'F') return c - 'A' + 10;
    return -1;
}

static bool read_hex4(const char *&p, uint32_t &out) {
    uint32_t v = 0;
    for (int i = 0; i < 4; ++i) {
        int d = hex_val(p[i]);
        if (d < 0) return false;
        v = (v << 4) | uint32_t(d);
    }
    p += 4;
    out = v;
    return true;
}

static bool read_json_string(const char *&p, std::string &out) {
    if (*p != '"') return false;
    ++p;
    out.clear();
    while (*p && *p != '"') {
        if (*p != '\\') { out.push_back(*p++); continue; }
        ++p;
        switch (*p++) {
            case '"': out.push_back('"'); break;
            case '\\': out.push_back('\\'); break;
            case '/': out.push_back('/'); break;
            case 'b': out.push_back('\b'); break;
            case 'f': out.push_back('\f'); break;
            case 'n': out.push_back('\n'); break;
            case 'r': out.push_back('\r'); break;
            case 't': out.push_back('\t'); break;
            case 'u': {
                uint32_t cp = 0;
                if (!read_hex4(p, cp)) return false;
                if (cp >= 0xd800 && cp <= 0xdbff && p[0] == '\\' && p[1] == 'u') {
                    const char *q = p + 2;
                    uint32_t lo = 0;
                    if (read_hex4(q, lo) && lo >= 0xdc00 && lo <= 0xdfff) {
                        cp = 0x10000 + ((cp - 0xd800) << 10) + (lo - 0xdc00);
                        p = q;
                    }
                }
                append_utf8(out, cp);
                break;
            }
            default: return false;
        }
    }
    if (*p != '"') return false;
    ++p;
    return true;
}

static void skip_ws(const char *&p) {
    while (*p == ' ' || *p == '\t' || *p == '\r' || *p == '\n') ++p;
}

static bool skip_json_value(const char *&p) {
    skip_ws(p);
    if (*p == '"') {
        std::string dummy;
        return read_json_string(p, dummy);
    }
    if (*p == '{' || *p == '[') {
        char open = *p++, close = open == '{' ? '}' : ']';
        int depth = 1;
        while (*p && depth > 0) {
            if (*p == '"') {
                std::string dummy;
                if (!read_json_string(p, dummy)) return false;
            } else {
                if (*p == open) ++depth;
                else if (*p == close) --depth;
                ++p;
            }
        }
        return depth == 0;
    }
    const char *start = p;
    while (*p && *p != ',' && *p != '}' && *p != ']' &&
           *p != ' ' && *p != '\t' && *p != '\r' && *p != '\n') ++p;
    return p > start;
}

static void append_tinyasr_words(const char *json, std::string &out) {
    const char *p = json;
    skip_ws(p);
    if (*p != '[') throw std::runtime_error("Invalid TinyASR output");
    ++p;
    for (;;) {
        skip_ws(p);
        if (*p == ']') break;
        if (*p != '{') throw std::runtime_error("Invalid TinyASR output");
        ++p;
        std::string word;
        bool join = false;
        for (;;) {
            skip_ws(p);
            if (*p == '}') { ++p; break; }
            std::string key;
            if (!read_json_string(p, key)) throw std::runtime_error("Invalid TinyASR output");
            skip_ws(p);
            if (*p != ':') throw std::runtime_error("Invalid TinyASR output");
            ++p;
            skip_ws(p);
            if (key == "text") {
                if (!read_json_string(p, word)) throw std::runtime_error("Invalid TinyASR output");
            } else if (key == "join") {
                if (std::strncmp(p, "true", 4) == 0) { join = true; p += 4; }
                else if (std::strncmp(p, "false", 5) == 0) { join = false; p += 5; }
                else throw std::runtime_error("Invalid TinyASR output");
            } else {
                if (!skip_json_value(p)) throw std::runtime_error("Invalid TinyASR output");
            }
            skip_ws(p);
            if (*p == ',') { ++p; continue; }
            if (*p == '}') { ++p; break; }
            throw std::runtime_error("Invalid TinyASR output");
        }
        if (!word.empty()) {
            if (!out.empty() && !join) out.push_back(' ');
            out += word;
        }
        skip_ws(p);
        if (*p == ',') { ++p; continue; }
        if (*p == ']') break;
        throw std::runtime_error("Invalid TinyASR output");
    }
}

struct TinyASR {
    TinylidModel *lid = nullptr;
    tinyasr_models *asr = nullptr;
    std::string pack;

    ~TinyASR() {
        if (asr) tinyasr_free(asr);
        if (lid) tinylid_free(lid);
    }

    void ensure_lid() {
        if (lid) return;
        auto lid_bytes = read_file_bytes("tinyasr/tinylid.bin");
        auto vad_bytes = read_file_bytes("tinyasr/silero_vad.onnx");
        lid = tinylid_load(lid_bytes.data(), lid_bytes.size());
        if (!lid) throw std::runtime_error("Cannot load language detector");
        if (tinylid_set_vad(lid, vad_bytes.data(), vad_bytes.size()) != 0)
            throw std::runtime_error("Cannot load VAD model");
        tinylid_set_threads(lid, 4);
    }

    static const char *pack_for(const std::string &lang) {
        if (lang == "de") return "tinyasr/fr-de.tzf";
        if (lang == "bg") return "tinyasr/bg-sr-hr-bs-sl-mk.tzf";
        return "tinyasr/en-ru-uk.tzf";
    }

    void ensure_pack(const char *path) {
        if (asr && pack == path) return;
        if (asr) { tinyasr_free(asr); asr = nullptr; pack.clear(); }
        char err[256] = {};
        asr = tinyasr_load_file(path, "tinyasr/silero_vad.onnx", err, sizeof err);
        if (!asr) throw std::runtime_error(*err ? err : "Cannot load TinyASR model");
        tinyasr_set_threads(asr, 4);
        pack = path;
    }

    std::string transcribe(const std::vector<float> &samples, const char *hints, bool is_final) {
        ensure_lid();
        char lang[32] = {};
        float prob = 0.f;
        int found = tinylid_detect(lid, samples.data(), samples.size(),
                                   "en,de,bg,ru", lang, sizeof lang, &prob);
        if (found < 0) throw std::runtime_error("Language detection failed");
        if (found == 0) {
            if (!is_final) return "";
            std::strcpy(lang, "en");
        }
        ensure_pack(pack_for(lang));
        char err[256] = {};
        struct FileGuard {
            tinyasr_file *f;
            ~FileGuard() { if (f) tinyasr_file_free(f); }
        } fg{tinyasr_file_new(asr, lang, 0, err, sizeof err)};
        if (!fg.f) throw std::runtime_error(*err ? err : "Cannot start TinyASR transcription");
        if (*hints) {
            const char *sep = std::strchr(hints, '/');
            std::string title = sep ? std::string(hints, sep) : std::string(hints);
            std::string desc = sep ? std::string(sep + 1) : std::string();
            std::replace(desc.begin(), desc.end(), '/', ' ');
            tinyasr_file_set_context(fg.f, title.c_str(),
                                     desc.empty() ? nullptr : desc.c_str(), nullptr, 0.f);
        }
        tinyasr_file_push(fg.f, samples.data(), samples.size());
        tinyasr_file_finish(fg.f);
        std::string text;
        while (const char *chunk = tinyasr_file_next(fg.f)) {
            append_tinyasr_words(chunk, text);
        }
        return text;
    }
};

static OfflineRecognizer load(const std::string &engine, bool bias) {
    OfflineRecognizerConfig config;
    auto &m = config.model_config;
    m.num_threads = 4;
    if (engine == "moonshine") {
        std::string dir = "sherpa-onnx-moonshine-tiny-en-quantized-2026-02-27/";
        m.tokens = dir + "tokens.txt";
        m.moonshine.encoder = dir + "encoder_model.ort";
        m.moonshine.merged_decoder = dir + "decoder_model_merged.ort";
    } else if (engine == "whisper") {
        std::string base = "sherpa-onnx-whisper-tiny.en/tiny.en-";
        m.tokens = base + "tokens.txt";
        m.whisper.encoder = base + "encoder.int8.onnx";
        m.whisper.decoder = base + "decoder.int8.onnx";
        m.whisper.language = "en";
    } else {
        std::string dir = "sherpa-onnx-nemo-parakeet-tdt-0.6b-v2-int8/";
        m.tokens = dir + "tokens.txt";
        m.model_type = "nemo_transducer";
        if (bias) {
            config.decoding_method = "modified_beam_search";
            m.modeling_unit = "bpe";
            m.bpe_vocab = dir + "bpe.vocab";
        }
        m.transducer = {dir + "encoder.int8.onnx", dir + "decoder.int8.onnx",
                        dir + "joiner.int8.onnx"};
    }
    auto next = OfflineRecognizer::Create(config);
    if (!next.Get()) throw std::runtime_error("Cannot load speech model");
    return next;
}

struct Microphone {
    pid_t pid = -1;
    int fd = -1;
    void start(const char *target) {
        int p[2];
        if (pipe2(p,O_CLOEXEC)) throw std::runtime_error("pipe");
        pid = fork();
        if (pid==0) {
            if (dup2(p[1],1)<0) _exit(126);
            execlp("pw-record","pw-record","--raw","--rate=16000","--channels=1",
                   "--format=s16","--target",target,"-",nullptr);
            _exit(127);
        }
        if (close(p[1])) perror("close");
        fd = p[0];
        if (pid<0) throw std::runtime_error("fork");
    }
    void stop() {
        if (fd>=0 && close(fd)) perror("close");
        fd = -1;
        if (pid<=0) return;
        if (kill(pid,SIGKILL) && errno!=ESRCH) perror("kill");
        while (waitpid(pid,nullptr,0)<0) {
            if (errno==EINTR) continue;
            perror("waitpid"); break;
        }
        pid = -1;
    }
    ~Microphone() { stop(); }
};

static void send(const std::string &msg) {
    if (!(std::cout << msg << std::endl)) _exit(1);
}

// One utterance per process. Only the main thread touches the audio pipe.
int main(int argc, char **argv) try {
    if (argc != 3) return 2;
    const std::string engine = argv[1];
    bool meter = engine == "meter";
    if (!meter && engine != "whisper" && engine != "moonshine" && engine != "parakeet" && engine != "tinyasr") return 2;
    char hints[4096];
    for (size_t i=0; ; ++i) {
        if (i==sizeof hints || read(0, hints+i, 1)!=1) return 2;
        if (hints[i]=='\n') { hints[i]=0; break; }
    }
    Microphone mic;
    mic.start(argv[2]);
    auto start = steady_clock::now();
    size_t measured = 0;
    std::vector<float> audio;
    bool signal = false;
    std::optional<OfflineRecognizer> model;
    TinyASR tiny;
    std::future<std::string> result;
    size_t sent = 0;
    for (;;) {
        pollfd fds[] = {{0,POLLIN,0}, {mic.fd,POLLIN,0}};
        if (poll(fds,2,40)<0) {
            if (errno == EINTR) continue;
            throw std::runtime_error("Audio poll failed");
        }
        auto now = steady_clock::now();
        if (now-start > 35s) throw std::runtime_error("Microphone timed out");
        if (fds[0].revents) {
            char c;
            if (read(0,&c,1)!=1 || c!='.') return 0;
            mic.stop();
        }
        if (mic.fd>=0 && fds[1].revents) {
            int16_t buf[2048];
            auto n = read(mic.fd,buf,sizeof buf);
            if (n<0 && errno==EINTR) continue;
            if (n<=0 || n%2) throw std::runtime_error("Check PipeWire input");
            for (int i=0; i<n/2 && audio.size()<rate*30; ++i) {
                audio.push_back(buf[i]/32768.f);
                if (std::abs(audio.back())>0.002f) signal=true;
            }
            if (audio.size()==rate*30) mic.stop();
            // Each meter reading accounts for 32 ms of audio, regardless of pipe buffering.
            constexpr size_t frame = rate*32/1000;
            while (measured+frame<=audio.size()) {
                float sum=0;
                int cross=0;
                for (size_t i=measured; i<measured+frame; ++i) {
                    sum+=audio[i]*audio[i];
                    if (i>measured && (audio[i]>=0)!=(audio[i-1]>=0)) ++cross;
                }
                measured+=frame;
                int level=std::min(100.f,100*std::pow(std::sqrt(sum/frame)*6.5f,0.6f));
                send("M"+std::to_string(level)+" "+std::to_string(int(100*cross/frame)));
            }
        }
        bool final=mic.fd<0;
        if (meter) {
            if (final) { send("T"); return 0; }
            continue;
        }
        if (final && !signal) throw std::runtime_error("No input signal");
        if (final && audio.size()<rate/3) throw std::runtime_error("Recording too short");
        if (result.valid() && result.wait_for(0s)==std::future_status::ready) {
            auto text=result.get();
            for (char &c : text) if ((unsigned char)c<32) c=' ';
            if (final && sent==audio.size()) {
                send("T"+text);
                return 0;
            }
            send("P"+text);
        }
        if (!result.valid() && signal && (final || audio.size()>=sent+rate)) {
            sent=audio.size();
            result=std::async(std::launch::async,[&, samples=audio, is_final=final] {
                if (engine == "tinyasr") return tiny.transcribe(samples, hints, is_final);
                if (!model) model.emplace(load(engine,*hints));
                auto stream=*hints ? model->CreateStream(hints) : model->CreateStream();
                if (!stream.Get()) throw std::runtime_error("Cannot create speech stream");
                stream.AcceptWaveform(rate,samples.data(),samples.size());
                model->Decode(&stream);
                return model->GetResult(&stream).text;
            });
        }
    }
} catch (const std::exception &e) {
    send(std::string("E")+e.what());
    return 1;
}
