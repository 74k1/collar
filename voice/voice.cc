#include <optional>
#include <algorithm>
#include <chrono>
#include <cmath>
#include <fcntl.h>
#include <future>
#include <iostream>
#include <poll.h>
#include <sys/wait.h>
#include <unistd.h>
#include <sherpa-onnx/c-api/cxx-api.h>

using namespace sherpa_onnx::cxx;
using namespace std::chrono;
constexpr int rate = 16000;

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
    } else if (engine == "peel") {
        std::string dir = "peel-listen-1/";
        m.tokens = dir + "tokens.txt";
        m.model_type = "transducer";
        m.modeling_unit = "bpe";
        m.bpe_vocab = dir + "bpe.vocab";
        config.decoding_method = "modified_beam_search";
        config.hotwords_score = 1.0f;
        m.transducer = {dir + "encoder.int8.onnx", dir + "decoder.int8.onnx",
                        dir + "joiner.int8.onnx"};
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

// Peel writes case and punctuation as marks after the word: "hey<cap> peel<upp><.>" is "Hey PEEL.".
static std::string apply_marks(const std::string &text) {
    std::string out;
    size_t word = 0;
    for (size_t i=0; i<text.size(); ++i) {
        size_t end = text[i]=='<' ? text.find('>',i) : std::string::npos;
        if (end==std::string::npos) {
            if (text[i]==' ') word = out.size()+1;
            out += text[i];
            continue;
        }
        const std::string mark = text.substr(i+1,end-i-1);
        if (mark.size()==1) out += mark;
        else if (mark=="cap" || mark=="upp")
            for (size_t j=word; j<out.size(); ++j)
                if (out[j]>='a' && out[j]<='z') {
                    out[j] -= 'a'-'A';
                    if (mark=="cap") break;
                }
        i = end;
    }
    return out;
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
    if (!meter && engine != "whisper" && engine != "moonshine" && engine != "parakeet" && engine != "peel") return 2;
    char hints[4096];
    for (size_t i=0; ; ++i) {
        if (i==sizeof hints || read(0, hints+i, 1)!=1) return 2;
        if (hints[i]=='\n') { hints[i]=0; break; }
    }
    // Its pieces are lowercase. sherpa-onnx drops every hint if it cannot encode one.
    if (engine=="peel") for (char *c=hints; *c; ++c) *c=std::tolower((unsigned char)*c);
    Microphone mic;
    mic.start(argv[2]);
    auto start = steady_clock::now();
    size_t measured = 0;
    std::vector<float> audio;
    bool signal = false;
    std::optional<OfflineRecognizer> model;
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
            result=std::async(std::launch::async,[&, samples=audio]() mutable {
                // Peel needs at least one second of audio.
                if (engine=="peel" && samples.size()<rate) samples.resize(rate);
                if (!model) model.emplace(load(engine,*hints));
                auto stream=*hints ? model->CreateStream(hints) : model->CreateStream();
                if (!stream.Get()) throw std::runtime_error("Cannot create speech stream");
                stream.AcceptWaveform(rate,samples.data(),samples.size());
                model->Decode(&stream);
                auto text=model->GetResult(&stream).text;
                return engine=="peel" ? apply_marks(text) : text;
            });
        }
    }
} catch (const std::exception &e) {
    send(std::string("E")+e.what());
    return 1;
}
