/*
 * Minimal ALSA sequencer output for the Music library.
 *
 * The snd_seq_ev_* helpers are C macros, so they cannot be called through
 * the Haskell FFI directly; this file wraps the handful we need.
 */
#include <alsa/asoundlib.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

typedef struct {
  snd_seq_t *seq;
  int port;
} hm_out;

/* Open a sequencer client with one output port. NULL on failure. */
hm_out *hm_open(const char *client_name) {
  hm_out *h = calloc(1, sizeof *h);
  if (!h) return NULL;
  if (snd_seq_open(&h->seq, "default", SND_SEQ_OPEN_OUTPUT, 0) < 0) {
    free(h);
    return NULL;
  }
  snd_seq_set_client_name(h->seq, client_name);
  h->port = snd_seq_create_simple_port(
      h->seq, "out", SND_SEQ_PORT_CAP_READ | SND_SEQ_PORT_CAP_SUBS_READ,
      SND_SEQ_PORT_TYPE_MIDI_GENERIC | SND_SEQ_PORT_TYPE_APPLICATION);
  if (h->port < 0) {
    snd_seq_close(h->seq);
    free(h);
    return NULL;
  }
  return h;
}

void hm_close(hm_out *h) {
  if (!h) return;
  snd_seq_close(h->seq);
  free(h);
}

/* Our own "client:port" address. */
int hm_client_id(hm_out *h) { return snd_seq_client_id(h->seq); }

/* Subscribe a destination port to our output. 0 on success. */
int hm_connect(hm_out *h, int client, int port) {
  return snd_seq_connect_to(h->seq, h->port, client, port);
}

/*
 * Write one line per port we can send to:
 *   "client:port<TAB>client name<TAB>port name\n"
 * Returns the number of bytes the full listing needs (excluding the NUL);
 * if that is >= len, the buffer was too small and the caller should retry.
 */
int hm_list_ports(hm_out *h, char *buf, int len) {
  const unsigned int want = SND_SEQ_PORT_CAP_WRITE | SND_SEQ_PORT_CAP_SUBS_WRITE;
  snd_seq_client_info_t *cinfo;
  snd_seq_port_info_t *pinfo;
  int used = 0;
  int self = snd_seq_client_id(h->seq);

  snd_seq_client_info_alloca(&cinfo);
  snd_seq_port_info_alloca(&pinfo);
  if (len > 0) buf[0] = '\0';

  snd_seq_client_info_set_client(cinfo, -1);
  while (snd_seq_query_next_client(h->seq, cinfo) >= 0) {
    int client = snd_seq_client_info_get_client(cinfo);
    if (client == self) continue;
    snd_seq_port_info_set_client(pinfo, client);
    snd_seq_port_info_set_port(pinfo, -1);
    while (snd_seq_query_next_port(h->seq, pinfo) >= 0) {
      unsigned int caps = snd_seq_port_info_get_capability(pinfo);
      char line[512];
      int n;
      if ((caps & want) != want) continue;
      if (caps & SND_SEQ_PORT_CAP_NO_EXPORT) continue;
      n = snprintf(line, sizeof line, "%d:%d\t%s\t%s\n", client,
                   snd_seq_port_info_get_port(pinfo),
                   snd_seq_client_info_get_name(cinfo),
                   snd_seq_port_info_get_name(pinfo));
      if (n < 0) continue;
      if (n >= (int)sizeof line) n = (int)sizeof line - 1;
      if (used + n < len) {
        memcpy(buf + used, line, (size_t)n);
        buf[used + n] = '\0';
      }
      used += n;
    }
  }
  return used;
}

/*
 * Send a channel message immediately. status is the MIDI status byte
 * (0x80 note off, 0x90 note on, 0xB0 controller, 0xC0 program change)
 * with the channel in the low nibble. Returns < 0 on error.
 */
int hm_send(hm_out *h, int status, int d1, int d2) {
  snd_seq_event_t ev;
  int ch = status & 0x0F;

  snd_seq_ev_clear(&ev);
  snd_seq_ev_set_source(&ev, h->port);
  snd_seq_ev_set_subs(&ev);
  snd_seq_ev_set_direct(&ev);

  switch (status & 0xF0) {
    case 0x80: snd_seq_ev_set_noteoff(&ev, ch, d1, d2); break;
    case 0x90: snd_seq_ev_set_noteon(&ev, ch, d1, d2); break;
    case 0xB0: snd_seq_ev_set_controller(&ev, ch, d1, d2); break;
    case 0xC0: snd_seq_ev_set_pgmchange(&ev, ch, d1); break;
    default: return -1;
  }
  return snd_seq_event_output_direct(h->seq, &ev);
}
