/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#pragma once

#include <cstdint>
#include <deque>

class SoftUART {
public:
  // Eight byte-wide 16550 registers, at offsets relative to the UART base.
  bool read(uint64_t offset, unsigned bytes, uint64_t &data);
  bool write(uint64_t offset, unsigned bytes, uint64_t data);
  void receive(uint8_t byte);
  void set_output(void (*sink)(uint8_t)) { transmit = sink; }
  void tick();
  bool irq_pending() const;

private:
  enum Register : unsigned { DATA, IER, IIR_FCR, LCR, MCR, LSR, MSR, SCRATCH };
  enum Enable : unsigned {
    RX_ENABLE = 1,
    TX_ENABLE = 2,
    LINE_ENABLE = 4,
    MODEM_ENABLE = 8
  };
  enum Cause : uint8_t {
    MODEM = 0,
    NONE = 1,
    TX_EMPTY = 2,
    RX_READY = 4,
    LINE_STATUS = 6,
    RX_TIMEOUT = 12
  };

  static constexpr uint8_t DLAB = 0x80;
  static constexpr uint8_t LOOPBACK = 0x10;
  static constexpr uint8_t FIFO_ENABLE = 1;
  static constexpr uint8_t CLEAR_RX = 2;
  static constexpr uint8_t CLEAR_TX = 4;
  static constexpr uint8_t TRIGGER_MASK = 0xc0;
  static constexpr uint8_t TX_READY =
      0x60; // THRE and TEMT: writes transmit immediately.
  static constexpr uint8_t MODEM_DELTA = 0x0f;
  static constexpr unsigned FIFO_DEPTH = 16;

  static bool valid_access(uint64_t offset, unsigned bytes) {
    return bytes == 1 && offset <= SCRATCH;
  }
  uint8_t interrupt_id() const;

  std::deque<uint8_t> rx;
  uint8_t ier = 0;
  uint8_t fcr = 0;
  uint8_t lcr = 0;
  uint8_t mcr = 0;
  uint8_t msr = 0xb0; // CTS, DSR and DCD asserted.
  uint8_t scratch = 0;
  uint8_t dll = 1;
  uint8_t dlm = 0;
  bool tx_empty_pending = false;
  bool overrun = false;
  bool rx_idle = false;
  void (*transmit)(uint8_t) = nullptr;
};
