/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#include "model/device/uart.hpp"

uint8_t SoftUART::interrupt_id() const {
  constexpr unsigned TRIGGERS[] = {1, 4, 8, 14};
  if ((ier & LINE_ENABLE) && overrun)
    return LINE_STATUS;
  if ((ier & RX_ENABLE) && !rx.empty()) {
    if (rx.size() >= TRIGGERS[fcr >> 6])
      return RX_READY;
    if (rx_idle)
      return RX_TIMEOUT;
  }
  if ((ier & TX_ENABLE) && tx_empty_pending)
    return TX_EMPTY;
  if ((ier & MODEM_ENABLE) && (msr & MODEM_DELTA))
    return MODEM;
  return NONE;
}

bool SoftUART::irq_pending() const { return interrupt_id() != NONE; }

void SoftUART::receive(uint8_t byte) {
  unsigned capacity = (fcr & FIFO_ENABLE) ? FIFO_DEPTH : 1;
  if (rx.size() < capacity) {
    rx.push_back(byte);
  } else {
    overrun = true;
    if (!(fcr & FIFO_ENABLE))
      rx.front() = byte;
  }
  rx_idle = false;
}

void SoftUART::tick() {
  // One device tick makes a short FIFO tail visible without a baud-rate clock.
  rx_idle = !rx.empty();
}

bool SoftUART::read(uint64_t offset, unsigned bytes, uint64_t &data) {
  if (!valid_access(offset, bytes))
    return false;
  switch (offset) {
  case DATA:
    if (lcr & DLAB) {
      data = dll;
    } else if (!rx.empty()) {
      data = rx.front();
      rx.pop_front();
      rx_idle = false;
    } else {
      data = 0;
    }
    break;
  case IER:
    data = (lcr & DLAB) ? dlm : ier;
    break;
  case IIR_FCR: {
    uint8_t cause = interrupt_id();
    data = cause | ((fcr & FIFO_ENABLE) ? 0xc0 : 0);
    if (cause == TX_EMPTY)
      tx_empty_pending = false;
    break;
  }
  case LCR:
    data = lcr;
    break;
  case MCR:
    data = mcr;
    break;
  case LSR:
    data = TX_READY | (!rx.empty() ? 1 : 0) | (overrun ? 2 : 0);
    overrun = false;
    break;
  case MSR:
    data = msr;
    msr &= ~MODEM_DELTA;
    break;
  case SCRATCH:
    data = scratch;
    break;
  }
  return true;
}

bool SoftUART::write(uint64_t offset, unsigned bytes, uint64_t data) {
  if (!valid_access(offset, bytes))
    return false;
  uint8_t value = static_cast<uint8_t>(data);
  switch (offset) {
  case DATA:
    if (lcr & DLAB) {
      dll = value;
    } else {
      if (mcr & LOOPBACK)
        receive(value);
      else if (transmit)
        transmit(value);
      tx_empty_pending = true;
    }
    break;
  case IER:
    if (lcr & DLAB) {
      dlm = value;
    } else {
      if ((ier ^ value) & TX_ENABLE)
        tx_empty_pending = (value & TX_ENABLE) != 0;
      ier = value & (RX_ENABLE | TX_ENABLE | LINE_ENABLE | MODEM_ENABLE);
    }
    break;
  case IIR_FCR: {
    bool toggle = (value ^ fcr) & FIFO_ENABLE;
    if (toggle || (value & CLEAR_RX)) {
      rx.clear();
      rx_idle = false;
    }
    if (toggle || (value & CLEAR_TX))
      tx_empty_pending = true;
    fcr = (value & FIFO_ENABLE) ? value & (TRIGGER_MASK | FIFO_ENABLE) : 0;
    break;
  }
  case LCR:
    lcr = value;
    break;
  case MCR: {
    mcr = value & 0x1f;
    // In loopback, RTS/DTR/OUT1/OUT2 drive CTS/DSR/RI/DCD.
    uint8_t pins = (mcr & LOOPBACK)
                       ? ((mcr & 2) << 3) | ((mcr & 1) << 5) | ((mcr & 12) << 4)
                       : 0xb0;
    uint8_t changed = (pins ^ msr) >> 4;
    uint8_t delta = changed & 0x0b;
    if ((changed & 4) && !(pins & 0x40))
      delta |= 4; // trailing edge of RI
    msr = pins | (msr & MODEM_DELTA) | delta;
    break;
  }
  case LSR:
  case MSR:
    break;
  case SCRATCH:
    scratch = value;
    break;
  }
  return true;
}
