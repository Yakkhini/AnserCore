/*
 * SPDX-FileCopyrightText: 2026 ECOS Team <ecos-all@ict.ac.cn>
 *
 * SPDX-License-Identifier: MulanPSL-2.0
 */

#ifndef SIM_SIMULATION_OPTIONS_HPP
#define SIM_SIMULATION_OPTIONS_HPP

#include <cstdint>
#include <string>
#include <vector>

enum class ParseStatus {
  OK,
  HELP,
  ERROR,
};

class OptionSet {
public:
  void add(const char *name, bool *value, const char *help = nullptr,
           char short_name = 0);
  void add(const char *name, uint32_t *value, const char *help = nullptr,
           char short_name = 0);
  void add(const char *name, std::string *value, const char *help = nullptr,
           char short_name = 0);

  ParseStatus parse(int argc, char **argv);
  void print(const char *program_name) const;

private:
  enum class ValueKind {
    FLAG,
    NUMBER,
    TEXT,
  };

  struct RegisteredOption {
    std::string name;
    std::string help;
    char short_name;
    ValueKind kind;
    void *context;
  };

  bool takes_value(ValueKind kind) const;
  bool assign(const RegisteredOption &option, const char *value) const;

  std::vector<RegisteredOption> items;
};

#endif
