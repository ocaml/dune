#ifndef DUNE_GIT2_CONFIG_H
#define DUNE_GIT2_CONFIG_H

#include <stddef.h>

typedef int (*dune_git2_config_entry_cb)(
	const char *section,
	const char *var_name,
	const char *var_value,
	void *payload);

int dune_git2_config_parse_memory(
	const char *data,
	size_t len,
	dune_git2_config_entry_cb cb,
	void *payload);

#endif
