/*
 * Thin wrapper around libgit2's internal in-memory config parser so Dune can
 * parse .gitmodules blobs with exact Git config semantics.
 */

#include "common.h"
#include "config_parse.h"
#include "dune_git2_config.h"

typedef struct {
	dune_git2_config_entry_cb cb;
	void *payload;
} config_parse_wrap;

static int on_config_var(
	git_config_parser *parser,
	const char *current_section,
	const char *var_name,
	const char *var_value,
	const char *line,
	size_t line_len,
	void *payload)
{
	GIT_UNUSED(parser);
	GIT_UNUSED(line);
	GIT_UNUSED(line_len);
	config_parse_wrap *w = (config_parse_wrap *)payload;
	if (!current_section || !var_name)
		return 0;
	return w->cb(current_section, var_name, var_value ? var_value : "", w->payload);
}

int dune_git2_config_parse_memory(
	const char *data,
	size_t len,
	dune_git2_config_entry_cb cb,
	void *payload)
{
	git_config_parser parser = GIT_CONFIG_PARSER_INIT;
	int err = git_config_parser_init(&parser, ".gitmodules", data, len);
	if (err < 0)
		return err;
	config_parse_wrap wrap = { cb, payload };
	err = git_config_parse(&parser, NULL, on_config_var, NULL, NULL, &wrap);
	git_config_parser_dispose(&parser);
	return err;
}
