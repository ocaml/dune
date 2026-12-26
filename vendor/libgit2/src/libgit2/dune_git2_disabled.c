/*
 * Stubs for libgit2 subsystems stripped from Dune's minimal local-only build
 * (networking/transports/streams, diff/xdiff, filters, index, indexer,
 * mailmap, merge drivers, remote, revwalk, submodule, attr, checkout, branch,
 * worktree, date, blob objects, commit-graph, grafts, midx, reflog, regexp).
 *
 * Also exposes a thin wrapper around libgit2's internal in-memory config parser
 * so Dune can parse .gitmodules blobs with exact Git config semantics.
 */

#include "common.h"
#include "blob.h"
#include "commit_graph.h"
#include "config_parse.h"
#include "grafts.h"
#include "midx.h"
#include "reflog.h"
#include "regexp.h"
#include "repository.h"

/* Opaque forward declarations for stripped subsystems */
typedef struct git_indexer_options git_indexer_options;
typedef struct git_indexer_progress git_indexer_progress;
typedef struct git_iterator git_iterator;
typedef struct git_iterator_options git_iterator_options;
typedef struct git_tree_cache git_tree_cache;
typedef int (*git_submodule_cb)(git_submodule *sm, const char *name, void *payload);

/* In-memory Git config parser wrapper for .gitmodules blobs */
typedef int (*dune_git2_config_entry_cb)(
	const char *section,
	const char *var_name,
	const char *var_value,
	void *payload);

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

/* Settings globals for disabled subsystems (referenced by settings.c) */
bool git_http__expect_continue = false;
bool git_index__enforce_unsaved_safety = false;
size_t git_indexer__max_objects = 0;
bool git_smart__ofs_delta_enabled = true;
int git_socket_stream__connect_timeout = 0;
int git_socket_stream__timeout = 0;

static int disabled_feature(const char *name)
{
	git_error_set(GIT_ERROR_INVALID, "%s is disabled in minimal libgit2", name);
	return -1;
}

/* Stripped blob object API (Dune reads blobs directly via git_odb_read) */
void git_blob__free(void *blob)
{
	GIT_UNUSED(blob);
}

int git_blob__parse(void *blob, git_odb_object *obj, git_oid_t oid_type)
{
	GIT_UNUSED(blob); GIT_UNUSED(obj); GIT_UNUSED(oid_type);
	return disabled_feature("blob");
}

int git_blob__parse_raw(void *blob, const char *data, size_t size, git_oid_t oid_type)
{
	GIT_UNUSED(blob); GIT_UNUSED(data); GIT_UNUSED(size); GIT_UNUSED(oid_type);
	return disabled_feature("blob");
}

/* Stripped commit-graph support */
int git_commit_graph_new(
	git_commit_graph **cgraph_out,
	const char *objects_dir,
	bool open_file,
	git_oid_t oid_type)
{
	GIT_UNUSED(objects_dir); GIT_UNUSED(open_file); GIT_UNUSED(oid_type);
	*cgraph_out = NULL;
	return 0;
}

int git_commit_graph_get_file(
	git_commit_graph_file **file_out,
	git_commit_graph *cgraph)
{
	GIT_UNUSED(cgraph);
	*file_out = NULL;
	return GIT_ENOTFOUND;
}

void git_commit_graph_free(git_commit_graph *cgraph)
{
	GIT_UNUSED(cgraph);
}

void git_commit_graph_refresh(git_commit_graph *cgraph)
{
	GIT_UNUSED(cgraph);
}

/* Stripped grafts support */
int git_grafts_new(git_grafts **out, git_oid_t oid_type)
{
	GIT_UNUSED(oid_type);
	*out = NULL;
	return 0;
}

int git_grafts_open_or_refresh(
	git_grafts **out,
	const char *path,
	git_oid_t oid_type)
{
	GIT_UNUSED(path); GIT_UNUSED(oid_type);
	*out = NULL;
	return 0;
}

void git_grafts_free(git_grafts *grafts)
{
	GIT_UNUSED(grafts);
}

int git_grafts_refresh(git_grafts *grafts)
{
	GIT_UNUSED(grafts);
	return 0;
}

int git_grafts_get(
	git_commit_graft **out,
	git_grafts *grafts,
	const git_oid *oid)
{
	GIT_UNUSED(out); GIT_UNUSED(grafts); GIT_UNUSED(oid);
	return GIT_ENOTFOUND;
}

int git_grafts_oids(git_oid **out, size_t *out_len, git_grafts *grafts)
{
	GIT_UNUSED(grafts);
	*out = NULL;
	*out_len = 0;
	return 0;
}

/* Stripped multi-pack-index (midx) support */
int git_midx_open(
	git_midx_file **idx_out,
	const char *path,
	git_oid_t oid_type)
{
	GIT_UNUSED(path); GIT_UNUSED(oid_type);
	*idx_out = NULL;
	return GIT_ENOTFOUND;
}

bool git_midx_needs_refresh(const git_midx_file *idx, const char *path)
{
	GIT_UNUSED(idx); GIT_UNUSED(path);
	return false;
}

int git_midx_entry_find(
	git_midx_entry *e,
	git_midx_file *idx,
	const git_oid *short_oid,
	size_t len)
{
	GIT_UNUSED(e); GIT_UNUSED(idx); GIT_UNUSED(short_oid); GIT_UNUSED(len);
	return GIT_ENOTFOUND;
}

int git_midx_foreach_entry(
	git_midx_file *idx,
	git_odb_foreach_cb cb,
	void *data)
{
	GIT_UNUSED(idx); GIT_UNUSED(cb); GIT_UNUSED(data);
	return 0;
}

void git_midx_free(git_midx_file *idx)
{
	GIT_UNUSED(idx);
}

int git_midx_writer_new(git_midx_writer **out, const char *pack_dir)
{
	GIT_UNUSED(out); GIT_UNUSED(pack_dir);
	return disabled_feature("midx");
}

int git_midx_writer_add(git_midx_writer *w, const char *idx_path)
{
	GIT_UNUSED(w); GIT_UNUSED(idx_path);
	return disabled_feature("midx");
}

int git_midx_writer_commit(git_midx_writer *w)
{
	GIT_UNUSED(w);
	return disabled_feature("midx");
}

void git_midx_writer_free(git_midx_writer *w)
{
	GIT_UNUSED(w);
}

/* Stripped reflog support */
int git_reflog_read(git_reflog **out, git_repository *repo, const char *name)
{
	GIT_UNUSED(repo); GIT_UNUSED(name);
	*out = NULL;
	return GIT_ENOTFOUND;
}

size_t git_reflog_entrycount(git_reflog *reflog)
{
	GIT_UNUSED(reflog);
	return 0;
}

const git_reflog_entry *git_reflog_entry_byindex(
	const git_reflog *reflog,
	size_t idx)
{
	GIT_UNUSED(reflog); GIT_UNUSED(idx);
	return NULL;
}

const git_oid *git_reflog_entry_id_new(const git_reflog_entry *entry)
{
	GIT_UNUSED(entry);
	return NULL;
}

const git_signature *git_reflog_entry_committer(const git_reflog_entry *entry)
{
	GIT_UNUSED(entry);
	return NULL;
}

const char *git_reflog_entry_message(const git_reflog_entry *entry)
{
	GIT_UNUSED(entry);
	return NULL;
}

void git_reflog_free(git_reflog *reflog)
{
	GIT_UNUSED(reflog);
}

void git_reflog_entry__free(git_reflog_entry *entry)
{
	GIT_UNUSED(entry);
}

/* Stripped regexp backend (GIT_REGEX_NONE) */
int git_regexp_compile(git_regexp *r, const char *pattern, int flags)
{
	GIT_UNUSED(pattern); GIT_UNUSED(flags);
	*r = 0;
	git_error_set_str(GIT_ERROR_REGEX, "regex support disabled");
	return GIT_EINVALIDSPEC;
}

void git_regexp_dispose(git_regexp *r)
{
	*r = 0;
}

int git_regexp_match(const git_regexp *r, const char *string)
{
	GIT_UNUSED(r); GIT_UNUSED(string);
	git_error_set_str(GIT_ERROR_REGEX, "regex support disabled");
	return GIT_EINVALIDSPEC;
}

int git_regexp_search(
	const git_regexp *r,
	const char *string,
	size_t nmatches,
	git_regmatch *matches)
{
	GIT_UNUSED(r); GIT_UNUSED(string); GIT_UNUSED(nmatches); GIT_UNUSED(matches);
	git_error_set_str(GIT_ERROR_REGEX, "regex support disabled");
	return GIT_EINVALIDSPEC;
}

/* Cleanup hooks (safe no-ops called from git_repository_free) */
int git_attr_cache_flush(git_repository *repo) { GIT_UNUSED(repo); return 0; }
void git_diff_driver_registry_free(git_diff_driver_registry *reg) { GIT_UNUSED(reg); }
void git_index_free(git_index *index) { GIT_UNUSED(index); }
int git_submodule_cache_free(git_submodule_cache *cache) { GIT_UNUSED(cache); return 0; }
void git_filter_list_free(git_filter_list *fl) { GIT_UNUSED(fl); }
void git_diff_free(git_diff *diff) { GIT_UNUSED(diff); }
void git_indexer_free(git_indexer *idx) { GIT_UNUSED(idx); }
void git_iterator_free(git_iterator *iter) { GIT_UNUSED(iter); }
void git_remote_free(git_remote *remote) { GIT_UNUSED(remote); }
void git_revwalk_free(git_revwalk *walk) { GIT_UNUSED(walk); }

/* Stubs for stripped worktree / date */
char *git_worktree__read_link(const char *base, const char *file)
{
	GIT_UNUSED(base);
	GIT_UNUSED(file);
	return NULL;
}

int git_worktree_lookup(git_worktree **out, git_repository *repo, const char *name)
{
	GIT_UNUSED(out); GIT_UNUSED(repo); GIT_UNUSED(name);
	return disabled_feature("worktree");
}

int git_worktree_list(git_strarray *out, git_repository *repo)
{
	GIT_UNUSED(out); GIT_UNUSED(repo);
	return disabled_feature("worktree");
}

void git_worktree_free(git_worktree *wt)
{
	GIT_UNUSED(wt);
}

int git_date_parse(git_time_t *out, const char *date)
{
	GIT_UNUSED(out);
	GIT_UNUSED(date);
	return GIT_EINVALIDSPEC;
}

int git_date_offset_parse(git_time_t *out, int *out_offset, const char *date)
{
	GIT_UNUSED(out);
	GIT_UNUSED(out_offset);
	GIT_UNUSED(date);
	return GIT_EINVALIDSPEC;
}

/* Unused working-tree / diff / filter / index / revwalk / remote / submodule APIs */
const git_oid *git_annotated_commit_id(const git_annotated_commit *commit)
{
	GIT_UNUSED(commit);
	return NULL;
}

int git_branch_is_checked_out(const git_reference *branch)
{
	GIT_UNUSED(branch);
	return 0;
}

int git_branch_upstream(git_reference **out, const git_reference *branch)
{
	GIT_UNUSED(out); GIT_UNUSED(branch);
	return disabled_feature("branch");
}

size_t git_diff_num_deltas(const git_diff *diff)
{
	GIT_UNUSED(diff);
	return 0;
}

int git_diff_tree_to_index(git_diff **diff, git_repository *repo,
                           git_tree *old_tree, git_index *index,
                           const git_diff_options *opts)
{
	GIT_UNUSED(diff); GIT_UNUSED(repo); GIT_UNUSED(old_tree);
	GIT_UNUSED(index); GIT_UNUSED(opts);
	return disabled_feature("diff");
}

int git_filter_list__apply_to_file(git_str *out, git_filter_list *filters,
                                   git_repository *repo, const char *path)
{
	GIT_UNUSED(out); GIT_UNUSED(filters); GIT_UNUSED(repo); GIT_UNUSED(path);
	return disabled_feature("filter");
}

int git_filter_list__convert_buf(git_str *out, git_filter_list *filters, git_str *in)
{
	GIT_UNUSED(out); GIT_UNUSED(filters); GIT_UNUSED(in);
	return disabled_feature("filter");
}

int git_filter_list_apply_to_blob(git_buf *out, git_filter_list *filters, git_blob *blob)
{
	GIT_UNUSED(out); GIT_UNUSED(filters); GIT_UNUSED(blob);
	return disabled_feature("filter");
}

int git_filter_list_load(git_filter_list **filters, git_repository *repo,
                         git_blob *blob, const char *path,
                         git_filter_mode_t mode, uint32_t flags)
{
	GIT_UNUSED(filters); GIT_UNUSED(repo); GIT_UNUSED(blob);
	GIT_UNUSED(path); GIT_UNUSED(mode); GIT_UNUSED(flags);
	return disabled_feature("filter");
}

int git_filter_list_load_ext(git_filter_list **filters, git_repository *repo,
                             git_blob *blob, const char *path,
                             git_filter_mode_t mode, git_filter_options *opts)
{
	GIT_UNUSED(filters); GIT_UNUSED(repo); GIT_UNUSED(blob);
	GIT_UNUSED(path); GIT_UNUSED(mode); GIT_UNUSED(opts);
	return disabled_feature("filter");
}

int git_index__open(git_index **index_out, const char *index_path, git_oid_t oid_type)
{
	GIT_UNUSED(index_out); GIT_UNUSED(index_path); GIT_UNUSED(oid_type);
	return disabled_feature("index");
}

void git_index__set_ignore_case(git_index *index, bool ignore_case)
{
	GIT_UNUSED(index); GIT_UNUSED(ignore_case);
}

size_t git_index_entrycount(const git_index *index)
{
	GIT_UNUSED(index);
	return 0;
}

const git_index_entry *git_index_get_byindex(git_index *index, size_t n)
{
	GIT_UNUSED(index); GIT_UNUSED(n);
	return NULL;
}

int git_index_has_conflicts(const git_index *index)
{
	GIT_UNUSED(index);
	return 0;
}

int git_index_set_caps(git_index *index, int caps)
{
	GIT_UNUSED(index); GIT_UNUSED(caps);
	return 0;
}

int git_index_write_tree(git_oid *out, git_index *index)
{
	GIT_UNUSED(out); GIT_UNUSED(index);
	return disabled_feature("index");
}

int git_indexer_new(git_indexer **out, const char *path, unsigned int mode,
                    git_odb *odb, git_indexer_options *opts)
{
	GIT_UNUSED(out); GIT_UNUSED(path); GIT_UNUSED(mode);
	GIT_UNUSED(odb); GIT_UNUSED(opts);
	return disabled_feature("indexer");
}

int git_indexer_append(git_indexer *idx, const void *data, size_t size,
                       git_indexer_progress *stats)
{
	GIT_UNUSED(idx); GIT_UNUSED(data); GIT_UNUSED(size); GIT_UNUSED(stats);
	return disabled_feature("indexer");
}

int git_indexer_commit(git_indexer *idx, git_indexer_progress *stats)
{
	GIT_UNUSED(idx); GIT_UNUSED(stats);
	return disabled_feature("indexer");
}

int git_iterator_for_filesystem(git_iterator **out, const char *root,
                                git_iterator_options *options)
{
	GIT_UNUSED(out); GIT_UNUSED(root); GIT_UNUSED(options);
	return disabled_feature("iterator");
}

int git_mailmap_resolve_signature(git_signature **out, const git_mailmap *mm,
                                  const git_signature *sig)
{
	GIT_UNUSED(out); GIT_UNUSED(mm); GIT_UNUSED(sig);
	return disabled_feature("mailmap");
}

int git_remote_create(git_remote **out, git_repository *repo,
                      const char *name, const char *url)
{
	GIT_UNUSED(out); GIT_UNUSED(repo); GIT_UNUSED(name); GIT_UNUSED(url);
	return disabled_feature("remote");
}

int git_repository_mergehead_foreach(git_repository *repo,
                                     git_repository_mergehead_foreach_cb callback,
                                     void *payload)
{
	GIT_UNUSED(repo); GIT_UNUSED(callback); GIT_UNUSED(payload);
	return GIT_ENOTFOUND;
}

int git_revwalk_new(git_revwalk **out, git_repository *repo)
{
	GIT_UNUSED(out); GIT_UNUSED(repo);
	return disabled_feature("revwalk");
}

int git_revwalk_next(git_oid *out, git_revwalk *walk)
{
	GIT_UNUSED(out); GIT_UNUSED(walk);
	return disabled_feature("revwalk");
}

int git_revwalk_push(git_revwalk *walk, const git_oid *id)
{
	GIT_UNUSED(walk); GIT_UNUSED(id);
	return disabled_feature("revwalk");
}

int git_revwalk_push_glob(git_revwalk *walk, const char *glob)
{
	GIT_UNUSED(walk); GIT_UNUSED(glob);
	return disabled_feature("revwalk");
}

git_repository *git_revwalk_repository(git_revwalk *walk)
{
	GIT_UNUSED(walk);
	return NULL;
}

int git_revwalk_sorting(git_revwalk *walk, unsigned int sort_mode)
{
	GIT_UNUSED(walk); GIT_UNUSED(sort_mode);
	return disabled_feature("revwalk");
}

int git_submodule_cache_init(git_submodule_cache **out, git_repository *repo)
{
	GIT_UNUSED(out); GIT_UNUSED(repo);
	return disabled_feature("submodule");
}

int git_submodule_foreach(git_repository *repo, git_submodule_cb callback, void *payload)
{
	GIT_UNUSED(repo); GIT_UNUSED(callback); GIT_UNUSED(payload);
	return disabled_feature("submodule");
}

int git_submodule_open(git_repository **repo, git_submodule *submodule)
{
	GIT_UNUSED(repo); GIT_UNUSED(submodule);
	return disabled_feature("submodule");
}

int git_transaction_config_new(git_transaction **out, git_config *cfg)
{
	GIT_UNUSED(out); GIT_UNUSED(cfg);
	return disabled_feature("transaction");
}

const git_tree_cache *git_tree_cache_get(const git_tree_cache *tree, const char *path)
{
	GIT_UNUSED(tree); GIT_UNUSED(path);
	return NULL;
}

int git_tree_cache_read_tree(git_tree_cache **out, const git_tree *tree,
                             git_oid_t oid_type, git_pool *pool)
{
	GIT_UNUSED(out); GIT_UNUSED(tree); GIT_UNUSED(oid_type); GIT_UNUSED(pool);
	return disabled_feature("tree_cache");
}
