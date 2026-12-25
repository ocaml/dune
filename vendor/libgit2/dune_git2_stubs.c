#define CAML_NAME_SPACE
#include <caml/alloc.h>
#include <caml/custom.h>
#include <caml/fail.h>
#include <caml/memory.h>
#include <caml/mlvalues.h>
#include <caml/threads.h>

#include <errno.h>
#include <fcntl.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>

#ifdef _WIN32
# include <windows.h>
# include <direct.h>
# include <io.h>
# ifndef O_BINARY
#  define O_BINARY _O_BINARY
# endif
#else
# include <unistd.h>
# ifndef O_BINARY
#  define O_BINARY 0
# endif
#endif

#include <git2.h>

/* Exposed from vendor/libgit2/src/libgit2/dune_git2_disabled.c */
typedef int (*dune_git2_config_entry_cb)(
	const char *section,
	const char *var_name,
	const char *var_value,
	void *payload);

extern int dune_git2_config_parse_memory(
	const char *data,
	size_t len,
	dune_git2_config_entry_cb cb,
	void *payload);

static char *dune_strdup(const char *s)
{
	size_t n = strlen(s) + 1;
	char *p = (char *)malloc(n);
	if (p)
		memcpy(p, s, n);
	return p;
}

static void dune_strerror(int errnum, char *buf, size_t buflen)
{
	if (buflen == 0)
		return;
#if defined(_WIN32)
	if (strerror_s(buf, buflen, errnum) != 0)
		snprintf(buf, buflen, "errno %d", errnum);
#elif defined(_GNU_SOURCE) && defined(__GLIBC__)
	char *msg = strerror_r(errnum, buf, buflen);
	if (msg != buf) {
		snprintf(buf, buflen, "%s", msg);
	}
#else
	if (strerror_r(errnum, buf, buflen) != 0)
		snprintf(buf, buflen, "errno %d", errnum);
#endif
}

static value val_ok(value v)
{
	CAMLparam1(v);
	CAMLlocal1(res);
	res = caml_alloc_small(1, 0);
	Field(res, 0) = v;
	CAMLreturn(res);
}

static value val_error(value v)
{
	CAMLparam1(v);
	CAMLlocal1(res);
	res = caml_alloc_small(1, 1);
	Field(res, 0) = v;
	CAMLreturn(res);
}

static value val_some(value v)
{
	CAMLparam1(v);
	CAMLlocal1(res);
	res = caml_alloc_small(1, 0);
	Field(res, 0) = v;
	CAMLreturn(res);
}

static value val_git_error(const char *fallback)
{
	const git_error *err = git_error_last();
	const char *msg = (err && err->message) ? err->message : fallback;
	return val_error(caml_copy_string(msg));
}

static void oid_of_val(git_oid *out, value v)
{
	if (caml_string_length(v) != GIT_OID_SHA1_SIZE)
		caml_invalid_argument("Dune_git2.Oid: expected 20-byte OID");
	memcpy(out->id, Bytes_val(v), GIT_OID_SHA1_SIZE);
}

static value val_of_oid(const git_oid *oid)
{
	value v = caml_alloc_string(GIT_OID_SHA1_SIZE);
	memcpy(Bytes_val(v), oid->id, GIT_OID_SHA1_SIZE);
	return v;
}

#define PKGS_TREE_CACHE_SLOTS 4

typedef struct {
	int valid;
	git_oid root_oid;
	git_tree *pkgs_tree; /* NULL if root has no "packages" subtree */
} pkgs_tree_slot;

typedef struct {
	git_repository *repo;
	git_odb *odb;
	pkgs_tree_slot pkgs_cache[PKGS_TREE_CACHE_SLOTS];
	unsigned int pkgs_cache_next;
} dune_git2_repo;

#define Repo_val(v) ((dune_git2_repo *)Data_custom_val(v))

static void repo_finalize(value v)
{
	dune_git2_repo *r = Repo_val(v);
	for (int i = 0; i < PKGS_TREE_CACHE_SLOTS; i++) {
		if (r->pkgs_cache[i].valid && r->pkgs_cache[i].pkgs_tree) {
			git_tree_free(r->pkgs_cache[i].pkgs_tree);
			r->pkgs_cache[i].pkgs_tree = NULL;
		}
		r->pkgs_cache[i].valid = 0;
	}
	if (r->odb) {
		git_odb_free(r->odb);
		r->odb = NULL;
	}
	if (r->repo) {
		git_repository_free(r->repo);
		r->repo = NULL;
	}
}

static struct custom_operations repo_ops = {
	"dune.git2.repo",
	repo_finalize,
	custom_compare_default,
	custom_hash_default,
	custom_serialize_default,
	custom_deserialize_default,
	custom_compare_ext_default,
	custom_fixed_length_default
};

static value alloc_repo(git_repository *repo, git_odb *odb)
{
	value v = caml_alloc_custom(&repo_ops, sizeof(dune_git2_repo), 0, 1);
	dune_git2_repo *r = Repo_val(v);
	memset(r, 0, sizeof(*r));
	r->repo = repo;
	r->odb = odb;
	return v;
}

CAMLprim value dune_git2_init(value v_unit)
{
	CAMLparam1(v_unit);
	if (git_libgit2_init() < 0)
		caml_failwith("git_libgit2_init failed");
	/* opam-repository's packages/ tree is ~200KB; libgit2's default 4KB tree
	 * cache cap would otherwise re-inflate and re-parse it on every lookup. */
	git_libgit2_opts(GIT_OPT_SET_CACHE_OBJECT_LIMIT, GIT_OBJECT_TREE,
	                 (size_t)(4 * 1024 * 1024));
	git_libgit2_opts(GIT_OPT_ENABLE_STRICT_HASH_VERIFICATION, 0);
	git_libgit2_opts(GIT_OPT_DISABLE_PACK_KEEP_FILE_CHECKS, 1);
	git_libgit2_opts(GIT_OPT_SET_OWNER_VALIDATION, 0);
	/* Skip global/system/XDG/ProgramData gitconfig probing on repo open. */
	git_libgit2_opts(GIT_OPT_SET_SEARCH_PATH, GIT_CONFIG_LEVEL_SYSTEM, "");
	git_libgit2_opts(GIT_OPT_SET_SEARCH_PATH, GIT_CONFIG_LEVEL_GLOBAL, "");
	git_libgit2_opts(GIT_OPT_SET_SEARCH_PATH, GIT_CONFIG_LEVEL_XDG, "");
	git_libgit2_opts(GIT_OPT_SET_SEARCH_PATH, GIT_CONFIG_LEVEL_PROGRAMDATA, "");
	CAMLreturn(Val_unit);
}

CAMLprim value dune_git2_repo_open(value v_path)
{
	CAMLparam1(v_path);
	CAMLlocal1(v_repo);
	git_repository *repo = NULL;
	git_odb *odb = NULL;
	int err = git_repository_open_ext(
		&repo, String_val(v_path), GIT_REPOSITORY_OPEN_NO_SEARCH, NULL);
	if (err < 0)
		CAMLreturn(val_git_error("failed to open git repository"));
	err = git_repository_odb(&odb, repo);
	if (err < 0) {
		git_repository_free(repo);
		CAMLreturn(val_git_error("failed to open git odb"));
	}
	v_repo = alloc_repo(repo, odb);
	CAMLreturn(val_ok(v_repo));
}

CAMLprim value dune_git2_repo_init_bare(value v_path)
{
	CAMLparam1(v_path);
	CAMLlocal1(v_repo);
	git_repository *repo = NULL;
	git_odb *odb = NULL;
	int err = git_repository_init(&repo, String_val(v_path), 1);
	if (err < 0)
		CAMLreturn(val_git_error("failed to initialize bare git repository"));
	err = git_repository_odb(&odb, repo);
	if (err < 0) {
		git_repository_free(repo);
		CAMLreturn(val_git_error("failed to open git odb"));
	}
	v_repo = alloc_repo(repo, odb);
	CAMLreturn(val_ok(v_repo));
}

CAMLprim value dune_git2_odb_refresh(value v_repo)
{
	CAMLparam1(v_repo);
	dune_git2_repo *r = Repo_val(v_repo);
	(void)git_odb_refresh(r->odb);
	CAMLreturn(Val_unit);
}

CAMLprim value dune_git2_odb_exists(value v_repo, value v_oid)
{
	CAMLparam2(v_repo, v_oid);
	dune_git2_repo *r = Repo_val(v_repo);
	git_oid oid;
	oid_of_val(&oid, v_oid);
	int exists = git_odb_exists(r->odb, &oid);
	CAMLreturn(Val_bool(exists != 0));
}

CAMLprim value dune_git2_revparse_commit(value v_repo, value v_spec)
{
	CAMLparam2(v_repo, v_spec);
	CAMLlocal1(v_oid);
	dune_git2_repo *r = Repo_val(v_repo);
	git_object *obj = NULL;
	git_object *peeled = NULL;
	if (git_revparse_single(&obj, r->repo, String_val(v_spec)) < 0)
		CAMLreturn(Val_int(0));
	if (git_object_peel(&peeled, obj, GIT_OBJECT_COMMIT) < 0) {
		git_object_free(obj);
		CAMLreturn(Val_int(0));
	}
	git_oid out_oid = *git_object_id(peeled);
	git_object_free(peeled);
	git_object_free(obj);
	v_oid = val_of_oid(&out_oid);
	CAMLreturn(val_some(v_oid));
}

CAMLprim value dune_git2_reference_create_force(value v_repo, value v_name, value v_target)
{
	CAMLparam3(v_repo, v_name, v_target);
	dune_git2_repo *r = Repo_val(v_repo);
	git_oid oid;
	oid_of_val(&oid, v_target);
	git_reference *ref = NULL;
	int err = git_reference_create(&ref, r->repo, String_val(v_name), &oid, 1, NULL);
	if (err < 0)
		CAMLreturn(val_git_error("failed to create reference"));
	git_reference_free(ref);
	CAMLreturn(val_ok(Val_unit));
}

CAMLprim value dune_git2_commit_tree_id(value v_repo, value v_rev_oid)
{
	CAMLparam2(v_repo, v_rev_oid);
	CAMLlocal1(v_tree_oid);
	dune_git2_repo *r = Repo_val(v_repo);
	git_oid oid;
	oid_of_val(&oid, v_rev_oid);
	git_object *obj = NULL;
	git_object *tree = NULL;
	if (git_object_lookup(&obj, r->repo, &oid, GIT_OBJECT_ANY) < 0)
		CAMLreturn(val_git_error("failed to look up object"));
	if (git_object_peel(&tree, obj, GIT_OBJECT_TREE) < 0) {
		git_object_free(obj);
		CAMLreturn(val_git_error("failed to peel object to tree"));
	}
	git_oid tree_oid = *git_object_id(tree);
	git_object_free(tree);
	git_object_free(obj);
	v_tree_oid = val_of_oid(&tree_oid);
	CAMLreturn(val_ok(v_tree_oid));
}

CAMLprim value dune_git2_read_blobs(value v_repo, value v_oids)
{
	CAMLparam2(v_repo, v_oids);
	CAMLlocal2(v_res, v_str);
	dune_git2_repo *r = Repo_val(v_repo);
	mlsize_t n = Wosize_val(v_oids);
	v_res = caml_alloc(n, 0);
	/* Initialize every slot before any allocating call to keep GC roots valid. */
	for (mlsize_t i = 0; i < n; i++)
		Field(v_res, i) = Val_unit;
	for (mlsize_t i = 0; i < n; i++) {
		git_oid oid;
		oid_of_val(&oid, Field(v_oids, i));
		git_odb_object *obj = NULL;
		if (git_odb_read(&obj, r->odb, &oid) < 0)
			CAMLreturn(val_error(Val_long((long)i)));
		if (git_odb_object_type(obj) != GIT_OBJECT_BLOB) {
			git_odb_object_free(obj);
			CAMLreturn(val_error(Val_long((long)i)));
		}
		size_t sz = git_odb_object_size(obj);
		if (sz > (size_t)Max_wosize * sizeof(value) - 1) {
			git_odb_object_free(obj);
			caml_invalid_argument("Dune_git2.Repo.read_blobs: blob exceeds Max_string_length");
		}
		v_str = caml_alloc_string(sz);
		if (sz > 0)
			memcpy(Bytes_val(v_str), git_odb_object_data(obj), sz);
		git_odb_object_free(obj);
		Store_field(v_res, i, v_str);
	}
	CAMLreturn(val_ok(v_res));
}

static int lookup_subtree(git_tree **out, git_repository *repo,
                          const git_oid *root_oid, const char *path)
{
	git_tree *root = NULL;
	if (git_tree_lookup(&root, repo, root_oid) < 0)
		return -1;
	if (path[0] == '\0' || (path[0] == '.' && path[1] == '\0')) {
		*out = root;
		return 0;
	}
	git_tree_entry *ent = NULL;
	if (git_tree_entry_bypath(&ent, root, path) < 0) {
		git_tree_free(root);
		return -1;
	}
	git_tree_free(root);
	if (git_tree_entry_type(ent) != GIT_OBJECT_TREE) {
		git_tree_entry_free(ent);
		return -1;
	}
	git_oid sub_oid = *git_tree_entry_id(ent);
	git_tree_entry_free(ent);
	return git_tree_lookup(out, repo, &sub_oid);
}

CAMLprim value dune_git2_tree_read_blob_bypath(value v_repo, value v_tree, value v_path)
{
	CAMLparam3(v_repo, v_tree, v_path);
	CAMLlocal1(v_str);
	dune_git2_repo *r = Repo_val(v_repo);
	git_oid tree_oid;
	oid_of_val(&tree_oid, v_tree);
	const char *path = String_val(v_path);
	if (path[0] == '\0' || (path[0] == '.' && path[1] == '\0'))
		CAMLreturn(Val_int(0));
	git_tree *root = NULL;
	if (git_tree_lookup(&root, r->repo, &tree_oid) < 0)
		CAMLreturn(Val_int(0));
	git_tree_entry *ent = NULL;
	int err = git_tree_entry_bypath(&ent, root, path);
	git_tree_free(root);
	if (err < 0)
		CAMLreturn(Val_int(0));
	if (git_tree_entry_type(ent) != GIT_OBJECT_BLOB) {
		git_tree_entry_free(ent);
		CAMLreturn(Val_int(0));
	}
	git_oid blob_oid = *git_tree_entry_id(ent);
	git_tree_entry_free(ent);
	git_odb_object *obj = NULL;
	if (git_odb_read(&obj, r->odb, &blob_oid) < 0)
		CAMLreturn(Val_int(0));
	size_t sz = git_odb_object_size(obj);
	if (sz > (size_t)Max_wosize * sizeof(value) - 1) {
		git_odb_object_free(obj);
		caml_invalid_argument("Dune_git2.Repo.tree_read_blob_bypath: blob exceeds Max_string_length");
	}
	v_str = caml_alloc_string(sz);
	if (sz > 0)
		memcpy(Bytes_val(v_str), git_odb_object_data(obj), sz);
	git_odb_object_free(obj);
	CAMLreturn(val_some(v_str));
}

static value val_entry_kind(git_object_t type, const git_oid *oid)
{
	CAMLparam0();
	CAMLlocal2(v_oid, v_kind);
	v_oid = val_of_oid(oid);
	int tag = 0;
	switch (type) {
	case GIT_OBJECT_BLOB: tag = 0; break;
	case GIT_OBJECT_TREE: tag = 1; break;
	case GIT_OBJECT_COMMIT: tag = 2; break;
	default: tag = 0; break;
	}
	v_kind = caml_alloc_small(1, tag);
	Field(v_kind, 0) = v_oid;
	CAMLreturn(v_kind);
}

CAMLprim value dune_git2_tree_entry_kind(value v_repo, value v_tree, value v_path)
{
	CAMLparam3(v_repo, v_tree, v_path);
	CAMLlocal1(v_kind);
	dune_git2_repo *r = Repo_val(v_repo);
	git_oid tree_oid;
	oid_of_val(&tree_oid, v_tree);
	const char *path = String_val(v_path);
	if (path[0] == '\0' || (path[0] == '.' && path[1] == '\0')) {
		v_kind = val_entry_kind(GIT_OBJECT_TREE, &tree_oid);
		CAMLreturn(val_some(v_kind));
	}
	git_tree *root = NULL;
	if (git_tree_lookup(&root, r->repo, &tree_oid) < 0)
		CAMLreturn(Val_int(0));
	git_tree_entry *ent = NULL;
	int err = git_tree_entry_bypath(&ent, root, path);
	git_tree_free(root);
	if (err < 0)
		CAMLreturn(Val_int(0));
	git_object_t type = git_tree_entry_type(ent);
	git_oid oid = *git_tree_entry_id(ent);
	git_tree_entry_free(ent);
	if (type != GIT_OBJECT_BLOB && type != GIT_OBJECT_TREE && type != GIT_OBJECT_COMMIT)
		CAMLreturn(Val_int(0));
	v_kind = val_entry_kind(type, &oid);
	CAMLreturn(val_some(v_kind));
}

/* Growable path buffer to avoid large stack frames in recursive traversals. */
typedef struct {
	char *data;
	size_t len;
	size_t cap;
} path_buf;

static int pbuf_init(path_buf *b, const char *initial)
{
	size_t len = strlen(initial);
	size_t cap = len + 256;
	b->data = (char *)malloc(cap);
	if (!b->data)
		return -1;
	memcpy(b->data, initial, len + 1);
	b->len = len;
	b->cap = cap;
	return 0;
}

static void pbuf_free(path_buf *b)
{
	free(b->data);
	b->data = NULL;
	b->len = 0;
	b->cap = 0;
}

static int pbuf_push(path_buf *b, const char *comp, size_t *saved_len)
{
	size_t clen = strlen(comp);
	size_t sep = (b->len > 0 && b->data[b->len - 1] != '/') ? 1 : 0;
	size_t need = b->len + sep + clen + 1;
	if (need > b->cap) {
		size_t new_cap = b->cap * 2;
		while (new_cap < need)
			new_cap *= 2;
		char *p = (char *)realloc(b->data, new_cap);
		if (!p)
			return -1;
		b->data = p;
		b->cap = new_cap;
	}
	*saved_len = b->len;
	if (sep)
		b->data[b->len++] = '/';
	memcpy(b->data + b->len, comp, clen + 1);
	b->len += clen;
	return 0;
}

static void pbuf_pop(path_buf *b, size_t saved_len)
{
	b->len = saved_len;
	b->data[saved_len] = '\0';
}

typedef struct {
	char *name;
	git_oid oid;
} c_oid_entry;

typedef struct {
	c_oid_entry *data;
	size_t len;
	size_t cap;
} c_oid_vec;

static void ovec_init(c_oid_vec *v)
{
	v->data = NULL;
	v->len = 0;
	v->cap = 0;
}

static void ovec_free(c_oid_vec *v)
{
	for (size_t i = 0; i < v->len; i++)
		free(v->data[i].name);
	free(v->data);
	v->data = NULL;
	v->len = 0;
	v->cap = 0;
}

static int ovec_push(c_oid_vec *v, const char *name, size_t name_len, const git_oid *oid)
{
	if (v->len == v->cap) {
		size_t new_cap = v->cap ? v->cap * 2 : 32;
		c_oid_entry *p = (c_oid_entry *)realloc(v->data, new_cap * sizeof(c_oid_entry));
		if (!p)
			return -1;
		v->data = p;
		v->cap = new_cap;
	}
	char *copy = (char *)malloc(name_len + 1);
	if (!copy)
		return -1;
	memcpy(copy, name, name_len);
	copy[name_len] = '\0';
	v->data[v->len].name = copy;
	v->data[v->len].oid = *oid;
	v->len++;
	return 0;
}

/* Direct reverse-order build with zero C heap allocations per entry. */
CAMLprim value dune_git2_tree_list_immediate(value v_repo, value v_tree, value v_path)
{
	CAMLparam3(v_repo, v_tree, v_path);
	CAMLlocal5(v_list, v_cons, v_pair, v_name, v_kind);
	dune_git2_repo *r = Repo_val(v_repo);
	git_oid tree_oid;
	oid_of_val(&tree_oid, v_tree);
	git_tree *dir = NULL;
	if (lookup_subtree(&dir, r->repo, &tree_oid, String_val(v_path)) < 0)
		CAMLreturn(Val_emptylist);

	v_list = Val_emptylist;
	size_t count = git_tree_entrycount(dir);
	for (size_t i = count; i > 0; i--) {
		const git_tree_entry *e = git_tree_entry_byindex(dir, i - 1);
		git_object_t t = git_tree_entry_type(e);
		if (t == GIT_OBJECT_BLOB || t == GIT_OBJECT_TREE || t == GIT_OBJECT_COMMIT) {
			v_name = caml_copy_string(git_tree_entry_name(e));
			v_kind = val_entry_kind(t, git_tree_entry_id(e));
			v_pair = caml_alloc_small(2, 0);
			Field(v_pair, 0) = v_name;
			Field(v_pair, 1) = v_kind;
			v_cons = caml_alloc_small(2, 0);
			Field(v_cons, 0) = v_pair;
			Field(v_cons, 1) = v_list;
			v_list = v_cons;
		}
	}
	git_tree_free(dir);
	CAMLreturn(v_list);
}

static int walk_tree_rec(git_repository *repo, git_tree *tree,
                         path_buf *pbuf,
                         c_oid_vec *blobs, c_oid_vec *commits)
{
	size_t count = git_tree_entrycount(tree);
	for (size_t i = 0; i < count; i++) {
		const git_tree_entry *e = git_tree_entry_byindex(tree, i);
		size_t saved = 0;
		if (pbuf_push(pbuf, git_tree_entry_name(e), &saved) < 0)
			return -1;

		git_object_t t = git_tree_entry_type(e);
		int rc = 0;
		if (t == GIT_OBJECT_BLOB) {
			rc = ovec_push(blobs, pbuf->data, pbuf->len, git_tree_entry_id(e));
		} else if (t == GIT_OBJECT_COMMIT) {
			rc = ovec_push(commits, pbuf->data, pbuf->len, git_tree_entry_id(e));
		} else if (t == GIT_OBJECT_TREE) {
			git_tree *sub = NULL;
			if (git_tree_lookup(&sub, repo, git_tree_entry_id(e)) == 0) {
				rc = walk_tree_rec(repo, sub, pbuf, blobs, commits);
				git_tree_free(sub);
			}
		}
		pbuf_pop(pbuf, saved);
		if (rc < 0)
			return -1;
	}
	return 0;
}

static value ovec_to_assoc_list(const c_oid_vec *vec)
{
	CAMLparam0();
	CAMLlocal5(v_list, v_cons, v_pair, v_name, v_oid);
	v_list = Val_emptylist;
	for (size_t i = vec->len; i > 0; i--) {
		const c_oid_entry *e = &vec->data[i - 1];
		v_name = caml_copy_string(e->name);
		v_oid = val_of_oid(&e->oid);
		v_pair = caml_alloc_small(2, 0);
		Field(v_pair, 0) = v_name;
		Field(v_pair, 1) = v_oid;
		v_cons = caml_alloc_small(2, 0);
		Field(v_cons, 0) = v_pair;
		Field(v_cons, 1) = v_list;
		v_list = v_cons;
	}
	CAMLreturn(v_list);
}

CAMLprim value dune_git2_tree_list_blobs_recursive(value v_repo, value v_tree, value v_path)
{
	CAMLparam3(v_repo, v_tree, v_path);
	CAMLlocal3(v_blobs, v_commits, v_pair);
	dune_git2_repo *r = Repo_val(v_repo);
	git_oid tree_oid;
	oid_of_val(&tree_oid, v_tree);
	const char *path = String_val(v_path);
	git_tree *dir = NULL;
	if (lookup_subtree(&dir, r->repo, &tree_oid, path) < 0) {
		v_pair = caml_alloc_small(2, 0);
		Field(v_pair, 0) = Val_emptylist;
		Field(v_pair, 1) = Val_emptylist;
		CAMLreturn(v_pair);
	}

	path_buf pbuf;
	const char *init_prefix = (path[0] == '.' && path[1] == '\0') ? "" : path;
	if (pbuf_init(&pbuf, init_prefix) < 0) {
		git_tree_free(dir);
		caml_raise_out_of_memory();
	}
	while (pbuf.len > 0 && pbuf.data[pbuf.len - 1] == '/')
		pbuf.data[--pbuf.len] = '\0';

	c_oid_vec blobs, commits;
	ovec_init(&blobs);
	ovec_init(&commits);
	int rc = walk_tree_rec(r->repo, dir, &pbuf, &blobs, &commits);
	git_tree_free(dir);
	pbuf_free(&pbuf);
	if (rc < 0) {
		ovec_free(&blobs);
		ovec_free(&commits);
		caml_raise_out_of_memory();
	}

	v_blobs = ovec_to_assoc_list(&blobs);
	v_commits = ovec_to_assoc_list(&commits);
	ovec_free(&blobs);
	ovec_free(&commits);

	v_pair = caml_alloc_small(2, 0);
	Field(v_pair, 0) = v_blobs;
	Field(v_pair, 1) = v_commits;
	CAMLreturn(v_pair);
}

/* Pin the "packages/" git_tree* per root tree OID so opam-repository's ~200KB
 * packages tree stays parsed in memory across all package lookups. */
static git_tree *get_cached_packages_tree(dune_git2_repo *r, const git_oid *root_oid)
{
	for (int i = 0; i < PKGS_TREE_CACHE_SLOTS; i++) {
		if (r->pkgs_cache[i].valid && git_oid_equal(&r->pkgs_cache[i].root_oid, root_oid))
			return r->pkgs_cache[i].pkgs_tree;
	}

	git_tree *pkgs_tree = NULL;
	git_tree *root = NULL;
	if (git_tree_lookup(&root, r->repo, root_oid) == 0) {
		const git_tree_entry *pkgs_ent = git_tree_entry_byname(root, "packages");
		if (pkgs_ent && git_tree_entry_type(pkgs_ent) == GIT_OBJECT_TREE) {
			(void)git_tree_lookup(&pkgs_tree, r->repo, git_tree_entry_id(pkgs_ent));
		}
		git_tree_free(root);
	}

	unsigned int slot = r->pkgs_cache_next % PKGS_TREE_CACHE_SLOTS;
	r->pkgs_cache_next++;
	if (r->pkgs_cache[slot].valid && r->pkgs_cache[slot].pkgs_tree)
		git_tree_free(r->pkgs_cache[slot].pkgs_tree);
	r->pkgs_cache[slot].valid = 1;
	r->pkgs_cache[slot].root_oid = *root_oid;
	r->pkgs_cache[slot].pkgs_tree = pkgs_tree;
	return pkgs_tree;
}

CAMLprim value dune_git2_opam_package_versions(value v_repo, value v_tree, value v_pkg_name)
{
	CAMLparam3(v_repo, v_tree, v_pkg_name);
	CAMLlocal5(v_list, v_cons, v_pair, v_name, v_oid);
	dune_git2_repo *r = Repo_val(v_repo);
	git_oid root_oid;
	oid_of_val(&root_oid, v_tree);

	git_tree *pkgs_tree = get_cached_packages_tree(r, &root_oid);
	if (!pkgs_tree)
		CAMLreturn(Val_emptylist);

	const git_tree_entry *pkg_ent = git_tree_entry_byname(pkgs_tree, String_val(v_pkg_name));
	if (!pkg_ent || git_tree_entry_type(pkg_ent) != GIT_OBJECT_TREE)
		CAMLreturn(Val_emptylist);

	git_tree *pkg_tree = NULL;
	if (git_tree_lookup(&pkg_tree, r->repo, git_tree_entry_id(pkg_ent)) < 0)
		CAMLreturn(Val_emptylist);

	v_list = Val_emptylist;
	size_t count = git_tree_entrycount(pkg_tree);
	for (size_t i = count; i > 0; i--) {
		const git_tree_entry *ver_ent = git_tree_entry_byindex(pkg_tree, i - 1);
		if (git_tree_entry_type(ver_ent) != GIT_OBJECT_TREE)
			continue;
		git_tree *ver_tree = NULL;
		if (git_tree_lookup(&ver_tree, r->repo, git_tree_entry_id(ver_ent)) < 0)
			continue;
		const git_tree_entry *opam_ent = git_tree_entry_byname(ver_tree, "opam");
		if (opam_ent && git_tree_entry_type(opam_ent) == GIT_OBJECT_BLOB) {
			git_oid blob_oid = *git_tree_entry_id(opam_ent);
			git_tree_free(ver_tree);
			v_name = caml_copy_string(git_tree_entry_name(ver_ent));
			v_oid = val_of_oid(&blob_oid);
			v_pair = caml_alloc_small(2, 0);
			Field(v_pair, 0) = v_name;
			Field(v_pair, 1) = v_oid;
			v_cons = caml_alloc_small(2, 0);
			Field(v_cons, 0) = v_pair;
			Field(v_cons, 1) = v_list;
			v_list = v_cons;
		} else {
			git_tree_free(ver_tree);
		}
	}
	git_tree_free(pkg_tree);
	CAMLreturn(v_list);
}

/* ---- In-memory Git config blob parsing (.gitmodules) ---- */

typedef struct {
	char *section;
	char *key;
	char *val;
} cfg_entry;

typedef struct {
	cfg_entry *data;
	size_t len;
	size_t cap;
} cfg_vec;

static void cfg_vec_free(cfg_vec *v)
{
	for (size_t i = 0; i < v->len; i++) {
		free(v->data[i].section);
		free(v->data[i].key);
		free(v->data[i].val);
	}
	free(v->data);
}

static int cfg_collect_cb(const char *section, const char *key, const char *val, void *payload)
{
	cfg_vec *v = (cfg_vec *)payload;
	if (v->len == v->cap) {
		size_t new_cap = v->cap ? v->cap * 2 : 16;
		cfg_entry *p = (cfg_entry *)realloc(v->data, new_cap * sizeof(cfg_entry));
		if (!p)
			return -1;
		v->data = p;
		v->cap = new_cap;
	}
	char *s = dune_strdup(section);
	char *k = dune_strdup(key);
	char *vl = dune_strdup(val);
	if (!s || !k || !vl) {
		free(s);
		free(k);
		free(vl);
		return -1;
	}
	v->data[v->len].section = s;
	v->data[v->len].key = k;
	v->data[v->len].val = vl;
	v->len++;
	return 0;
}

CAMLprim value dune_git2_parse_config_blob(value v_data)
{
	CAMLparam1(v_data);
	CAMLlocal5(v_list, v_cons, v_triple, v_sec, v_key);
	CAMLlocal1(v_val);
	cfg_vec vec = { NULL, 0, 0 };
	int err = dune_git2_config_parse_memory(
		String_val(v_data), caml_string_length(v_data), cfg_collect_cb, &vec);
	if (err < 0) {
		cfg_vec_free(&vec);
		CAMLreturn(val_git_error("failed to parse git config blob"));
	}
	v_list = Val_emptylist;
	for (size_t i = vec.len; i > 0; i--) {
		cfg_entry *e = &vec.data[i - 1];
		v_sec = caml_copy_string(e->section);
		v_key = caml_copy_string(e->key);
		v_val = caml_copy_string(e->val);
		v_triple = caml_alloc_small(3, 0);
		Field(v_triple, 0) = v_sec;
		Field(v_triple, 1) = v_key;
		Field(v_triple, 2) = v_val;
		v_cons = caml_alloc_small(2, 0);
		Field(v_cons, 0) = v_triple;
		Field(v_cons, 1) = v_list;
		v_list = v_cons;
	}
	cfg_vec_free(&vec);
	CAMLreturn(val_ok(v_list));
}

/* ---- Direct in-process checkout (runtime lock released) ---- */

static int valid_entry_name(const char *name)
{
	if (!name || name[0] == '\0')
		return 0;
	if (name[0] == '.' && (name[1] == '\0' || (name[1] == '.' && name[2] == '\0')))
		return 0;
	for (const char *p = name; *p; p++) {
		if (*p == '/' || *p == '\\')
			return 0;
	}
	return 1;
}

#ifdef _WIN32
static wchar_t *utf8_to_wide_path(const char *utf8)
{
	int wlen = MultiByteToWideChar(CP_UTF8, 0, utf8, -1, NULL, 0);
	if (wlen <= 0)
		return NULL;
	wchar_t *wbuf = (wchar_t *)malloc((size_t)wlen * sizeof(wchar_t));
	if (!wbuf)
		return NULL;
	if (MultiByteToWideChar(CP_UTF8, 0, utf8, -1, wbuf, wlen) <= 0) {
		free(wbuf);
		return NULL;
	}
	for (int i = 0; i < wlen; i++) {
		if (wbuf[i] == L'/')
			wbuf[i] = L'\\';
	}
	return wbuf;
}

static int dune_mkdir_one(const char *path)
{
	wchar_t *wpath = utf8_to_wide_path(path);
	if (!wpath) {
		errno = ENOMEM;
		return -1;
	}
	int rc = _wmkdir(wpath);
	free(wpath);
	return rc;
}

static int dune_open_write(const char *path, int perm)
{
	(void)perm;
	wchar_t *wpath = utf8_to_wide_path(path);
	if (!wpath) {
		errno = ENOMEM;
		return -1;
	}
	int fd = _wopen(wpath, _O_WRONLY | _O_CREAT | _O_TRUNC | _O_BINARY, _S_IREAD | _S_IWRITE);
	free(wpath);
	return fd;
}

static int write_all(int fd, const char *buf, size_t len)
{
	while (len > 0) {
		unsigned int chunk = (len > 1073741824) ? 1073741824U : (unsigned int)len;
		int n = _write(fd, buf, chunk);
		if (n <= 0) {
			if (n < 0 && errno == EINTR)
				continue;
			return -1;
		}
		buf += n;
		len -= (size_t)n;
	}
	return 0;
}

#define dune_close _close
#else
static int dune_mkdir_one(const char *path)
{
	return mkdir(path, 0755);
}

static int dune_open_write(const char *path, int perm)
{
	return open(path, O_WRONLY | O_CREAT | O_TRUNC | O_BINARY, perm);
}

static int write_all(int fd, const char *buf, size_t len)
{
	while (len > 0) {
		size_t chunk = (len > 1073741824) ? 1073741824 : len;
		ssize_t n = write(fd, buf, chunk);
		if (n <= 0) {
			if (n < 0 && errno == EINTR)
				continue;
			return -1;
		}
		buf += n;
		len -= (size_t)n;
	}
	return 0;
}

#define dune_close close
#endif

static int ensure_dir(const char *path)
{
	if (dune_mkdir_one(path) == 0)
		return 0;
	if (errno == EEXIST)
		return 0;
	return -1;
}

static int mkdir_p(const char *path)
{
	char *tmp = dune_strdup(path);
	if (!tmp) {
		errno = ENOMEM;
		return -1;
	}
	size_t len = strlen(tmp);
	while (len > 1 && (tmp[len - 1] == '/' || tmp[len - 1] == '\\'))
		tmp[--len] = '\0';
	for (char *p = tmp + 1; *p; p++) {
		if (*p == '/' || *p == '\\') {
#ifdef _WIN32
			if (p - tmp == 2 && tmp[1] == ':')
				continue;
#endif
			char saved = *p;
			*p = '\0';
			if (ensure_dir(tmp) < 0) {
				free(tmp);
				return -1;
			}
			*p = saved;
		}
	}
	int rc = ensure_dir(tmp);
	free(tmp);
	return rc;
}

static int checkout_tree_rec(git_repository *repo, git_odb *odb,
                             const git_oid *tree_oid, path_buf *pbuf,
                             char *err_buf, size_t err_buf_sz)
{
	char ebuf[128];
	if (ensure_dir(pbuf->data) < 0) {
		dune_strerror(errno, ebuf, sizeof(ebuf));
		snprintf(err_buf, err_buf_sz, "mkdir(%.200s): %.120s", pbuf->data, ebuf);
		return -1;
	}
	git_tree *tree = NULL;
	if (git_tree_lookup(&tree, repo, tree_oid) < 0) {
		const git_error *e = git_error_last();
		snprintf(err_buf, err_buf_sz, "git_tree_lookup: %.200s",
		         (e && e->message) ? e->message : "unknown error");
		return -1;
	}

	size_t count = git_tree_entrycount(tree);
	int rc = 0;
	for (size_t i = 0; i < count && rc == 0; i++) {
		const git_tree_entry *e = git_tree_entry_byindex(tree, i);
		const char *nm = git_tree_entry_name(e);
		if (!valid_entry_name(nm)) {
			snprintf(err_buf, err_buf_sz, "invalid git tree entry name: %.200s", nm ? nm : "");
			rc = -1;
			break;
		}
		size_t saved = 0;
		if (pbuf_push(pbuf, nm, &saved) < 0) {
			snprintf(err_buf, err_buf_sz, "out of memory");
			rc = -1;
			break;
		}

		git_filemode_t mode = git_tree_entry_filemode(e);
		const git_oid *oid = git_tree_entry_id(e);
		if (mode == GIT_FILEMODE_TREE) {
			rc = checkout_tree_rec(repo, odb, oid, pbuf, err_buf, err_buf_sz);
		} else if (mode == GIT_FILEMODE_COMMIT) {
			if (ensure_dir(pbuf->data) < 0) {
				dune_strerror(errno, ebuf, sizeof(ebuf));
				snprintf(err_buf, err_buf_sz, "mkdir(%.200s): %.120s", pbuf->data, ebuf);
				rc = -1;
			}
		} else if (mode == GIT_FILEMODE_LINK) {
			git_odb_object *obj = NULL;
			if (git_odb_read(&obj, odb, oid) < 0 ||
			    git_odb_object_type(obj) != GIT_OBJECT_BLOB) {
				if (obj)
					git_odb_object_free(obj);
				snprintf(err_buf, err_buf_sz, "git_odb_read failed for symlink %.200s", pbuf->data);
				rc = -1;
			} else {
				size_t sz = git_odb_object_size(obj);
				char *target = (char *)malloc(sz + 1);
				if (!target) {
					snprintf(err_buf, err_buf_sz, "out of memory");
					rc = -1;
				} else {
					if (sz > 0)
						memcpy(target, git_odb_object_data(obj), sz);
					target[sz] = '\0';
#ifndef _WIN32
					(void)unlink(pbuf->data);
					if (symlink(target, pbuf->data) < 0) {
						dune_strerror(errno, ebuf, sizeof(ebuf));
						snprintf(err_buf, err_buf_sz, "symlink(%.140s -> %.140s): %.120s",
						         pbuf->data, target, ebuf);
						rc = -1;
					}
#else
					int fd = dune_open_write(pbuf->data, 0644);
					if (fd < 0 || write_all(fd, target, sz) < 0) {
						dune_strerror(errno, ebuf, sizeof(ebuf));
						snprintf(err_buf, err_buf_sz, "write(%.200s): %.120s", pbuf->data, ebuf);
						rc = -1;
					}
					if (fd >= 0)
						dune_close(fd);
#endif
					free(target);
				}
				git_odb_object_free(obj);
			}
		} else if (mode == GIT_FILEMODE_BLOB || mode == GIT_FILEMODE_BLOB_EXECUTABLE) {
			git_odb_object *obj = NULL;
			if (git_odb_read(&obj, odb, oid) < 0 ||
			    git_odb_object_type(obj) != GIT_OBJECT_BLOB) {
				if (obj)
					git_odb_object_free(obj);
				snprintf(err_buf, err_buf_sz, "git_odb_read failed for %.200s", pbuf->data);
				rc = -1;
			} else {
				int perm = (mode == GIT_FILEMODE_BLOB_EXECUTABLE) ? 0755 : 0644;
				int fd = dune_open_write(pbuf->data, perm);
				if (fd < 0) {
					dune_strerror(errno, ebuf, sizeof(ebuf));
					snprintf(err_buf, err_buf_sz, "open(%.200s): %.120s", pbuf->data, ebuf);
					rc = -1;
				} else {
					if (write_all(fd, (const char *)git_odb_object_data(obj),
					              git_odb_object_size(obj)) < 0) {
						dune_strerror(errno, ebuf, sizeof(ebuf));
						snprintf(err_buf, err_buf_sz, "write(%.200s): %.120s", pbuf->data, ebuf);
						rc = -1;
					}
					if (dune_close(fd) < 0 && rc == 0) {
						dune_strerror(errno, ebuf, sizeof(ebuf));
						snprintf(err_buf, err_buf_sz, "close(%.200s): %.120s", pbuf->data, ebuf);
						rc = -1;
					}
				}
				git_odb_object_free(obj);
			}
		}
		pbuf_pop(pbuf, saved);
	}
	git_tree_free(tree);
	return rc;
}

typedef struct {
	char *dest;
	git_oid tree;
} checkout_item;

CAMLprim value dune_git2_checkout_trees(value v_repo_path, value v_items)
{
	CAMLparam2(v_repo_path, v_items);
	mlsize_t n = Wosize_val(v_items);
	char *repo_path = dune_strdup(String_val(v_repo_path));
	checkout_item *items = (checkout_item *)calloc(n ? n : 1, sizeof(checkout_item));
	if (!repo_path || !items) {
		free(repo_path);
		free(items);
		caml_raise_out_of_memory();
	}
	for (mlsize_t i = 0; i < n; i++) {
		value pair = Field(v_items, i);
		items[i].dest = dune_strdup(String_val(Field(pair, 0)));
		if (!items[i].dest) {
			for (mlsize_t j = 0; j < i; j++)
				free(items[j].dest);
			free(items);
			free(repo_path);
			caml_raise_out_of_memory();
		}
		oid_of_val(&items[i].tree, Field(pair, 1));
	}

	char err_buf[512];
	err_buf[0] = '\0';
	int rc = 0;

	caml_release_runtime_system();
	git_repository *repo = NULL;
	git_odb *odb = NULL;
	if (git_repository_open_ext(&repo, repo_path, GIT_REPOSITORY_OPEN_NO_SEARCH, NULL) < 0) {
		const git_error *e = git_error_last();
		snprintf(err_buf, sizeof(err_buf), "git_repository_open_ext: %.200s",
		         (e && e->message) ? e->message : "unknown error");
		rc = -1;
	} else if (git_repository_odb(&odb, repo) < 0) {
		const git_error *e = git_error_last();
		snprintf(err_buf, sizeof(err_buf), "git_repository_odb: %.200s",
		         (e && e->message) ? e->message : "unknown error");
		rc = -1;
	} else {
		for (mlsize_t i = 0; i < n && rc == 0; i++) {
			if (mkdir_p(items[i].dest) < 0) {
				char ebuf[128];
				dune_strerror(errno, ebuf, sizeof(ebuf));
				snprintf(err_buf, sizeof(err_buf), "mkdir_p(%.200s): %.120s",
				         items[i].dest, ebuf);
				rc = -1;
				break;
			}
			path_buf pbuf;
			if (pbuf_init(&pbuf, items[i].dest) < 0) {
				snprintf(err_buf, sizeof(err_buf), "out of memory");
				rc = -1;
				break;
			}
			rc = checkout_tree_rec(repo, odb, &items[i].tree, &pbuf, err_buf, sizeof(err_buf));
			pbuf_free(&pbuf);
		}
	}
	if (odb)
		git_odb_free(odb);
	if (repo)
		git_repository_free(repo);
	caml_acquire_runtime_system();

	for (mlsize_t i = 0; i < n; i++)
		free(items[i].dest);
	free(items);
	free(repo_path);

	if (rc < 0)
		CAMLreturn(val_error(caml_copy_string(err_buf)));
	CAMLreturn(val_ok(Val_unit));
}
