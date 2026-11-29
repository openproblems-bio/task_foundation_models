"""OpenProblems.bio `task_foundation_models` method: Strictly Pure Raw-Data Observer Algebra (`multiobserver`).

Enforces the Raw-Data Axiom (WE CANNOT CHANGE THE DATA, WE DO NOT KNOW WHAT IS NOISE):
  1. Zero `sklearn` imports, zero PCA truncation (`max_dim=None`), zero HVG gene dropping, and all
     normalized/nosink/PCA-reduced variants (`layers["normalized"]`, `obsm["X_pca"]`, `*_nosink`) are dropped.
  2. When `--fm_views_npz` is provided, loads unreduced raw foundation-model representations
     (`gf2_cls` 768-D, `scgpt_cls` 512-D, `esm2_emb` 480-D) alongside 100% unmodified raw
     `layers["counts"]`; when omitted, partitions ALL raw genes from `layers["counts"]` into
     M = 3 disjoint panels (`0::3`, `1::3`, `2::3`) with `max_dim=None`.
  3. Fits unsupervised Two-Level Laird-Ware `MultiObserverCalculus(max_dim=None, groups=batch)` on
     training donors to extract the Fisher + PoE Bures-aligned consensus state `X_emb` (`calc.infer_aligned`),
     and fits `HarmonicClassificationMultiObserver(joint=True, harmonics="auto", max_dim=None, groups=batch)`
     strictly on training donors to predict `obs["label_pred"]` on `input_test`.
"""

from __future__ import annotations

import argparse
import sys
import tomllib
from pathlib import Path

import anndata as ad
import numpy as np
import pandas as pd
import scipy.sparse as sp
from multiobserver import (
    HarmonicClassificationMultiObserver,
    Linear,
    Log1p,
    MultiObserverCalculus,
    Observer,
)

## VIASH START
par = {
    "input_train": "resources_test/task_template/cxg_mouse_pancreas_atlas/train.h5ad",
    "input_test": "resources_test/task_template/cxg_mouse_pancreas_atlas/test.h5ad",
    "output": "output.h5ad",
    "fm_views_npz": "",
    "output_full_emb": "",
    "output_model": "",
    "k_candidates": None,
    "n_iter": 35,
    "profile": "best",
    "device": "auto",
}
meta = {"name": "observer_algebra", "resources_dir": str(Path(__file__).resolve().parent)}
## VIASH END

RES_DIR = Path(meta.get("resources_dir", Path(__file__).resolve().parent))


def _load_project_toml(profile: str = "best") -> dict:
    fname = "project.strict.toml" if str(profile).strip().lower() == "strict" else "project.toml"
    p = RES_DIR / fname
    if not p.is_file():
        p = RES_DIR / "project.toml"
    return tomllib.loads(p.read_text(encoding="utf-8")) if p.is_file() else {}


def _build_unit_from_spec(ospec: dict, default_label: str, default_unit: str = "linear") -> Linear | Log1p:
    u = str(ospec.get("unit", default_unit)).strip().lower()
    sp_pol = str(ospec.get("scale_policy", "per_channel"))
    ep_pol = str(ospec.get("exposure", "none"))
    return Log1p(default_label, scale_policy=sp_pol, exposure=ep_pol) if u == "log1p" else Linear(default_label, scale_policy=sp_pol, exposure=ep_pol)


def _override_par_from_cli(defaults: dict) -> dict:
    if len(sys.argv) <= 1:
        return defaults
    p = argparse.ArgumentParser(description="OpenProblems task_foundation_models: Pure Raw-Data Observer Algebra")
    p.add_argument("--input_train", default=defaults["input_train"])
    p.add_argument("--input_test", default=defaults["input_test"])
    p.add_argument("--output", default=defaults["output"])
    p.add_argument("--seed", type=int, default=int(defaults.get("seed") or 0))
    p.add_argument("--fm_views_npz", default=str(defaults.get("fm_views_npz") or ""))
    p.add_argument("--output_full_emb", default=str(defaults.get("output_full_emb") or ""))
    p.add_argument("--output_model", default=str(defaults.get("output_model") or ""))
    p.add_argument("--k_candidates", type=int, nargs="*", default=list(defaults.get("k_candidates") or []))
    p.add_argument("--n_iter", type=int, default=int(defaults["n_iter"]))
    p.add_argument("--profile", choices=["best", "strict"], default=str(defaults.get("profile", "best")))
    p.add_argument("--device", default=str(defaults.get("device", "auto")))
    args = p.parse_args()
    out = dict(defaults)
    out.update(
        {
            "input_train": args.input_train,
            "input_test": args.input_test,
            "output": args.output,
            "fm_views_npz": args.fm_views_npz,
            "output_full_emb": args.output_full_emb,
            "output_model": args.output_model,
            "k_candidates": args.k_candidates,
            "n_iter": args.n_iter,
            "profile": args.profile,
            "device": args.device,
        }
    )
    return out


def _get_raw_counts(adata: ad.AnnData) -> sp.csr_matrix:
    if "counts" in adata.layers:
        mat = adata.layers["counts"]
    elif adata.raw is not None and adata.raw.X is not None and adata.raw.shape == adata.shape:
        mat = adata.raw.X
    elif adata.X is not None:
        mat = adata.X
    else:
        raise KeyError("Expected raw `layers['counts']` in input AnnData.")
    return mat.tocsr().astype(np.float64) if sp.issparse(mat) else sp.csr_matrix(np.asarray(mat, dtype=np.float64))


def run(cfg: dict, method_name: str) -> None:
    print(">> Loading input_train and input_test AnnData (dropping normalized/PCA variants, raw counts only)...", flush=True)
    ad_tr = ad.read_h5ad(cfg["input_train"])
    ad_te = ad.read_h5ad(cfg["input_test"])

    label_col = "label" if "label" in ad_tr.obs else "cell_type"
    y_tr = ad_tr.obs[label_col].astype(str).to_numpy()
    b_tr = ad_tr.obs["batch"].astype(str).to_numpy() if "batch" in ad_tr.obs else None
    b_te = ad_te.obs["batch"].astype(str).to_numpy() if "batch" in ad_te.obs else None
    use_groups = b_tr is not None and len(np.unique(b_tr)) >= 2

    x_tr_counts = _get_raw_counts(ad_tr)
    x_te_counts = _get_raw_counts(ad_te)

    fm_npz_str = str(cfg.get("fm_views_npz") or "").strip()
    full_tr_idx: np.ndarray | None = None
    full_te_idx: np.ndarray | None = None
    full_n_cells = ad_tr.n_obs + ad_te.n_obs

    profile = str(cfg.get("profile", "best")).strip().lower()
    proj = _load_project_toml(profile)
    ospecs = proj.get("observer_specs") or {}
    views_tr: dict[str, Observer] = {}
    views_te: dict[str, Observer] = {}

    if fm_npz_str and Path(fm_npz_str).is_file():
        print(f">> Loading unreduced raw foundation-model representations from {fm_npz_str} (profile={profile!r})...", flush=True)
        z = np.load(fm_npz_str, allow_pickle=False)
        files_set = set(z.files)
        if {"gf2_cls", "scgpt_cls", "esm2_emb"}.issubset(files_set):
            raw_keys = [
                ("Geneformer_V2_CLS", "gf2_cls", "gf2_raw"),
                ("scGPT_CLS", "scgpt_cls", "scgpt_raw"),
                ("ESM2_Protein", "esm2_emb", "esm2_raw"),
            ]
            full_n_cells = int(z["gf2_cls"].shape[0])
            if "tr_idx" in files_set and "te_idx" in files_set:
                full_tr_idx = np.asarray(z["tr_idx"], dtype=np.int64)
                full_te_idx = np.asarray(z["te_idx"], dtype=np.int64)
            elif "obs_names" in files_set:
                ref_obs = np.asarray(z["obs_names"], dtype=str)
                obs_to_pos = {o: idx for idx, o in enumerate(ref_obs)}
                full_tr_idx = np.array([obs_to_pos[str(o)] for o in ad_tr.obs_names], dtype=np.int64)
                full_te_idx = np.array([obs_to_pos[str(o)] for o in ad_te.obs_names], dtype=np.int64)
            elif "tr_mask" in files_set and "te_mask" in files_set:
                full_tr_idx = np.flatnonzero(np.asarray(z["tr_mask"], dtype=bool))
                full_te_idx = np.flatnonzero(np.asarray(z["te_mask"], dtype=bool))
            elif full_n_cells == ad_tr.n_obs + ad_te.n_obs:
                full_tr_idx = np.arange(ad_tr.n_obs, dtype=np.int64)
                full_te_idx = np.arange(ad_tr.n_obs, full_n_cells, dtype=np.int64)

            if full_tr_idx is not None and full_te_idx is not None:
                for obs_nm, npz_k, unit_lbl in raw_keys:
                    arr_all = np.asarray(z[npz_k], dtype=np.float64)
                    u_fm = _build_unit_from_spec(ospecs.get(obs_nm, {}), unit_lbl, "linear")
                    views_tr[obs_nm] = Observer(arr_all[full_tr_idx], u_fm)
                    views_te[obs_nm] = Observer(arr_all[full_te_idx], u_fm)
                u_cnt = _build_unit_from_spec(
                    ospecs.get("Raw_Transcriptome_Counts", {"unit": "log1p", "scale_policy": "isotropic", "exposure": "none"}),
                    "counts",
                    "log1p",
                )
                views_tr["Raw_Transcriptome_Counts"] = Observer(x_tr_counts, u_cnt)
                views_te["Raw_Transcriptome_Counts"] = Observer(x_te_counts, u_cnt)

    if not views_tr:
        u_gp = _build_unit_from_spec(ospecs.get("GenePanel", {"unit": "log1p", "scale_policy": "isotropic", "exposure": "cp10k"}), "counts", "log1p")
        print(f">> Partitioning ALL raw count genes into 3 disjoint observer panels (unit={u_gp!r}, max_dim=None)...", flush=True)
        for p_idx in range(3):
            views_tr[f"GenePanel_{p_idx + 1}"] = Observer(x_tr_counts[:, p_idx::3], u_gp)
            views_te[f"GenePanel_{p_idx + 1}"] = Observer(x_te_counts[:, p_idx::3], u_gp)

    sum_d = sum(int(w.data.shape[1]) for w in views_tr.values())
    max_d = max(int(w.data.shape[1]) for w in views_tr.values())
    max_k = min(sum_d - max_d, ad_tr.n_obs - 5)
    raw_cands = cfg.get("k_candidates") or (proj.get("openproblems") or {}).get("k_candidates") or []
    k_cands = ([int(k) for k in raw_cands if 1 <= int(k) <= max_k] or None) if raw_cands else None
    raw_unsup_cands = cfg.get("k_candidates") or (proj.get("openproblems") or {}).get("unsupervised_k_candidates") or raw_cands
    unsup_k_cands = ([int(k) for k in raw_unsup_cands if 1 <= int(k) <= max_k] or None) if raw_unsup_cands else None
    dev_req = str(cfg.get("device", "auto"))

    print(
        f">> [1/2] Fitting unsupervised MultiObserverCalculus(max_dim=None, groups={use_groups}, "
        f"observers={ {k: int(v.data.shape[1]) for k, v in views_tr.items()} }, k_candidates={unsup_k_cands})...",
        flush=True,
    )
    calc = MultiObserverCalculus(
        k=None,
        k_candidates=unsup_k_cands,
        max_dim=None,
        n_iter=int(cfg["n_iter"]),
        device=dev_req,
    ).fit(views_tr, groups=b_tr if use_groups else None, allow_monotonic=True)
    print(f">> Unsupervised consensus k_={calc.k_} (LOO-R^2={calc.k_cv_scores_.get(calc.k_, float('nan')):.4f})", flush=True)

    z_tr_cons = np.asarray(calc.infer_aligned(views_tr, groups=b_tr if use_groups else None).latent, dtype=np.float32)
    z_te_cons = np.asarray(calc.infer_aligned(views_te, groups=b_te if use_groups else None).latent, dtype=np.float32)

    print(
        f">> [2/2] Fitting supervised HarmonicClassificationMultiObserver(joint=True, harmonics='auto', "
        f"max_dim=None, groups={use_groups})...",
        flush=True,
    )
    clf_mo = HarmonicClassificationMultiObserver(
        k=None,
        k_candidates=k_cands,
        joint=True,
        harmonics="auto",
        harmonics_candidates=None,
        max_dim=None,
        n_iter=int(cfg["n_iter"]),
        device=dev_req,
    ).fit(views_tr, y_tr, groups=b_tr if use_groups else None, allow_monotonic=True)

    out_model = str(cfg.get("output_model") or "").strip()
    if out_model:
        mdl_p = Path(out_model)
        mdl_p.parent.mkdir(parents=True, exist_ok=True)
        clf_mo.save_npz(mdl_p)
        print(f">> Saved pure raw-unit HarmonicClassificationMultiObserver .npz -> {mdl_p}", flush=True)

    label_pred = clf_mo.predict(views_te, groups=b_te if use_groups else None)
    print(f">> Supervised k_={clf_mo.k_}, harmonics_={clf_mo.harmonics_}", flush=True)

    uns_out = {
        "method_id": str(method_name),
        "dataset_id": str(ad_te.uns.get("dataset_id", ad_tr.uns.get("dataset_id", "unknown"))),
        "normalization_id": str(ad_te.uns.get("normalization_id", ad_tr.uns.get("normalization_id", "counts"))),
    }
    output = ad.AnnData(
        obs=pd.DataFrame({"label_pred": label_pred.astype(str)}, index=ad_te.obs.index),
        obsm={"X_emb": z_te_cons},
        uns=uns_out,
    )
    print(f">> Writing foundation_models prediction ({len(label_pred)} test cells) -> {cfg['output']}", flush=True)
    output.write_h5ad(cfg["output"], compression="gzip")

    out_full_str = str(cfg.get("output_full_emb") or "").strip()
    if out_full_str:
        z_all = np.empty((full_n_cells, z_tr_cons.shape[1]), dtype=np.float32)
        if full_tr_idx is not None and full_te_idx is not None:
            z_all[full_tr_idx] = z_tr_cons
            z_all[full_te_idx] = z_te_cons
        else:
            z_all[: len(z_tr_cons)] = z_tr_cons
            z_all[len(z_tr_cons) :] = z_te_cons
        ad_full = ad.AnnData(obsm={"X_emb": z_all}, uns=dict(uns_out))
        ad_full.write_h5ad(out_full_str, compression="gzip")
        print(f">> Wrote full consensus embedding ({z_all.shape}) -> {out_full_str}", flush=True)


if __name__ == "__main__":
    run(_override_par_from_cli(par), meta["name"])
