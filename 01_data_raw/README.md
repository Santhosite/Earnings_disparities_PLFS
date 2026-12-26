# Raw data: Periodic Labour Force Survey (PLFS) 2022-23

These files are **not included in the repository**. Download them and save them in this folder.

**Survey:** Periodic Labour Force Survey, annual round July 2022 – June 2023 (NSO, MoSPI). Catalogue ID `DDI-IND-CSO-PLFS-2022-23`.

**Where to get it:** MoSPI microdata catalogue, <https://microdata.gov.in>. Search for "PLFS 2022-23". Registration is free.

**Files needed.** These are tab-delimited text with no header row, as exported by the author. Keep these names exactly:

| File | Level | Visit |
|---|---|---|
| `hhv1.txt` | Household | First visit (rural + urban) |
| `perv1.txt` | Person | First visit |
| `hhrv.txt` | Household | Revisits (urban only) |
| `perrv.txt` | Person | Revisits |

MoSPI also distributes PLFS as fixed-width text files with a data layout (Excel). If you download that version, convert each file to tab-delimited text with the columns in layout order, or adapt the `read.delim()` calls in `03_scripts/01_clean_merge.R`. The scripts pick columns by position (`V3`, `V21`, …) using the layout for this round.
