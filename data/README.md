# Data

This folder is empty on purpose. The analysis uses WhoGov version 4.0 (Nyrup and Bramwell 2020), which is not redistributed here.

## Files to download

Project page: https://www.sv.uio.no/isv/english/research/projects/getgov/whogov-4.0/

| Save as | Content | Size |
|---|---|---|
| `WhoGov_within_V4.0.xlsx` | individual level, one row per member-year | about 31 MB |
| `WhoGov_crosssectional_V4.0.xlsx` | country-year level | about 2 MB |

The script also accepts the names `WhoGov_within_V4_0.xlsx` and `WhoGov_crosssectional_V4_0.xlsx`. Do not rename or edit the contents of the files: the script reads every column as text and cleans it itself.

## Then

Run the script from the repository root:

```
LANG=C.UTF-8 Rscript code/whogov_portfolio_analysis.R
```

If a file is missing, the script stops and prints the folder it searched and the names it looked for.

## Citation

- Nyrup, Jacob, and Stuart Bramwell (2020). Who Governs? A New Global Dataset on Members of Cabinets. *American Political Science Review* 114(4): 1366-1374. https://doi.org/10.1017/S0003055420000490
- Nyrup, Jacob, Stuart Bramwell, and Gustav Lönn (2026). WhoGov, version 4.0 [Research note]. https://whogov.net/documents/researchnote_v4.pdf
