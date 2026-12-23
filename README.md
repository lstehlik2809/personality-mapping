# Dimensional Traits vs. Personality Types

[Open the interactive map](https://lstehlik2809.github.io/personality-mapping/)

## Browser version

Open [docs/index.html](docs/index.html) directly, or serve the contents of `docs/` together on a static host. All four files are local. The visualization runs offline without R, a build step or a backend. The [animated walkthrough](interactive_dataviz.gif) is for the accompanying article.

The map lets readers explore variation within groups. It opens on cluster 10, the largest assigned group. Select a dot or a numbered button to change the profile chart. Gray dots belong to no cluster. Hiding them affects only the map. All shares use the 10,000-person sample as their denominator.

The map preserves the original UMAP coordinates to six decimal places and the HDBSCAN assignments. Each row of `docs/profiles.js` corresponds to one row of `data/percentile_data.RDS`, in source order. The last five numbers are the five empirical percentile ranks multiplied by 100. The line shows the arithmetic mean of those ranks for each trait. The optional bars show the 10th to 90th percentiles within the selection, using linear interpolation. The text below the chart describes the widest of these five intervals.

## Background
Sharing an interactive dataviz showing why cramming the complexity of personality into a few types just doesn’t work.

For a guest lecture I’m giving on personality in the business world, I built a simple interactive dataviz that clearly demonstrates just how futile (and a bit naïve) it is to try to squeeze the huge variability of personality characteristics into a handful of types like… [insert your favorite typology 😉].

The dataviz uses a sample of 10k Big Five profiles from [Johnson’s IPIP-NEO-300 dataset](https://osf.io/wxvth/files/osfstorage). With a 3D scatter plot, profile line chart, UMAP dimensionality reduction, and the HDBSCAN clustering algorithm, it shows that even when groups of people with similar profiles do appear—and are large enough to matter (say, at least 1% of the population)—they still show pretty high within-group variability. On top of that, a big chunk (actually, the majority) of profiles can’t be assigned to any stable cluster at all, ending up as “noise” points in HDBSCAN’s terms.

If you find it useful for your teaching or training, check out the dataviz [here](https://lstehlik2809.github.io/personality-mapping/). If you want to download the data and code to run it locally, you will find it in this GitHub repo.
