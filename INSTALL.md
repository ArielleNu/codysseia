The necessary packages that are needed to run this program are csv, and bogue.

One can install either one through "opam install <package>"

Then within the data folder (or somewhere easily accesible) should be a csv that would be used for both taking songs and also for training the model. A trained model can be created through the following command:

music_recommender train <data_path> <model_path> <k> <max_iters>

This assumes "dune build" was ran prior.

Once this is done, the command "dune exec bin/ui.exe" should open up the GUI. From here a splash-screen will pop up and a recommendation mode must be selected. Clicking one of these mode buttons will lead to the main dashboard (opens up as a separate window) from which we can specify our dataset csv location (ex. data/merged_songs.csv) with no quotations around it, load it, and then add seeds for artist names or songs, and then click the recommend button to recieve a playlist of recommended songs.

(Just to note, the UI is slightly affected when the window size of the program is changed.)
