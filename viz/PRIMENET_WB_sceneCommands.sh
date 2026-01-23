# Merge scenes from different scene files
WorkDir="/Users/ss2569/Desktop/Research/Manuscripts/UnderReview/NeuroImageIssueMovie.manuscript/analysis/FCTemplate/MovieRest_MainFigures"
OutputScene="NeuroImage.MovieRest.MainFigures_Trial.scene"
SceneFile="NeuroImage.MovieRest.MainFigures.scene"

wb_command -scene-file-merge ${WorkDir}/${OutputScene} -scene-file ${WorkDir}/${SceneFile} -scene-file ${WorkDir}/${SceneFile}; 


