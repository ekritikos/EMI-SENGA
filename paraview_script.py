#### import the simple module from the paraview
from paraview.simple import *
import glob
import numpy as np
#### disable automatic camera reset on 'Show'
paraview.simple._DisableFirstRenderCameraReset()

filename='dataa*.csv'

# create a new 'CSV Reader'
dataa = CSVReader(registrationName=filename, FileName=['/home/ekritikos/Software/SENGA/standard_2v2.1/'+filename])

# get animation scene
animationScene1 = GetAnimationScene()

# update animation scene based on data timesteps
animationScene1.UpdateAnimationUsingDataTimeSteps()

# Create a new 'SpreadSheet View'
spreadSheetView1 = CreateView('SpreadSheetView')
spreadSheetView1.ColumnToSort = ''
spreadSheetView1.BlockSize = 1024

# show data in view
dataaDisplay = Show(dataa, spreadSheetView1, 'SpreadSheetRepresentation')

# get layout
layout1 = GetLayoutByName("Layout #1")

# add view to a layout so it's visible in UI
AssignViewToLayout(view=spreadSheetView1, layout=layout1, hint=0)

# find view
renderView1 = FindViewOrCreate('RenderView1', viewtype='RenderView')

# update the view to ensure updated data information
renderView1.Update()

# update the view to ensure updated data information
spreadSheetView1.Update()

# create a new 'Table To Structured Grid'
tableToStructuredGrid1 = TableToStructuredGrid(registrationName='TableToStructuredGrid1', Input=dataa)

# find table properties
dat_files=glob.glob(filename)
x,y,z = np.loadtxt(dat_files[0],skiprows=1,delimiter=',',unpack=True,usecols=(0,1,2))
points_x = np.unique(x).size
points_y = np.unique(y).size
points_z = np.unique(z).size

tableToStructuredGrid1.WholeExtent = [1, points_x, 1, points_y, 1, points_z]
tableToStructuredGrid1.XColumn = 'NX'
tableToStructuredGrid1.YColumn = 'NY'
tableToStructuredGrid1.ZColumn = 'NZ'

# show data in view
tableToStructuredGrid1Display = Show(tableToStructuredGrid1, spreadSheetView1, 'SpreadSheetRepresentation')

#### hide data in view
###Hide(dataa, spreadSheetView1)

#### update the view to ensure updated data information
###spreadSheetView1.Update()

#### set active view
###SetActiveView(renderView1)

#### set active source
###SetActiveSource(tableToStructuredGrid1)

#### show data in view
###tableToStructuredGrid1Display_1 = Show(tableToStructuredGrid1, renderView1, 'StructuredGridRepresentation')

#### trace defaults for the display properties.
###tableToStructuredGrid1Display_1.Representation = 'Outline'
###tableToStructuredGrid1Display_1.ColorArrayName = [None, '']
###tableToStructuredGrid1Display_1.SelectTCoordArray = 'None'
###tableToStructuredGrid1Display_1.SelectNormalArray = 'None'
###tableToStructuredGrid1Display_1.SelectTangentArray = 'None'
###tableToStructuredGrid1Display_1.OSPRayScaleArray = 'EX'
###tableToStructuredGrid1Display_1.OSPRayScaleFunction = 'PiecewiseFunction'
###tableToStructuredGrid1Display_1.SelectOrientationVectors = 'None'
###tableToStructuredGrid1Display_1.ScaleFactor = 0.0070000000310000005
###tableToStructuredGrid1Display_1.SelectScaleArray = 'EX'
###tableToStructuredGrid1Display_1.GlyphType = 'Arrow'
###tableToStructuredGrid1Display_1.GlyphTableIndexArray = 'EX'
###tableToStructuredGrid1Display_1.GaussianRadius = 0.00035000000155000003
###tableToStructuredGrid1Display_1.SetScaleArray = ['POINTS', 'EX']
###tableToStructuredGrid1Display_1.ScaleTransferFunction = 'PiecewiseFunction'
###tableToStructuredGrid1Display_1.OpacityArray = ['POINTS', 'EX']
###tableToStructuredGrid1Display_1.OpacityTransferFunction = 'PiecewiseFunction'
###tableToStructuredGrid1Display_1.DataAxesGrid = 'GridAxesRepresentation'
###tableToStructuredGrid1Display_1.PolarAxes = 'PolarAxesRepresentation'
###tableToStructuredGrid1Display_1.ScalarOpacityUnitDistance = 0.0017320508152393879

#### init the 'PiecewiseFunction' selected for 'ScaleTransferFunction'
###tableToStructuredGrid1Display_1.ScaleTransferFunction.Points = [0.0, 0.0, 0.5, 0.0, 1.1757813367477812e-38, 1.0, 0.5, 0.0]

#### init the 'PiecewiseFunction' selected for 'OpacityTransferFunction'
###tableToStructuredGrid1Display_1.OpacityTransferFunction.Points = [0.0, 0.0, 0.5, 0.0, 1.1757813367477812e-38, 1.0, 0.5, 0.0]

#### reset view to fit data
###renderView1.ResetCamera()

#### change representation type
###tableToStructuredGrid1Display_1.SetRepresentationType('Surface')

#### change representation type
###tableToStructuredGrid1Display_1.SetRepresentationType('Surface With Edges')

#### set scalar coloring
###ColorBy(tableToStructuredGrid1Display_1, ('POINTS', 'EZ'))

#### rescale color and/or opacity maps used to include current data range
###tableToStructuredGrid1Display_1.RescaleTransferFunctionToDataRange(True, False)

#### show color bar/color legend
###tableToStructuredGrid1Display_1.SetScalarBarVisibility(renderView1, True)

#### get color transfer function/color map for 'EZ'
###eZLUT = GetColorTransferFunction('EZ')

#### get opacity transfer function/opacity map for 'EZ'
###eZPWF = GetOpacityTransferFunction('EZ')

####================================================================
#### addendum: following script captures some of the application
#### state to faithfully reproduce the visualization during playback
####================================================================

####--------------------------------
#### saving layout sizes for layouts

#### layout/tab size in pixels
####layout1.SetSize(927, 820)

####-----------------------------------
#### saving camera placements for views

#### current camera placement for renderView1
###renderView1.CameraPosition = [0.026000000536441803, 0.026000000536441803, 0.38387098635595324]
###renderView1.CameraFocalPoint = [0.026000000536441803, 0.026000000536441803, 0.026000000536441803]
###renderView1.CameraParallelScale = 0.09450543419936357

####--------------------------------------------
#####RenderAllViews()

