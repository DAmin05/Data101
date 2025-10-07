import pandas as pd
from sklearn.ensemble import RandomForestClassifier
from sklearn.preprocessing import LabelEncoder
from sklearn.model_selection import train_test_split
from sklearn.tree import export_text, plot_tree
import matplotlib.pyplot as plt

# Load data

boroughs_df = pd.read_csv("Boroughs.csv")
airbnb_train_df = pd.read_csv("airbnbTrain.csv")

# Merge datasets
merged_df = airbnb_train_df.merge(boroughs_df, left_on='neighbourhood', right_on='neighborhood', how='left')
merged_df = merged_df.drop(columns=['name', 'host_name', 'neighborhood', 'neighbourhood'])

# Encode categorical variables
label_encoders = {}
for column in ['borough', 'Deal']:
    le = LabelEncoder()
    merged_df[column] = le.fit_transform(merged_df[column])
    label_encoders[column] = le

# Define features and target variable
X = merged_df.drop(columns=['Deal'])
y = merged_df['Deal']

# Split the data
X_train, X_test, y_train, y_test = train_test_split(X, y, test_size=0.3, random_state=42)

# Train Random Forest
rf_model = RandomForestClassifier(random_state=42, n_estimators=100)
rf_model.fit(X_train, y_train)

# Extract a single tree
single_tree = rf_model.estimators_[0]

# Visualize the tree's conditions
# plt.figure(figsize=(20, 10))
# plot_tree(single_tree, feature_names=X.columns, class_names=label_encoders['Deal'].classes_, filled=True)
#plt.show()

# Text representation of the tree
tree_text = export_text(single_tree, feature_names=list(X.columns))
print(tree_text)
