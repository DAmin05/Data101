import pandas as pd
import numpy as np
from sklearn.ensemble import RandomForestClassifier
from sklearn.tree import DecisionTreeClassifier, export_text
from sklearn.model_selection import train_test_split
from sklearn.metrics import accuracy_score, classification_report

# Load the dataset
data = pd.read_csv('couplesTrain.csv')
data['GroomMB'] = data['GroomMB'].astype('category').cat.codes  # Encode categorical variables
data['BrideMB'] = data['BrideMB'].astype('category').cat.codes  # Encode categorical variables
data['Outcome'] = data['Outcome'].astype('category')  # Ensure Grade is categorical

# Features and target
features = ['GroomMB', 'BrideMB', 'GroomInc', 'BrideInc']
X = data[features]
y = data['Outcome']

# Split data
X_train, X_val, y_train, y_val = train_test_split(X, y, test_size=0.2, random_state=42)

# Train a high-accuracy Random Forest model
rf_model = RandomForestClassifier(
    n_estimators=500,  # Number of trees in the forest
    max_depth=10,      # Depth of each tree
    min_samples_split=2,  # Minimum samples to split
    min_samples_leaf=1,   # Minimum samples in a leaf
    random_state=42
)
rf_model.fit(X_train, y_train)

# Evaluate the Random Forest model
train_pred = rf_model.predict(X_train)
val_pred = rf_model.predict(X_val)
print("Random Forest Training Accuracy:", accuracy_score(y_train, train_pred))
print("Random Forest Validation Accuracy:", accuracy_score(y_val, val_pred))
print("\nRandom Forest Classification Report (Validation):")
print(classification_report(y_val, val_pred))

# Train a Decision Tree to mimic Random Forest
tree_model = DecisionTreeClassifier(max_depth=10, random_state=42)
tree_model.fit(X_train, rf_model.predict(X_train))  # Train on Random Forest predictions

# Evaluate the mimicked Decision Tree
train_tree_pred = tree_model.predict(X_train)
val_tree_pred = tree_model.predict(X_val)
print("\nDecision Tree Mimicking Random Forest - Training Accuracy:", accuracy_score(y_train, train_tree_pred))
print("Decision Tree Mimicking Random Forest - Validation Accuracy:", accuracy_score(y_val, val_tree_pred))

# Extract decision tree rules
tree_rules = export_text(tree_model, feature_names=features)
print("\nDecision Tree Rules Mimicking Random Forest:\n")
print(tree_rules)