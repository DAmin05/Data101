import pandas as pd
from sklearn.model_selection import train_test_split
from sklearn.preprocessing import OneHotEncoder
from sklearn.ensemble import RandomForestRegressor
from sklearn.metrics import r2_score
from sklearn.tree import export_text

# Load datasets
university_data = pd.read_csv('UniversityData.csv')
train_students = pd.read_csv('UniPredTrain_Students.csv')

# Merge the datasets on the 'Uni' column
merged_data = train_students.merge(university_data, on="Uni", how="left")

# Check for missing values (optional)
print(merged_data.isnull().sum())

# Encode categorical features
categorical_cols = ['Private', 'Location']
encoder = OneHotEncoder(drop='first', sparse_output=False)  # Fixed parameter
encoded_cats = encoder.fit_transform(merged_data[categorical_cols])

# Prepare the final feature set (including encoded categories)
features = pd.concat([
    merged_data[['GPA', 'Grad', 'Tuition']],
    pd.DataFrame(encoded_cats, columns=encoder.get_feature_names_out(categorical_cols))
], axis=1)

# Target variable
target = merged_data['Salary']

# Split into train and test sets
X_train, X_test, y_train, y_test = train_test_split(features, target, test_size=0.2, random_state=42)

# Train a RandomForestRegressor model
model = RandomForestRegressor(random_state=42, n_estimators=100)
model.fit(X_train, y_train)

# Make predictions
y_pred = model.predict(X_test)

# Calculate R² Score (Accuracy)
r2 = r2_score(y_test, y_pred)
print(f"R² Score (Accuracy): {r2}")

# Extract and print a single tree from the Random Forest
tree = model.estimators_[0]  # Extract the first tree
tree_text = export_text(tree, feature_names=list(features.columns))
print("\nFirst Tree in the Random Forest:\n")
print(tree_text)
