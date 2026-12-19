using System.Globalization;

namespace MatrixStudio.Gui;

internal sealed class LocalText(string language)
{
    private readonly string current = language == "system" ? CultureInfo.CurrentUICulture.TwoLetterISOLanguageName : language;

    public string Get(string english, string chinese, string japanese) => current switch
    {
        "zh" => chinese,
        "ja" => japanese,
        _ => english
    };

    public string Operation(string code)
    {
        var (english, chinese, japanese) = code switch
        {
            "add" => ("Add", "加法", "加算"),
            "subtract" => ("Subtract", "減法", "減算"),
            "multiply" => ("Multiply", "矩陣乘法", "行列積"),
            "scale" => ("Scalar multiply", "純量乘法", "スカラー倍"),
            "divide" => ("Scalar divide", "純量除法", "スカラー除算"),
            "power" => ("Integer power", "整數次方", "整数乗"),
            "transpose" => ("Transpose", "轉置", "転置"),
            "substitute" => ("Substitute a value", "代入參數值", "パラメーターへの代入"),
            "inverse" => ("Inverse", "反矩陣", "逆行列"),
            "pinv" => ("Pseudoinverse", "偽逆矩陣", "擬似逆行列"),
            "determinant" => ("Determinant", "行列式", "行列式"),
            "rank" => ("Rank", "矩陣秩", "階数"),
            "trace" => ("Trace", "矩陣跡", "トレース"),
            "norm" => ("Frobenius norm", "Frobenius 範數", "フロベニウスノルム"),
            "norm-1" => ("1-norm", "1-範數", "1-ノルム"),
            "norm-2" => ("2-norm", "2-範數", "2-ノルム"),
            "norm-inf" => ("Infinity norm", "無窮範數", "無限大ノルム"),
            "condition" => ("Condition number", "條件數", "条件数"),
            "hadamard" => ("Hadamard product", "Hadamard 逐元素乘積", "アダマール積"),
            "kronecker" => ("Kronecker product", "Kronecker 積", "クロネッカー積"),
            "zeros" => ("Zero matrix", "零矩陣", "零行列"),
            "ones" => ("All-ones matrix", "全一矩陣", "全成分が 1 の行列"),
            "identity" => ("Identity matrix", "單位矩陣", "単位行列"),
            "hilbert" => ("Hilbert matrix", "Hilbert 矩陣", "ヒルベルト行列"),
            "diagonal" => ("Diagonal matrix", "對角矩陣", "対角行列"),
            "random" => ("Random matrix", "隨機矩陣", "乱数行列"),
            "symmetric" => ("Symmetric matrix", "對稱矩陣", "対称行列"),
            "upper" => ("Upper triangular", "上三角矩陣", "上三角行列"),
            "lower" => ("Lower triangular", "下三角矩陣", "下三角行列"),
            "vector-add" => ("Vector addition", "向量加法", "ベクトル加算"),
            "vector-subtract" => ("Vector subtraction", "向量減法", "ベクトル減算"),
            "vector-scale" => ("Vector scaling", "向量純量乘法", "ベクトルのスカラー倍"),
            "dot" => ("Dot product", "內積", "内積"),
            "outer" => ("Outer product", "外積", "テンソル積"),
            "cross" => ("3D cross product", "三維叉積", "3 次元の外積"),
            "length" => ("Vector length", "向量長度", "ベクトルの長さ"),
            "normalize" => ("Normalize", "正規化", "正規化"),
            "angle" => ("Angle (rad)", "夾角（弧度）", "角度（ラジアン）"),
            "project" => ("Project A onto B", "將 A 投影至 B", "A の B への射影"),
            "orthogonalize" => ("Orthogonalize columns", "欄向量正交化", "列ベクトルの直交化"),
            "solve" => ("Solve AX = B", "求解 AX = B", "AX = B を解く"),
            "gaussian" => ("Gaussian elimination", "高斯消去法", "ガウスの消去法"),
            "gauss-jordan" => ("Gauss–Jordan elimination", "Gauss–Jordan 消去法", "ガウス・ジョルダン消去法"),
            "ref" => ("Row echelon form", "列階梯形矩陣", "行階段形"),
            "rref" => ("Reduced row echelon form", "簡化列階梯形矩陣", "簡約行階段形"),
            "least-squares" => ("Least squares", "最小平方法", "最小二乗法"),
            "lu" => ("LU decomposition", "LU 分解", "LU 分解"),
            "qr" => ("QR decomposition", "QR 分解", "QR 分解"),
            "svd" => ("Singular value decomposition", "奇異值分解", "特異値分解"),
            "cholesky" => ("Cholesky decomposition", "Cholesky 分解", "コレスキー分解"),
            "eigen" => ("Eigenvalues and eigenvectors", "特徵值與特徵向量", "固有値と固有ベクトル"),
            "char-poly" => ("Characteristic polynomial", "特徵多項式", "固有多項式"),
            // v0.7.0: matrix-exp on the matrix page, the others among the decompositions.
            "quadratic-form" => ("Quadratic form and definiteness", "二次型與正定性", "二次形式と定値性"),
            "min-poly" => ("Minimal polynomial", "最小多項式", "最小多項式"),
            "jordan" => ("Jordan form", "Jordan 標準型", "ジョルダン標準形"),
            "power-formula" => ("Formula of Aᵏ", "Aᵏ 一般式", "Aᵏ の一般式"),
            // v0.8.0: projection-matrix among the equations, the others among the decompositions.
            "orth-diag" => ("Orthogonal diagonalization", "正交對角化", "直交対角化"),
            "ldlt" => ("LDLᵀ decomposition", "LDLᵀ 分解", "LDLᵀ 分解"),
            "projection-matrix" => ("Projection matrix", "投影矩陣", "射影行列"),
            "matrix-exp" => ("Matrix exponential eᴬ", "矩陣指數 eᴬ", "行列指数関数 eᴬ"),
            // v0.5.0: subspaces and bases (vector page), minors and cofactors (matrix page), Cramer's rule (equations).
            "subspaces" => ("Four fundamental subspaces", "四個基本子空間", "四つの基本部分空間"),
            "null-space" => ("Null space", "零空間", "零空間"),
            "independence" => ("Linear independence", "線性獨立判定", "一次独立の判定"),
            "span" => ("Is v in the span?", "v 是否在 span 內", "v は張る空間に含まれるか"),
            "basis" => ("Basis of the vectors' span", "向量組的基底", "ベクトルの組が張る空間の基底"),
            "extend-basis" => ("Extend to a basis of ℝⁿ", "擴充為 ℝⁿ 的基底", "ℝⁿ の基底に拡張"),
            "coordinates" => ("Coordinates [v]_B", "座標向量 [v]_B", "座標ベクトル [v]_B"),
            "change-of-basis" => ("Change of basis P(B→C)", "基底變換矩陣 P(B→C)", "基底変換行列 P(B→C)"),
            "minor" => ("Minor and cofactor", "子行列式與餘因子", "小行列式と余因子"),
            "cofactor-matrix" => ("Cofactor matrix", "餘因子矩陣", "余因子を並べた行列"),
            "adjugate" => ("Adjugate", "伴隨矩陣", "余因子行列（随伴行列）"),
            "cofactor-expansion" => ("Cofactor expansion", "餘因子展開", "余因子展開"),
            "cramer" => ("Cramer's rule", "Cramer 法則", "クラメルの公式"),
            _ => (code, code, code)
        };
        return Get(english, chinese, japanese);
    }
}
